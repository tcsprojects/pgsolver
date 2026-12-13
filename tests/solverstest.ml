open Pgsolver
(* Regression test for all global solvers.

   Every solver runs on the same seeded random games, with and without the
   universal solver's preprocessing.  Each result is checked with all three
   verifiers and compared with the winning regions computed by [recursive].

   Usage: solverstest.exe [-quick] [-only SOLVER] [-v]
   Exit code 0 iff every check passed. *)

open Paritygame

(* name, solver args, largest game size; SAT-based solvers are slow *)
let solvers = [
  ("recursive", [||], 150);
  ("recursive", [|"-el"|], 150);   (* copy-based, preprocessing on every level *)
  ("bigstep", [||], 40);
  ("dominiondec", [||], 40);
  ("fpiter", [||], 40);
  ("genetic", [||], 40);
  ("guessstrategy", [||], 150);
  ("modelchecker", [||], 150);
  ("smallprog", [||], 20);
  ("succinctsmallprog", [||], 20);
  ("optstratimprov", [||], 100);
  ("stratimprdisc", [||], 25);
  ("stratimprloc2", [||], 100);
  ("stratimprlocal", [||], 100);
  ("stratimprove", [||], 100);
  ("prioprom", [||], 150);
  ("priopromdel", [||], 150);
  ("priopromdeluniv", [||], 150);
  ("priopromplus", [||], 150);
  ("priopromplusuniv", [||], 150);
  ("priopromrec", [||], 150);
  ("priopromrecuniv", [||], 150);
  ("priopromuniv", [||], 150);
  ("satsolve", [||], 8);
  ("smallprogsat", [||], 8);
  ("stratimprsat", [||], 8);
] @ List.map (fun a -> ("policyiter", [| a |], 50))
  [ "-sirr"; "-slre"; "-slrb"; "-slbi"; "-sh"; "-sf"; "-sb"; "-sa";
    "-rfo"; "-rf"; "-re"; "-drf" ]

let random_game st size max_prio outdeg self_cycles =
  pg_init size (fun i ->
    let deg = 1 + Random.State.int st outdeg in
    let succs = List.init deg (fun _ ->
      if self_cycles || size = 1 then Random.State.int st size
      else (let j = Random.State.int st (size - 1) in if j < i then j else j + 1)) in
    (Random.State.int st max_prio,
     (if Random.State.bool st then plr_Even else plr_Odd),
     List.sort_uniq compare succs,
     Some (string_of_int i)))

(* (seed, size, max_prio, outdeg, self_cycles); priorities are drawn from
   0 .. max_prio - 1. The last three games have only priority 0, which made
   smallprog and succinctsmallprog fail in 4.5 *)
let profiles quick =
  let k = if quick then 40 else 150 in
  List.init k (fun i ->
    let size = 2 + i in
    (i, size, 2 + i mod (size + 1), 1 + i mod 4, i mod 3 <> 0))
  @ List.init 3 (fun j -> (1000 + j, 2 + 3 * j, 1, 1 + j, j mod 2 = 1))

let set_univ on =
  Univsolve.universal_solve_global_options := (fun gen_stat verb -> {
    Univsolve.generate_statistics = gen_stat;
    verb_level = verb;
    global_optimization = on;
    decompose_sccs = on;
    solve_special_games = on;
    local_optimization = on;
    globalopt_remove_useless_self_cycles = on;
    globalopt_solve_useful_self_cycles = on;
    solvespec_single_parity = on;
    solvespec_single_player = on;
    localopt_priority_propagation = on;
    localopt_compact_priorities = on;
  })

let verifiers = [
  ("univ", Verification.verify_solution_strategy_univ);
  ("direct", Verification.verify_solution_strategy_direct);
  ("generic", Verification.verify_solution_strategy_generic);
]

let () =
  let quick = ref false and only = ref "" and verbose = ref false in
  Arg.parse [
    ("-quick", Arg.Set quick, " fewer and smaller games");
    ("-only", Arg.Set_string only, "SOLVER run only this solver");
    ("-v", Arg.Set verbose, " print each solver as it runs");
  ] (fun _ -> ()) "solverstest.exe [-quick] [-only SOLVER] [-v]";
  let games = List.map (fun (seed, size, mp, od, sc) ->
    let st = Random.State.make [| seed |] in
    random_game st size mp od sc) (profiles !quick) in
  set_univ false;
  let (recursive, _, _) = Solvers.find_solver "recursive" in
  let reference = List.map (fun g -> fst (recursive [||] (pg_copy g))) games in
  let failures = ref 0 and checks = ref 0 in
  let fail msg = incr failures; prerr_endline ("FAIL " ^ msg) in
  List.iter (fun (name, args, upto) ->
    if !only = "" || !only = name then
      List.iter (fun univ ->
        set_univ univ;
        let label = name ^ (String.concat "" (Array.to_list (Array.map (fun a -> " " ^ a) args)))
                    ^ (if univ then " (univ)" else "") in
        if !verbose then prerr_endline label;
        let (solver, _, _) = Solvers.find_solver name in
        List.iteri (fun i (g, ref_sol) ->
          if pg_size g <= upto then begin
            incr checks;
            (* solvers that use Random (genetic, ...) get a fixed seed; with
               some seeds genetic runs for minutes (also in 4.5) *)
            Random.init (1000 + i);
            match (try Ok ((solver args) (pg_copy g)) with e -> Error (Printexc.to_string e)) with
            | Error e -> fail (Printf.sprintf "%s: game %d raised %s" label i e)
            | Ok (sol, strat) ->
              List.iter (fun (vname, verify) ->
                match verify g sol strat with
                | None -> ()
                | Some (_, msg) -> fail (Printf.sprintf "%s: game %d, %s verifier: %s" label i vname msg)
              ) verifiers;
              if sol <> ref_sol then
                fail (Printf.sprintf "%s: game %d, winning regions differ from recursive" label i)
          end
        ) (List.combine games reference)
      ) [false; true]
  ) solvers;
  Printf.printf "%d checks, %d failures\n" !checks !failures;
  exit (if !failures = 0 then 0 else 1)
