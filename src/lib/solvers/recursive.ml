(* The recursive algorithm
 *
 * from:
 * Wieslaw Zielonka. Infinite Games on Finitely Coloured Graphs with Applications to Automata on Infinite Trees
 * Theor. Comput. Sci. 200(1-2): 135-183 (1998)
 *)

open Basics ;;
open Paritygame ;;
open Univsolve;;



let solver rec_solve game =
    let msg_tagged v = message_autotagged v (fun _ -> "RECURSIVE") in
    let msg_plain = message in
    let l = pg_size game in
    msg_tagged 3 (fun _ -> "Solving the game: " ^ format_game game ^ "\n");
    let solution = sol_create game in
    let strategy = Array.make l (-1) in

    let max_prio = ref (-1) in
    let more_than_one = ref false in
    pg_iterate (fun v -> fun (pr,_,_,_,_) -> if pr <> -1
					     then (if !max_prio > -1 && pr <> !max_prio then more_than_one := true;
						   if pr > !max_prio then max_prio := pr)) game;

    if !max_prio = -1 then (solution, strategy)
    else if not !more_than_one
    then (message 3 (fun _ -> "  Only " ^ (if !max_prio mod 2 = 0 then "even" else "odd") ^
                     " priority " ^ string_of_int !max_prio ^ " present\n");
          let winner = plr_benefits !max_prio in
	  pg_iterate (fun v -> fun (p',pl',ws,_,_) -> if p' <> -1
						      then (solution.(v) <- winner;
							    if pl'=winner then strategy.(v) <- ns_some ws)) game;
          message 3 (fun _ -> "  Returned solution:\n    " ^
                     format_solution solution ^ "\n");
          message 3 (fun _ -> "  Returned strategy:\n    " ^
                     format_strategy strategy ^ "\n");
          (solution,strategy))
    else (
    	  let max_prio = ref (pg_max_prio game) in
    	  let pl = plr_benefits !max_prio in
          msg_tagged 3 (fun _ -> "Highest priority " ^ string_of_int !max_prio ^ " belongs to player " ^
                              plr_show pl ^ "\n");
          let nodes_with_prio_p = collect_max_parity_nodes game in

          msg_tagged 3 (fun _ -> "The following nodes have priority " ^ string_of_int !max_prio ^
                              ": P = {" ^ String.concat "," (List.map string_of_int (ns_nodes nodes_with_prio_p))
                              ^ "}\n");

          let attr = attr_closure_inplace game strategy pl nodes_with_prio_p in

          msg_tagged 3 (fun _ -> "The attractor of P for player " ^ plr_show pl ^ " is: {" ^
                     String.concat "," (List.map string_of_int (ns_nodes attr)) ^ "}\n");

        (*
          let game' = pg_copy game in
          pg_remove_nodes game' attr;
          *)
            let (game', map_to_sub, map_to_game) = subgame_by_node_filter game (fun i ->
                not (ns_elem i attr)
            ) in

          msg_tagged 3 (fun _ -> "First recursive descent to subgame ...\n");

          let (sol,str) = !rec_solve game' in

          msg_tagged 3 (fun _ -> "Checking whether the opponent wins from any node of the subgame ...");

          if not (Array.fold_left (fun b -> fun s -> b || s = plr_opponent pl) false sol)
          then (msg_plain 3 (fun _ -> " no\n");
                msg_tagged 3 (fun _ -> "Merging and completing strategies and solutions:\n");

        		pg_iterate (fun v (_,pl',_,_,_) ->
        		    solution.(map_to_game v) <- pl;
                    if pl' = pl then strategy.(map_to_game v) <- map_to_game str.(v)
                ) game';
                ns_iter (fun v -> solution.(v) <- pl) attr;
                ns_iter (fun v -> if pg_get_owner game v = pl then let ws = pg_get_successors game v in strategy.(v) <- ns_some ws) nodes_with_prio_p;

                msg_tagged 3 (fun _ -> "Solution: " ^ format_solution solution ^ "\n");
                msg_tagged 3 (fun _ -> "Strategy: " ^ format_strategy strategy ^ "\n");
                (solution,strategy))
          else (message 3 (fun _ -> " yes\n");
                let opponent_win = ref ns_empty in
                let opp = plr_opponent pl in
                Array.iteri (fun v s ->
                  if s = opp then opponent_win := ns_add (map_to_game v) !opponent_win
                ) sol;

                msg_tagged 3 (fun _ -> "Opponent " ^ plr_show opp ^ " wins from nodes Q = {" ^
                          String.concat "," (List.map string_of_int (ns_nodes !opponent_win)) ^ "}\n");

                ns_iter (fun v -> strategy.(v) <- -1) attr;

                let attr = attr_closure_inplace game strategy opp !opponent_win in
                msg_tagged 3 (fun _ -> "The attractor of Q for player " ^ plr_show opp ^ " is: {" ^
                          String.concat "," (List.map string_of_int (ns_nodes attr)) ^ "}\n");

                ns_iter (fun v -> solution.(v) <- opp) attr;
                ns_iter (fun v ->
                    solution.(v) <- opp;
                    if pg_get_owner game v = opp
                    then strategy.(v) <- map_to_game str.(map_to_sub v)
                ) !opponent_win;

(*
                let game' = pg_copy game in
                pg_remove_nodes game' attr;

                msg_tagged 3 (fun _ -> "Second recursive descent to subgame ....\n");

                let (sol,str) = !rec_solve game' in

                msg_tagged 3 (fun _ -> "Merging and completing strategies and solutions:\n");

                pg_iterate (fun v -> fun (_,ow,_,_,_) -> solution.(v) <- sol.(v);
							 if ow = sol.(v) then strategy.(v) <- str.(v)) game';
							 *)

                let (game', map_to_sub, map_to_game) = subgame_by_node_filter game (fun i ->
                    not (ns_elem i attr)
                ) in

                msg_tagged 3 (fun _ -> "Second recursive descent to subgame ....\n");

                let (sol,str) = !rec_solve game' in

                msg_tagged 3 (fun _ -> "Merging and completing strategies and solutions:\n");

                pg_iterate (fun v -> fun (_,ow,_,_,_) -> solution.(map_to_game v) <- sol.(v);
							 if ow = sol.(v) then strategy.(map_to_game v) <- map_to_game str.(v)) game';


                msg_tagged 3 (fun _ -> "Solution: " ^ format_solution solution ^ "\n");
                msg_tagged 3 (fun _ -> "Strategy: " ^ format_strategy strategy ^ "\n");

                (solution,strategy)));;

(* The same algorithm, run in place: the game is read once into flat
   successor/predecessor arrays (CSR), and the subgames of the recursion are
   marked by a [removed] array instead of being copied. Used when the
   preprocessing runs only on the input game (the default). *)
let solve_inplace game =
    let msg_tagged v = message_autotagged v (fun _ -> "RECURSIVE") in
    let n = pg_size game in
    let prio = Array.init n (fun v -> pg_get_priority game v) in
    let owner = Array.init n (fun v -> pg_get_owner game v) in
    let out_start = Array.make (n + 1) 0 in
    let in_start = Array.make (n + 1) 0 in
    for v = 0 to n - 1 do
      if prio.(v) >= 0 then
        pg_iter_succ (fun w -> out_start.(v + 1) <- out_start.(v + 1) + 1;
                               in_start.(w + 1) <- in_start.(w + 1) + 1) game v
    done;
    for v = 0 to n - 1 do
      out_start.(v + 1) <- out_start.(v + 1) + out_start.(v);
      in_start.(v + 1) <- in_start.(v + 1) + in_start.(v)
    done;
    let m = out_start.(n) in
    let out_edges = Array.make m 0 and in_edges = Array.make m 0 in
    let ip = Array.sub in_start 0 n in
    for v = 0 to n - 1 do
      if prio.(v) >= 0 then begin
        let k = ref out_start.(v) in
        pg_iter_succ (fun w -> out_edges.(!k) <- w; incr k;
                               in_edges.(ip.(w)) <- v; ip.(w) <- ip.(w) + 1) game v
      end
    done;
    let removed = Array.init n (fun v -> prio.(v) < 0) in
    let win = Array.make n plr_undef in
    let strat = Array.make n nd_undef in
    let stamp = Array.make n 0 in       (* attractor membership, by stamp *)
    let cnt_stamp = Array.make n 0 in   (* escape counter valid for this stamp *)
    let cnt = Array.make n 0 in
    let cur = ref 0 in
    let queue = Array.make n 0 in
    let calls = ref 0 in

    (* Attractor for [pl] of [target] within the nodes not removed. Sets the
       strategy of attracted [pl] nodes. Returns the attractor and its stamp. *)
    let attractor pl target =
      incr cur;
      let s = !cur in
      let qh = ref 0 and qt = ref 0 in
      Array.iter (fun v -> stamp.(v) <- s; queue.(!qt) <- v; incr qt) target;
      while !qh < !qt do
        let u = queue.(!qh) in
        incr qh;
        for e = in_start.(u) to in_start.(u + 1) - 1 do
          let v = in_edges.(e) in
          if not removed.(v) && stamp.(v) <> s then begin
            if owner.(v) = pl then begin
              stamp.(v) <- s; strat.(v) <- u; queue.(!qt) <- v; incr qt
            end else begin
              if cnt_stamp.(v) <> s then begin
                cnt_stamp.(v) <- s;
                let c = ref 0 in
                for f = out_start.(v) to out_start.(v + 1) - 1 do
                  if not removed.(out_edges.(f)) then incr c
                done;
                cnt.(v) <- !c
              end;
              cnt.(v) <- cnt.(v) - 1;
              if cnt.(v) = 0 then begin
                stamp.(v) <- s; strat.(v) <- nd_undef; queue.(!qt) <- v; incr qt
              end
            end
          end
        done
      done;
      (Array.sub queue 0 !qt, s)
    in
    let some_alive_succ v =
      let r = ref nd_undef and f = ref out_start.(v) in
      while !r < 0 && !f < out_start.(v + 1) do
        let w = out_edges.(!f) in
        if not removed.(w) then r := w;
        incr f
      done;
      !r
    in
    let filter p a = Array.of_list (Array.fold_right (fun v l -> if p v then v :: l else l) a []) in

    (* Invariant: the nodes not removed are exactly [nodes]. *)
    let rec zielonka nodes =
      if Array.length nodes > 0 then begin
        incr calls;
        let p = Array.fold_left (fun a v -> max a prio.(v)) (-1) nodes in
        let alpha = plr_benefits p in
        let opp = plr_opponent alpha in
        let top = filter (fun v -> prio.(v) = p) nodes in
        let (a, s) = attractor alpha top in
        Array.iter (fun v -> removed.(v) <- true) a;
        let rest = filter (fun v -> stamp.(v) <> s) nodes in
        zielonka rest;
        Array.iter (fun v -> removed.(v) <- false) a;
        let wopp = filter (fun v -> win.(v) = opp) rest in
        if Array.length wopp = 0 then begin
          (* alpha wins everything; strategies in [rest] come from the subgame *)
          Array.iter (fun v -> win.(v) <- alpha) a;
          Array.iter (fun v -> if owner.(v) = alpha then strat.(v) <- some_alive_succ v) top;
          Array.iter (fun v -> if owner.(v) <> alpha then strat.(v) <- nd_undef) a
        end else begin
          (* the opponent's strategies inside [wopp] come from the subgame *)
          let saved = Array.map (fun v -> strat.(v)) wopp in
          let (b, _) = attractor opp wopp in
          Array.iteri (fun i v -> strat.(v) <- saved.(i)) wopp;
          Array.iter (fun v -> win.(v) <- opp; if owner.(v) <> opp then strat.(v) <- nd_undef) b;
          Array.iter (fun v -> removed.(v) <- true) b;
          zielonka (filter (fun v -> not removed.(v)) nodes);
          Array.iter (fun v -> removed.(v) <- false) b
        end
      end
    in
    let all = Array.of_list (List.filter (fun v -> prio.(v) >= 0) (List.init n (fun v -> v))) in
    zielonka all;
    msg_tagged 2 (fun _ -> "Recursive calls: " ^ string_of_int !calls ^ "\n");
    (win, strat);;

(* If true, the universal solver's preprocessing (SCC decomposition, special
   games, self-cycles, priority compression) runs again on every subgame of the
   recursion. By default it runs only once on the input game: on the benchmark
   families it hardly reduced the number of recursive calls and cost time. *)
let preprocess_every_level = ref false;;

let mcnaughton_zielonka game options =
	let f = ref (fun _ -> ([||], [||])) in
	if !preprocess_every_level then begin
		f := universal_solve (universal_options_alter_verb options verbosity_level_default) (solver f);
		universal_solve options (solver f) game
	end
	else universal_solve options solve_inplace game;;

let solve2 recsolve = solver recsolve;;

let solve game =
  mcnaughton_zielonka game (universal_solve_init_options_verbose !universal_solve_global_options);;


let fallback_solve game backend options =
	let f = ref (fun _ -> ([||], [||])) in
	f := universal_solve (universal_options_alter_verb options verbosity_level_default) (solver f);
	universal_solve_fallback options backend (solver f) game;;



let parse_args args =
	let speclist = [(["--everylevel"; "-el"], Arg.Unit (fun _ -> preprocess_every_level := true),
	                 "\n     run the preprocessing on every recursive descent, not only on the input game")] in
	Tcsargs.SimpleArgs.parsearr args speclist (fun _ -> ()) "Recursive algorithm\n"
		Tcsargs.SimpleArgs.argprint_help Tcsargs.SimpleArgs.argprint_bad;;

let register _ = Solverregistry.register_solver_factory (fun args -> preprocess_every_level := false; parse_args args; solve) "recursive" "re" "use the recursive algorithm due to McNaughton / Zielonka";;
