open Stratimpralgs;;
open Basics;;
open Paritygame;;
open Tcsset;;
open Tcsbasedata;;
open Univsolve;;
open Tcsarray;;
open Tcslist;;
open Tcsstrings;;

(* Algorithm 1: Round-robin on edges until STRONGLY STUCK, then APPLY ALL, continue.

   "Round robin on edges": a cursor sweeps the Player-0 edges (v,w) in a fixed
   cyclic order and fires the first *admissible* improving edge it meets.

   Gate (admissibility): an improving edge (v,w) is skipped iff it is a BACK edge,
   i.e. the source v lies in the path-component (prefix set) of the target w.
   So the RR phase only ever fires improving CROSS edges.

   "Strongly stuck": a full sweep of the cursor finds no admissible (cross) improving
   edge.  Equivalently valu is cross-edge free; every remaining improving edge is a
   back edge.

   "Apply all": at a strongly-stuck point, switch EVERY improvable Player-0 node to
   its locally-best successor simultaneously (one step), then resume the RR phase.

   Termination is handled by the framework: when no improving edge exists at all
   (fixpoint), strategy_improvement stops. *)

(* path-component (prefix set) of a node's valuation *)
let valx valu i = let (_, x, _) = valu.(i) in x

(* is (v,w) improving under valu w.r.t. the current strategy choice at v? *)
let is_improving game node_total_ordering old_strategy valu v w =
  node_valuation_ordering game node_total_ordering valu.(old_strategy.(v)) valu.(w) < 0

(* is (v,w) a back edge?  source v is in the prefix set of target w. *)
let is_back_edge valu v w = TreeSet.mem v (valx valu w)

(* the RR edge successor function over Player-0 edges, cyclic *)
let first_edge game v =
  let n = pg_size game in
  let i = ref ((v + 1) mod n) in
  while (pg_get_owner game !i = plr_Odd) do
    i := (!i + 1) mod n
  done;
  (!i, ns_some (pg_get_successors game !i))

let next_edge game (v, w) =
  let tr = Array.of_list (ns_nodes (pg_get_successors game v)) in
  let idx = ref 0 in
  while (tr.(!idx) <> w) do incr idx done;
  if !idx + 1 < Array.length tr then (v, tr.(!idx + 1))
  else first_edge game v

(* count of Player-0 edges = cursor period bound for one full sweep *)
let edge_count game =
  let c = ref 0 in
  pg_iterate (fun _ (_, pl, tr, _, _) ->
    if pl = plr_Even then ns_iter (fun _ -> incr c) tr
  ) game;
  !c

(* Apply-all step: switch every improvable node to its locally-best successor. *)
let apply_all game node_total_ordering old_strategy valu =
  Array.mapi (fun i j ->
    if j = -1 then -1
    else let k = best_decision_by_valuation_ordering game node_total_ordering valu i in
         if node_valuation_ordering game node_total_ordering valu.(j) valu.(k) < 0
         then k else j
  ) old_strategy

(* Is there ANY admissible (cross) improving edge anywhere?  Deterministic global scan. *)
let exists_cross_improving game node_total_ordering old_strategy valu =
  let found = ref false in
  pg_iterate (fun v (_, pl, tr, _, _) ->
    if (not !found) && pl = plr_Even && old_strategy.(v) >= 0 then
      ns_iter (fun w ->
        if (not !found)
           && is_improving game node_total_ordering old_strategy valu v w
           && not (is_back_edge valu v w)
        then found := true
      ) tr
  ) game;
  !found

(* State: (cursor edge, number of apply-all swoops so far) *)
let swoop_total = ref 0
(* Fire the first admissible CROSS improving edge in fixed node/successor order
   (pg_iterate order — the same deterministic traversal stock switchall uses). *)
let improvement_policy_rrs_applyall game node_total_ordering (_cursor, swoops) old_strategy valu =
  let fired = ref None in
  pg_iterate (fun v (_, pl, tr, _, _) ->
    if !fired = None && pl = plr_Even && old_strategy.(v) >= 0 then
      ns_iter (fun w ->
        if !fired = None
           && is_improving game node_total_ordering old_strategy valu v w
           && not (is_back_edge valu v w)
        then fired := Some (v, w)
      ) tr
  ) game;
  match !fired with
  | Some (v, w) ->
      (* RR phase: fire one admissible cross switch. *)
      let strategy = Array.copy old_strategy in
      strategy.(v) <- w;
      (strategy, ((0, 0), swoops))
  | None ->
      (* Strongly stuck: no admissible cross improving edge remains.
         Apply ALL improving edges (the remaining strong back edges) at once. *)
      let strategy = apply_all game node_total_ordering old_strategy valu in
      swoop_total := swoops + 1;
      (strategy, ((0, 0), swoops + 1))

let strategy_improvement_rrs_applyall_policy game =
  swoop_total := 0;
  let result =
    strategy_improvement game initial_strategy_by_best_reward
      node_total_ordering_by_position
      improvement_policy_rrs_applyall ((0, 0), 0) true "STRIMPR_RRS_APPLYALL"
  in
  prerr_string ("[RRS+ApplyAll] swoops=" ^ string_of_int !swoop_total ^
                " nodes=" ^ string_of_int (pg_size game) ^ "\n");
  flush stderr;
  result

let register _ =
  register_sub_solver
    (fun g -> universal_solve (universal_solve_init_options_verbose !universal_solve_global_options)
                strategy_improvement_rrs_applyall_policy g)
    "rrsapplyall" "ra" "RR-on-edges to strongly-stuck, then apply-all, continue"
