open Stratimpralgs;;
open Basics;;
open Paritygame;;
open Tcsset;;
open Tcsbasedata;;
open Univsolve;;
open Tcsarray;;
open Tcslist;;
open Tcsstrings;;

(* Deliverable (i): the KEYLESS SNAPSHOT-FAIR ROUND RULE (the agreed reference rule
   from the message-board consensus; no keys, no library).

   Phase structure (same gated RR as the other RRS rules):
   - RR on edges, gated: fire the first admissible improving CROSS edge (an
     improving edge (v,w) whose source v is NOT in the prefix set of w).
   - STRONGLY STUCK = no admissible cross improving edge remains (every remaining
     improving edge is a back edge).

   At a strongly-stuck CHECKPOINT (= one ROUND):
   - SNAPSHOT every profitable back edge (r,t) (improving + back) at the current
     valuation.
   - For EACH snapshot candidate, in fixed pg_iterate(source) order:
       * recompute, at the CURRENT strategy, the GRAPH RETURN CORE of (r,t):
           basin = { k : r in prefix-set(valu,k) } U {r}      (nodes whose current
                   canonical play passes through r)
           core  = { k in basin : k can reach r via an ALL-ARENA-EDGES walk of BOTH
                   players confined to basin } U {r}
         (NOTE: all arena edges of both players, NOT the sigma-policy support -- this
          is the key difference from switch_rrs_learnall's learn_support.)
       * SETTLE Player-0's choices on the core to a CONFINED FIXPOINT by repeated
         global best-response best-switches, ON FIRST SIGHT too (no first-learn
         shortcut).  Count one SOLVE per candidate that actually moved.
   - Then resume RR.

   No region identity, no stored core, no replay.  The quantities reported are:
     rounds    = number of strongly-stuck checkpoints,
     solves    = number of candidate confined-solves that made >=1 switch,
     rr_steps  = number of RR cross-edge fires.

   Acceptance test (Claude): on friedmannsubexp n=2..6 this must report
   rounds = n and solves = C(n+1,2).  If rounds come out 3,6,10,15 the core is being
   taken as the policy support instead of the graph core -> bug. *)

let valx valu i = let (_, x, _) = valu.(i) in x

let is_improving game nto old_strategy valu v w =
  node_valuation_ordering game nto valu.(old_strategy.(v)) valu.(w) < 0

let is_back_edge valu v w = TreeSet.mem v (valx valu w)

let exists_cross_improving game nto old_strategy valu =
  let found = ref false in
  pg_iterate (fun v (_, pl, tr, _, _) ->
    if (not !found) && pl = plr_Even && old_strategy.(v) >= 0 then
      ns_iter (fun w ->
        if (not !found) && is_improving game nto old_strategy valu v w
           && not (is_back_edge valu v w) then found := true
      ) tr
  ) game;
  !found

(* GRAPH RETURN CORE of a profitable back edge (r,t) at the current valuation:
   basin membership is "r in k's prefix set"; the core walk uses ALL arena edges of
   BOTH players (not the sigma policy), confined to the basin, and keeps the nodes
   that can reach r. *)
let graph_return_core game valu r =
  let in_basin k = k = r || TreeSet.mem r (valx valu k) in
  (* core = {r} U {k in basin : r can REACH k AND k returns to r, both confined to
     basin along all arena edges}.  This is the graph RETURN core (the SCC-like set r
     reaches and that reaches back to r), NOT the whole return basin: basin feeders
     that r cannot reach (unrelated predecessors) are EXCLUDED.  (Earlier bug: only
     the k->r direction was tested, which yields the whole basin and makes the anchor
     the access vertex instead of the centre.) *)
  (* forward set: nodes r can reach, confined to basin along all edges *)
  let forward =
    let seen = ref TreeSet.empty_def in
    let todo = ref (TreeSet.singleton_def r) in
    while not (TreeSet.is_empty !todo) do
      let x = TreeSet.min_elt !todo in
      todo := TreeSet.remove x !todo;
      if not (TreeSet.mem x !seen) then begin
        seen := TreeSet.add x !seen;
        ns_iter (fun j -> if (j = r || in_basin j) && not (TreeSet.mem j !seen)
                          then todo := TreeSet.add j !todo)
          (pg_get_successors game x)
      end
    done;
    !seen
  in
  let reaches_r k =
    let seen = ref TreeSet.empty_def in
    let todo = ref (TreeSet.singleton_def k) in
    let ok = ref false in
    while not (!ok || TreeSet.is_empty !todo) do
      let x = TreeSet.min_elt !todo in
      todo := TreeSet.remove x !todo;
      if not (TreeSet.mem x !seen) then begin
        seen := TreeSet.add x !seen;
        if x = r then ok := true
        else if in_basin x then
          ns_iter (fun j -> if j = r || in_basin j then todo := TreeSet.add j !todo)
            (pg_get_successors game x)
      end
    done;
    !ok
  in
  let core = ref (TreeSet.singleton_def r) in
  pg_iterate (fun k _ ->
    (* k is in the graph return core iff r reaches k (k in forward) and k reaches r *)
    if k <> r && TreeSet.mem k forward && in_basin k && reaches_r k
    then core := TreeSet.add k !core
  ) game;
  !core

(* Confined fixpoint solve: repeatedly best-switch the Player-0 nodes of [core] to a
   local fixpoint against the current GLOBAL valuation.  Mutates [strategy].
   Returns the number of switches made (0 if already optimal on first sight).
   After EACH inner improvement batch it calls [!witness_hook strategy] so the
   cross-phase tracker can observe activations that happen INSIDE a solve (Codex). *)
let eval_calls = ref 0
let witness_hook : (strategy -> unit) ref = ref (fun _ -> ())
let confined_solve game nto core strategy =
  let changed = ref true in
  let total = ref 0 in
  let iters = ref 0 in
  while !changed && !iters < 100000 do
    changed := false; incr iters; incr eval_calls;
    let valu = evaluate_strategy game nto strategy in
    TreeSet.iter (fun k ->
      if pg_get_owner game k = plr_Even && strategy.(k) >= 0 then begin
        let b = best_decision_by_valuation_ordering game nto valu k in
        if node_valuation_ordering game nto valu.(strategy.(k)) valu.(b) < 0 then begin
          strategy.(k) <- b; changed := true; incr total
        end
      end
    ) core;
    if !changed then !witness_hook strategy
  done;
  !total

let rounds_total = ref 0
let solves_total = ref 0
let rr_steps_total = ref 0
let trace = (try Sys.getenv "RRR_TRACE" = "1" with Not_found -> false)
let desc_of game k = match pg_get_desc game k with Some s -> s | None -> string_of_int k
(* per-entry record of the last solved core + its settled P0 choices, for the
   causal-reactivation log: when an entry is re-solved, report which core nodes
   changed choice and the max relevance coordinate (priority) that moved. *)
let last_solve : (int, (int * int) list) Hashtbl.t = Hashtbl.create 64

(* ---- Cross-phase fixed-scope boundary-witness instrumentation (Codex contract) ---- *)
type tracked = {
  sid : int;                  (* unique scope id *)
  entry : int;                (* entry r this scope was solved at *)
  solve_idx : int;            (* registration/solve index *)
  core_nodes : int list;      (* the FIXED scope S (frozen support at solve time) *)
  core_set : int TreeSet.t;
  mutable settled : bool;     (* settled status at last check *)
  mutable flipped_this_phase : bool;  (* has this scope flipped settled->unsettled in the current phase? *)
}
(* latest-per-entry registry AND the full historical list (Codex: distinguish counts) *)
let tracked_latest : (int, tracked) Hashtbl.t = Hashtbl.create 64
let tracked_all : tracked list ref = ref []
let next_sid = ref 0
let prev_valu_ref : game_valuation option ref = ref None  (* valuation before the current transition *)
let witness_events_latest = ref 0   (* activations over latest-per-entry scopes *)
let witness_events_all = ref 0      (* activations over all historical scopes *)
let flip_pairs = ref 0              (* scan-INVARIANT: # (scope, phase) pairs with >=1 flip *)

(* locally settled: no P0 node in [core] has a strictly improving switch along ANY
   outgoing edge (all arena edges), under strategy [strat] with valuation [valu]. *)
let scope_settled game nto strat valu core =
  List.for_all (fun k ->
    if pg_get_owner game k = plr_Even && strat.(k) >= 0 then
      let b = best_decision_by_valuation_ordering game nto valu k in
      node_valuation_ordering game nto valu.(strat.(k)) valu.(b) >= 0
    else true
  ) core

(* boundary witness between two valuations over a fixed scope S: among boundary targets
   {w outside S : some v in S -> w}, find the one whose path-component set changed with
   the greatest leading relevance vertex in the symmetric difference.  Returns
   (leading_coord d, leading_node, boundary_target w, added) or (-1,-1,-1,false). *)
let boundary_witness game core_set core_list before after =
  let boundary = ref TreeSet.empty_def in
  List.iter (fun v ->
    ns_iter (fun w -> if not (TreeSet.mem w core_set) then boundary := TreeSet.add w !boundary)
      (pg_get_successors game v)
  ) core_list;
  let dcoord = ref (-1) and dnode = ref (-1) and tgt = ref (-1) and added = ref false in
  TreeSet.iter (fun w ->
    let pb = valx before w and pa = valx after w in
    let sd = TreeSet.sym_diff pb pa in
    TreeSet.iter (fun z ->
      let p = pg_get_priority game z in
      if p > !dcoord || (p = !dcoord && z > !dnode)
      then (dcoord := p; dnode := z; tgt := w; added := TreeSet.mem z pa)
    ) sd
  ) !boundary;
  (!dcoord, !dnode, !tgt, !added)

(* Check all tracked scopes for settled->unsettled against the previous valuation,
   log each activation (boundary target w + leading coordinate d), update settled
   flags and prev_valu_ref.  Called at policy-call boundaries AND after each inner
   solve batch (via witness_hook). [tag] labels the causing operation. *)
let check_witnesses game nto strat tag =
  match !prev_valu_ref with
  | None -> prev_valu_ref := Some (evaluate_strategy game nto strat)
  | Some before ->
    let after = evaluate_strategy game nto strat in
    let handle set_count tr =
      let now = scope_settled game nto strat after tr.core_nodes in
      if tr.settled && not now then begin
        incr set_count;
        if not tr.flipped_this_phase then (tr.flipped_this_phase <- true; incr flip_pairs);
        let (d, dn, w, added) = boundary_witness game tr.core_set tr.core_nodes before after in
        prerr_string ("  WITNESS sid=" ^ string_of_int tr.sid ^
          " scope=" ^ desc_of game tr.entry ^ "#" ^ string_of_int tr.solve_idx ^
          " |S|=" ^ string_of_int (List.length tr.core_nodes) ^
          " cause=" ^ tag ^
          " -> UNSETTLED  boundary_target=" ^ (if w >= 0 then desc_of game w else "?") ^
          " leading_coord=" ^ string_of_int d ^ (if dn >= 0 then "@" ^ desc_of game dn else "") ^
          (if added then " (added)" else " (removed)") ^ "\n")
      end;
      tr.settled <- now
    in
    (* latest-per-entry *)
    Hashtbl.iter (fun _ tr -> handle witness_events_latest tr) tracked_latest;
    (* all-historical: separate settled flags would be needed per record; we track the
       same records (latest IS a subset of all), so count all-historical over the full
       list using a transient settled check that does not double-update the shared flag. *)
    List.iter (fun tr ->
      if not (Hashtbl.mem tracked_latest tr.entry && (Hashtbl.find tracked_latest tr.entry).sid = tr.sid)
      then begin
        (* this is a RETIRED historical record; check it independently *)
        let now = scope_settled game nto strat after tr.core_nodes in
        if tr.settled && not now then begin
          incr witness_events_all;
          let (d, _, w, _) = boundary_witness game tr.core_set tr.core_nodes before after in
          prerr_string ("  WITNESS(hist) sid=" ^ string_of_int tr.sid ^
            " scope=" ^ desc_of game tr.entry ^ "#" ^ string_of_int tr.solve_idx ^
            " cause=" ^ tag ^ " -> UNSETTLED boundary_target=" ^
            (if w >= 0 then desc_of game w else "?") ^ " leading_coord=" ^ string_of_int d ^ "\n")
        end;
        tr.settled <- now
      end
    ) !tracked_all;
    (* all = latest events + retired-historical events *)
    prev_valu_ref := Some after




(* schedule at a strongly-stuck checkpoint:
   Round        = solve EVERY snapshot candidate once (the agreed reference rule);
   HighestAnchor = solve only the ONE candidate whose core has the highest-priority
                   anchor (max core priority, ties by entry position) -- the schedule
                   Claude found gives n on friedmann but 2^n-1 on reversed centres;
   LowestEntry  = solve only the lowest-position entry candidate (2^n-1 both ways). *)
type schedule = Round | HighestAnchor | LowestEntry
let sched = ref Round

(* max priority on the graph return core of entry r (the "anchor" priority). *)
let anchor_priority game valu r =
  let core = graph_return_core game valu r in
  TreeSet.fold (fun k acc -> max (pg_get_priority game k) acc) core (-1)

let improvement_policy_rrs_roundrule game nto _state old_strategy valu =
  (* cross-phase witness: (old_strategy,valu) is the RESULT of the previous transition.
     Check all tracked scopes for settled->unsettled since the last check. *)
  if trace then check_witnesses game nto old_strategy "prev-transition";
  if exists_cross_improving game nto old_strategy valu then begin
    (* RR: fire the first admissible cross improving edge (deterministic). *)
    let fired = ref None in
    pg_iterate (fun v (_, pl, tr, _, _) ->
      if !fired = None && pl = plr_Even && old_strategy.(v) >= 0 then
        ns_iter (fun w ->
          if !fired = None && is_improving game nto old_strategy valu v w
             && not (is_back_edge valu v w)
          then fired := Some (v, w)
        ) tr
    ) game;
    let (v, w) = (match !fired with Some e -> e | None -> assert false) in
    rr_steps_total := !rr_steps_total + 1;
    let strategy = Array.copy old_strategy in
    strategy.(v) <- w;
    (strategy, ())
  end else begin
    (* Strongly stuck = one ROUND.  Snapshot every profitable back edge (r,t), then
       solve each candidate's GRAPH return core to a confined fixpoint, first sight
       included.  Snapshot the candidate ENTRIES r once (fixed), so the round is a
       single fair sweep over the snapshot, not a moving target. *)
    rounds_total := !rounds_total + 1;
    if trace then prerr_string ("ROUND " ^ string_of_int !rounds_total ^ ":\n");
    (* new phase: reset per-scope flip flags so each (scope,phase) pair counts once *)
    Hashtbl.iter (fun _ tr -> tr.flipped_this_phase <- false) tracked_latest;
    let candidates = ref [] in
    pg_iterate (fun r (_, pl, tr, _, _) ->
      if pl = plr_Even && old_strategy.(r) >= 0 then
        ns_iter (fun t ->
          if is_improving game nto old_strategy valu r t && is_back_edge valu r t
          then candidates := r :: !candidates
        ) tr
    ) game;
    (* dedupe entries; then service in INCREASING-RELEVANCE order (priority then
       position) to match the reference rule's scan (Codex). *)
    let seen = Hashtbl.create 16 in
    let all_ents = List.filter (fun r ->
      if Hashtbl.mem seen r then false else (Hashtbl.add seen r (); true)
    ) (List.rev !candidates) in
    let all_ents = List.sort (fun a b ->
      let pa = pg_get_priority game a and pb = pg_get_priority game b in
      if pa <> pb then compare pa pb else compare a b) all_ents in
    (* pick the candidate set to solve this round per the schedule *)
    let ents = match !sched with
      | Round -> all_ents
      | LowestEntry ->
          (match List.sort compare all_ents with [] -> [] | x :: _ -> [x])
      | HighestAnchor ->
          (match all_ents with [] -> [] | _ ->
            let best = List.fold_left (fun acc r ->
              match acc with
              | None -> Some r
              | Some b ->
                  let ar = anchor_priority game valu r and ab = anchor_priority game valu b in
                  if ar > ab || (ar = ab && r > b) then Some r else acc
            ) None all_ents in
            match best with Some r -> [r] | None -> [])
    in
    let strategy = Array.copy old_strategy in
    List.iter (fun r ->
      (* recompute the graph core at the CURRENT (possibly already-updated) strategy *)
      let cur_valu = evaluate_strategy game nto strategy in
      (* only solve if r still has a profitable back edge under the current strategy *)
      let still =
        let f = ref false in
        ns_iter (fun t ->
          if (not !f) && is_improving game nto strategy cur_valu r t
             && is_back_edge cur_valu r t then f := true
        ) (pg_get_successors game r);
        !f
      in
      if still then begin
        let core = graph_return_core game cur_valu r in
        (* snapshot pre-solve P0 choices on the core for the boundary-cause log *)
        let pre = TreeSet.fold (fun k acc ->
          if pg_get_owner game k = plr_Even && strategy.(k) >= 0 then (k, strategy.(k)) :: acc else acc) core [] in
        let before_valu = cur_valu in
        (* install the witness hook so in-solve batches are observed (U-activates-S) *)
        if trace then witness_hook := (fun strat -> check_witnesses game nto strat ("solve:" ^ desc_of game r));
        let n0 = confined_solve game nto core strategy in
        witness_hook := (fun _ -> ());
        if n0 > 0 then begin
          solves_total := !solves_total + 1;
          if trace then begin
            let changed = List.filter (fun (k, old) -> strategy.(k) <> old) pre in
            let max_src = List.fold_left (fun acc (k,_) -> max (pg_get_priority game k) acc) (-1) changed in
            let reactivation = Hashtbl.mem last_solve r in
            (* BOUNDARY-WITNESS (Codex's contract): over the solve of this core S,
               examine the full graph boundary {w outside S : some v in S has edge v->w}.
               For each boundary target w whose PATH-COMPONENT set changed, the witness
               coordinate is the greatest vertex (by relevance = priority then position)
               in the symmetric difference of w's path-component before vs after.
               Report the max such coordinate over all boundary targets. *)
            let after_valu = evaluate_strategy game nto strategy in
            let boundary = ref TreeSet.empty_def in
            TreeSet.iter (fun v ->
              ns_iter (fun w -> if not (TreeSet.mem w core) then boundary := TreeSet.add w !boundary)
                (pg_get_successors game v)
            ) core;
            let witness = ref (-1) and witness_node = ref (-1) in
            TreeSet.iter (fun w ->
              let pb = valx before_valu w and pa = valx after_valu w in
              let sd = TreeSet.sym_diff pb pa in
              TreeSet.iter (fun z ->
                let p = pg_get_priority game z in
                if p > !witness || (p = !witness && z > !witness_node)
                then (witness := p; witness_node := z)
              ) sd
            ) !boundary;
            prerr_string ("  SOLVE entry=" ^ desc_of game r ^
              (if reactivation then " [REACTIVATION]" else " [first]") ^
              " core_size=" ^ string_of_int (TreeSet.cardinal core) ^
              " switches=" ^ string_of_int n0 ^
              " max_switched_source_priority=" ^ string_of_int max_src ^
              " boundary_witness_coord=" ^ string_of_int !witness ^
              (if !witness_node >= 0 then " at=" ^ desc_of game !witness_node else "") ^
              " changed=[" ^ String.concat " " (List.map (fun (k,o) -> desc_of game k ^ ":" ^ desc_of game o ^ "->" ^ desc_of game strategy.(k)) changed) ^ "]\n")
          end;
          Hashtbl.replace last_solve r (List.map (fun (k,_) -> (k, strategy.(k))) pre);
          (* register the FIXED scope S for cross-phase witness tracking; it is settled
             right after its own solve.  A later solve at the same entry RETIRES the old
             record (it moves to history with its own settled flag) and creates a new
             latest record (Codex: distinguish latest-per-entry from all-historical). *)
          let core_list = TreeSet.elements core in
          let core_set = core in
          let tr = { sid = !next_sid; entry = r; solve_idx = !solves_total;
                     core_nodes = core_list; core_set; settled = true; flipped_this_phase = false } in
          incr next_sid;
          Hashtbl.replace tracked_latest r tr;
          tracked_all := tr :: !tracked_all;
          (* refresh prev_valu baseline so the next transition measures from here *)
          prev_valu_ref := Some (evaluate_strategy game nto strategy)
        end
      end
    ) ents;
    (strategy, ())
  end

let init_mode = ref `BestReward   (* `BestReward (default) | `AllBottom (worst-reward succ) *)

(* All-bottom initializer (Codex's intended start for the small fixtures): every
   Player-0 vertex points to its WORST-reward successor, which on sink games is the
   BOT sink (priority 1, odd = worst for Even).  This is the explicit all-BOT policy,
   not the container's last edge (which depends on successor numbering). *)
let initial_strategy_all_bottom game =
  let rew i = reward plr_Even (pg_get_priority game i) in
  Array.init (pg_size game) (fun i ->
    let tr = pg_get_successors game i in
    if (not (pg_isDefined game i)) || (pg_get_owner game i = plr_Odd) || (ns_isEmpty tr)
    then -1
    else ns_max tr (fun a b -> rew a > rew b))
    (* ns_max keeps the element not "less"; with lessf = (rew a > rew b) it keeps the
       MIN-reward successor (all-bottom: BOT, priority 1 odd, worst for Even) *)

let strategy_improvement_rrs_roundrule_policy game =
  rounds_total := 0; solves_total := 0; rr_steps_total := 0; eval_calls := 0;
  Hashtbl.clear last_solve; Hashtbl.clear tracked_latest; tracked_all := [];
  next_sid := 0; prev_valu_ref := None;
  witness_events_latest := 0; witness_events_all := 0; flip_pairs := 0;
  witness_hook := (fun _ -> ());
  let init = match !init_mode with
    | `BestReward -> initial_strategy_by_best_reward
    | `AllBottom -> initial_strategy_all_bottom in
  let result =
    strategy_improvement game init
      node_total_ordering_by_position
      improvement_policy_rrs_roundrule () true "STRIMPR_RRS_ROUNDRULE"
  in
  prerr_string ("[RRS+RoundRule keyless sched=" ^
                (match !sched with Round -> "round" | HighestAnchor -> "highanchor" | LowestEntry -> "lowentry") ^
                "] rounds=" ^ string_of_int !rounds_total ^
                " solves=" ^ string_of_int !solves_total ^
                " rr_steps=" ^ string_of_int !rr_steps_total ^
                " witness_events_latest=" ^ string_of_int !witness_events_latest ^
                " witness_events_allhist=" ^ string_of_int (!witness_events_latest + !witness_events_all) ^
                " flip_pairs=" ^ string_of_int !flip_pairs ^
                " eval_calls=" ^ string_of_int !eval_calls ^
                " nodes=" ^ string_of_int (pg_size game) ^ "\n");
  flush stderr;
  result

let mk ?(init=`BestReward) s = fun g ->
  sched := s; init_mode := init;
  universal_solve (universal_solve_init_options_verbose !universal_solve_global_options)
    strategy_improvement_rrs_roundrule_policy g

let register _ =
  register_sub_solver (mk Round) "rrsroundrule" "rrr"
    "RR-to-stuck then keyless snapshot-fair ROUND RULE (graph-core confined solve)";
  register_sub_solver (mk HighestAnchor) "rrsroundhigh" "rrrh"
    "RR-to-stuck then keyless ONE-core HIGHEST-ANCHOR schedule";
  register_sub_solver (mk LowestEntry) "rrsroundlow" "rrrl"
    "RR-to-stuck then keyless ONE-core LOWEST-ENTRY schedule";
  register_sub_solver (mk ~init:`AllBottom Round) "rrsroundbot" "rrrb"
    "RR-to-stuck ROUND RULE, ALL-BOTTOM (worst-reward) initial strategy"
