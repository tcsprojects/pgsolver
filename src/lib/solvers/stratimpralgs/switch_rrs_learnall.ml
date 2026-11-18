open Stratimpralgs;;
open Basics;;
open Paritygame;;
open Tcsset;;
open Tcsbasedata;;
open Univsolve;;
open Tcsarray;;
open Tcslist;;
open Tcsstrings;;

(* Algorithm 2: RR-on-edges to strongly stuck, then LEARN ALL, continue.

   Same gated RR phase as Algorithm 1 (fire improving CROSS edges; a back edge
   is skipped).  At a strongly-stuck point, instead of merely applying all the
   remaining (strong back) improving edges, we LEARN a structure for each
   profitable back edge and remember it, so that when the same structure recurs
   later we replay the learned resolution instead of re-deriving it.

   Learned structure (following the Lean/LaTeX region-learning design):
   - A profitable back edge (r, t) exposes a RETURN SUPPORT S: the vertices whose
     current best-response play returns to the entry r, restricted to the region.
   - We learn, for the support S (its identity is the vertex SET), the Player-0
     internal policy that RR+apply-all eventually settles on inside S.  Concretely
     we store, keyed by S, the per-node choice map learned when the region is
     resolved.
   - REPLAY: at a later stuck point, if the current region's support S is already
     in the library, we re-impose the stored internal Player-0 choices on S in one
     step (replay), rather than letting the apply-all grind re-derive them.

   This is a pragmatic realisation of the "fix the internal policy, retain
   Player-1 branching, recompute against current exits" contract: the stored
   internal policy is replayed; Player-1's branches and the exits are whatever the
   current valuation says. *)

let valx valu i = let (_, x, _) = valu.(i) in x

let is_improving game nto old_strategy valu v w =
  node_valuation_ordering game nto valu.(old_strategy.(v)) valu.(w) < 0

let is_back_edge valu v w = TreeSet.mem v (valx valu w)

let first_edge game v =
  let n = pg_size game in
  let i = ref ((v + 1) mod n) in
  while (pg_get_owner game !i = plr_Odd) do i := (!i + 1) mod n done;
  (!i, ns_some (pg_get_successors game !i))

let next_edge game (v, w) =
  let tr = Array.of_list (ns_nodes (pg_get_successors game v)) in
  let idx = ref 0 in
  while (tr.(!idx) <> w) do incr idx done;
  if !idx + 1 < Array.length tr then (v, tr.(!idx + 1))
  else first_edge game v

let apply_all game nto old_strategy valu =
  Array.mapi (fun i j ->
    if j = -1 then -1
    else let k = best_decision_by_valuation_ordering game nto valu i in
         if node_valuation_ordering game nto valu.(j) valu.(k) < 0 then k else j
  ) old_strategy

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

(* Return support of a profitable back edge (r,t): the set of vertices from which
   the current combined (sigma, best-response-counter) step reaches r before
   leaving, following sigma at P0 nodes and all arena edges at P1 nodes, staying
   within the set of nodes whose play returns to r.  We approximate the Lean
   returnSupport by: nodes k with r in the path-component of k's valuation AND k in
   the path-component of r's valuation would be the SCC; we use the back-edge
   critical set exactly as switch_snare computes it (sigma-consistent paths from t
   back to r). *)
let learn_support game old_strategy valu r t =
  let sna = ref TreeSet.empty_def in
  let todo = ref (TreeSet.singleton_def t) in
  while not (TreeSet.is_empty !todo) do
    let k = TreeSet.min_elt !todo in
    todo := TreeSet.remove k !todo;
    if (not (TreeSet.mem k !sna)) && (TreeSet.mem r (valx valu k)) then begin
      sna := TreeSet.add k !sna;
      let pl = pg_get_owner game k in
      let tr = pg_get_successors game k in
      if pl = plr_Even then todo := TreeSet.add old_strategy.(k) !todo
      else ns_iter (fun j -> todo := TreeSet.add j !todo) tr
    end
  done;
  TreeSet.add r !sna

(* The library: key -> (core node list, learned internal P0 policy assoc).
   For full-response replay we store the core so we can re-optimize it. *)
let library : (string, int list) Hashtbl.t = Hashtbl.create 256
let distinct_regions = ref 0
let swoop_total = ref 0
let replay_total = ref 0
let region_solve_total = ref 0
let core_miss_total = ref 0   (* # replays where current core needs a P0 node outside stored core *)
let max_core_growth = ref 0   (* max (current core size - stored core size) seen at a replay *)
(* full_response: if true, replay fully re-optimizes the core to a local fixpoint
   against the current valuation (one-shot region solve); else partial nudge. *)
let full_response = ref false
let scoped = ref false
(* core_update (track-b hardening): if true, on a key HIT the stored core is
   REPLACED by the union of the stored core and the CURRENT core_of, so the library
   entry GROWS to cover newly-needed nodes.  This closes the "frozen core" exploit:
   even if (r,p) recurs with a larger correct core, replay re-optimizes the grown
   union, so a growing-core adversary cannot force apply-all grinding. *)
let core_update = ref false
let core_updates_total = ref 0
let trace = (try Sys.getenv "RRSL_TRACE" = "1" with Not_found -> false)
let desc_of game k = match pg_get_desc game k with Some s -> s | None -> string_of_int k
let show_core game lst = "[" ^ String.concat " " (List.map (fun k -> desc_of game k ^ "/p" ^ string_of_int (pg_get_priority game k)) lst) ^ "]"

(* ---- Keying variants (selectable) -------------------------------------- *)
(* 0 = raw support set;  a = collapse matched selector pairs;
   b = priority-multiset skeleton of the core;  c = (entry, dominating even prio). *)
let key_mode = ref 'c'

let support_key s = List.sort compare (TreeSet.elements s)

(* The returning core of support S w.r.t. entry r: nodes of S that reach r within S. *)
let core_of game old_strategy s r =
  let in_s k = TreeSet.mem k s in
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
        else if in_s x then begin
          let pl = pg_get_owner game x in
          if pl = plr_Even then (if in_s old_strategy.(x) || old_strategy.(x) = r then todo := TreeSet.add old_strategy.(x) !todo)
          else ns_iter (fun j -> if in_s j || j = r then todo := TreeSet.add j !todo) (pg_get_successors game x)
        end
      end
    done;
    !ok
  in
  TreeSet.filter (fun k -> k = r || reaches_r k) s

(* Variant (a): collapse matched selector pairs.  Two nodes in S are the "same
   slot" if they share owner and priority and lead (in one step) to disjoint
   lower targets with a common structure.  We approximate game-agnostically:
   replace each node by (owner, priority) IF it is a P1 node with >=2 successors
   (a selector), else by its node id.  This merges v(i,j)/w(i,j)-style matched
   pairs (same owner/priority selectors) while keeping genuine core nodes distinct. *)
let key_a game old_strategy s r =
  let core = core_of game old_strategy s r in
  let toks = TreeSet.fold (fun k acc ->
    let pl = pg_get_owner game k in
    let deg = ns_size (pg_get_successors game k) in
    let tok =
      if pl = plr_Odd && deg >= 2 then (-1, pg_get_priority game k)  (* selector slot *)
      else (k, pg_get_priority game k)
    in tok :: acc) core []
  in List.sort compare toks

(* Variant (b): priority-multiset skeleton of the core. *)
let key_b game old_strategy s r =
  let core = core_of game old_strategy s r in
  (pg_get_priority game r, List.sort compare (TreeSet.fold (fun k acc -> pg_get_priority game k :: acc) core []))

(* Variant (c): (entry, dominating even priority of the core).  GADGET-AWARE:
   assumes each bit has a distinct EVEN priority. *)
let key_c game old_strategy s r =
  let core = core_of game old_strategy s r in
  let maxeven = TreeSet.fold (fun k acc ->
    let p = pg_get_priority game k in
    if p mod 2 = 0 && p > acc then p else acc) core (-1) in
  (r, maxeven)

(* Variant (d): (entry, MAX priority on the returning core).  Game-agnostic: no
   evenness assumption.  The max priority is the dominating vertex of the cycle the
   back edge closes (the snare's defining priority). *)
let key_d game old_strategy s r =
  let core = core_of game old_strategy s r in
  let maxp = TreeSet.fold (fun k acc -> max (pg_get_priority game k) acc) core (-1) in
  (r, maxp)

(* Variant (e): just (MAX priority on the returning core) -- drop the entry too.
   Most game-agnostic: identify a region purely by which dominating-priority cycle
   it closes, regardless of where it was entered. *)
let key_e game old_strategy s r =
  let core = core_of game old_strategy s r in
  TreeSet.fold (fun k acc -> max (pg_get_priority game k) acc) core (-1), 0

(* A uniform key as an int list (hash on marshalled form for a/b/c/d/e). *)
let region_key game old_strategy s r : string =
  match !key_mode with
  | '0' -> Marshal.to_string (support_key s) []
  | 'a' -> Marshal.to_string (key_a game old_strategy s r) []
  | 'b' -> Marshal.to_string (key_b game old_strategy s r) []
  | 'd' -> Marshal.to_string (key_d game old_strategy s r) []
  | 'e' -> Marshal.to_string (key_e game old_strategy s r) []
  | _   -> Marshal.to_string (key_c game old_strategy s r) []

(* Core node list for support S / entry r. *)
let core_nodes game old_strategy s r = TreeSet.elements (core_of game old_strategy s r)

(* Full-response replay: re-optimize the P0 nodes of [core] to a LOCAL FIXPOINT
   against the current valuation (one-shot region solve).  Returns the number of
   switches made (0 if already optimal). *)
let eval_calls = ref 0
let resolve_core game nto core strategy =
  let changed = ref true in
  let total = ref 0 in
  let iters = ref 0 in
  while !changed && !iters < 1000 do
    changed := false;
    incr iters;
    incr eval_calls;
    let valu = evaluate_strategy game nto strategy in
    List.iter (fun k ->
      if pg_get_owner game k = plr_Even && strategy.(k) >= 0 then begin
        let b = best_decision_by_valuation_ordering game nto valu k in
        if node_valuation_ordering game nto valu.(strategy.(k)) valu.(b) < 0 then begin
          strategy.(k) <- b; changed := true; incr total
        end
      end
    ) core
  done;
  !total

(* SCOPED full-response: re-optimize the core's P0 nodes using a SCOPED valuation.
   The profile of an in-region node is computed by walking the strategy/counter
   within the region until it exits to a node whose profile is read from the
   CACHED global valuation [gvalu] (exits are fixed during a region solve).  This
   avoids a full global evaluate_strategy per best-response round.  The scoped
   profile of node k = (walk until exit e) : we reuse the global profile of the
   first exit node reached and prepend the in-region vertices above the cycle
   node, approximated by the global valuation's own ordering on the exit targets.
   To stay correct we DO one scoped valuation by: for each core P0 node, its
   candidate value under a successor s is gvalu.(s) if s is an exit, else the
   current scoped estimate of s.  We iterate this to a fixpoint on the core only
   (a Bellman-style local relaxation over the small core), using the global
   ordering to compare. *)
let core_set core = List.fold_left (fun acc k -> TreeSet.add k acc) TreeSet.empty_def core

let scoped_resolve_core game nto core gvalu strategy =
  let cset = core_set core in
  let in_core k = TreeSet.mem k cset in
  (* local profile estimate per core node; initialise from global valu *)
  let est = Hashtbl.create 64 in
  List.iter (fun k ->
    let p = if strategy.(k) >= 0 then gvalu.(strategy.(k)) else gvalu.(k) in
    Hashtbl.replace est k p) core;
  let prof_of_succ s =
    if s < 0 then gvalu.(0)  (* should not happen; guard *)
    else if in_core s then (match Hashtbl.find_opt est s with Some p -> p | None -> gvalu.(s))
    else gvalu.(s)   (* exit: fixed global profile *)
  in
  let changed = ref true in
  let total = ref 0 in
  let iters = ref 0 in
  while !changed && !iters < 10000 do
    changed := false; incr iters;
    List.iter (fun k ->
      if pg_get_owner game k = plr_Even && strategy.(k) >= 0 then begin
        (* best successor by scoped profile *)
        let best = ref strategy.(k) in
        ns_iter (fun w ->
          if node_valuation_ordering game nto (prof_of_succ !best) (prof_of_succ w) < 0
          then best := w
        ) (pg_get_successors game k);
        if !best <> strategy.(k) then begin
          strategy.(k) <- !best; changed := true; incr total
        end;
        Hashtbl.replace est k (prof_of_succ strategy.(k))
      end
    ) core
  done;
  !total

let improvement_policy_rrs_learnall game nto _cursor old_strategy valu =
  if exists_cross_improving game nto old_strategy valu then begin
    (* fixed-order deterministic scan for the first admissible cross improving edge *)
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
    let strategy = Array.copy old_strategy in
    strategy.(v) <- w;
    (strategy, (0, 0))
  end else begin
    (* Strongly stuck.  Collect every profitable back edge (r,t). *)
    swoop_total := !swoop_total + 1;
    if trace then prerr_string ("SWOOP " ^ string_of_int !swoop_total ^ ":\n");
    let strategy = Array.copy old_strategy in
    let replayed = ref false in
    pg_iterate (fun r (_, pl, tr, _, _) ->
      if pl = plr_Even && old_strategy.(r) >= 0 then
        ns_iter (fun t ->
          if is_improving game nto old_strategy valu r t && is_back_edge valu r t then begin
            let s = learn_support game old_strategy valu r t in
            let key = region_key game old_strategy s r in
            (match Hashtbl.find_opt library key with
             | Some core ->
                 (* DIAGNOSTIC: does the CURRENT correct core need a P0 node
                    outside the STORED (frozen) core?  If so, full-response replay
                    (which only re-optimizes stored-core nodes) cannot reach it --
                    the frozen-core exploit.  We compare the current core_of to the
                    stored node list. *)
                 let cur_core = core_of game old_strategy s r in
                 let stored_set = List.fold_left (fun a k -> TreeSet.add k a) TreeSet.empty_def core in
                 let grew = TreeSet.cardinal cur_core - List.length core in
                 if grew > !max_core_growth then max_core_growth := grew;
                 let miss = TreeSet.exists (fun k ->
                   (not (TreeSet.mem k stored_set)) && pg_get_owner game k = plr_Even
                   && old_strategy.(k) >= 0
                   && (let b = best_decision_by_valuation_ordering game nto valu k in
                       node_valuation_ordering game nto valu.(old_strategy.(k)) valu.(b) < 0)
                 ) cur_core in
                 if miss then core_miss_total := !core_miss_total + 1;
                 (* track-b hardening: grow the stored core to cover the current
                    correct core, so replay re-optimizes the union (defeats the
                    frozen-core exploit). *)
                 let core =
                   if !core_update && (grew > 0 || miss) then begin
                     let u = TreeSet.union cur_core stored_set in
                     let lst = TreeSet.elements u in
                     Hashtbl.replace library key lst;
                     core_updates_total := !core_updates_total + 1;
                     lst
                   end else core
                 in
                 if !full_response then begin
                   (* one-shot: re-optimize the core (scoped or global) *)
                   if trace then prerr_string ("  REPLAY entry=" ^ desc_of game r ^ " key-core=" ^ show_core game core ^ " cur-core=" ^ show_core game (TreeSet.elements cur_core) ^ "\n");
                   let n0 =
                     if !scoped then scoped_resolve_core game nto core valu strategy
                     else resolve_core game nto core strategy in
                   if n0 > 0 then begin
                     replayed := true; replay_total := !replay_total + 1;
                     region_solve_total := !region_solve_total + 1
                   end
                 end else begin
                   (* partial improvement-safe nudge *)
                   List.iter (fun k ->
                     if pg_get_owner game k = plr_Even && strategy.(k) >= 0 then begin
                       let b = best_decision_by_valuation_ordering game nto valu k in
                       if node_valuation_ordering game nto valu.(strategy.(k)) valu.(b) < 0
                       then (strategy.(k) <- b; replayed := true)
                     end) core;
                   if !replayed then replay_total := !replay_total + 1
                 end
             | None -> ())
          end
        ) tr
    ) game;
    if !replayed then (strategy, (0, 0))
    else begin
      (* No learned region applied: apply-all step, and LEARN exposed cores. *)
      let strategy = apply_all game nto old_strategy valu in
      pg_iterate (fun r (_, pl, tr, _, _) ->
        if pl = plr_Even && old_strategy.(r) >= 0 then
          ns_iter (fun t ->
            if is_improving game nto old_strategy valu r t && is_back_edge valu r t then begin
              let s = learn_support game old_strategy valu r t in
              let key = region_key game old_strategy s r in
              if not (Hashtbl.mem library key) then begin
                Hashtbl.replace library key (core_nodes game old_strategy s r);
                if trace then prerr_string ("  LEARN entry=" ^ desc_of game r ^ " core=" ^ show_core game (core_nodes game old_strategy s r) ^ "\n");
                incr distinct_regions
              end
            end
          ) tr
      ) game;
      (strategy, (0, 0))
    end
  end

let strategy_improvement_rrs_learnall_policy game =
  Hashtbl.clear library;
  distinct_regions := 0; swoop_total := 0; replay_total := 0; region_solve_total := 0; eval_calls := 0;
  core_miss_total := 0; max_core_growth := 0; core_updates_total := 0;
    let result =
    strategy_improvement game initial_strategy_by_best_reward
      node_total_ordering_by_position
      improvement_policy_rrs_learnall (0, 0) true "STRIMPR_RRS_LEARNALL"
  in
  prerr_string ("[RRS+LearnAll key=" ^ String.make 1 !key_mode ^
                (if !full_response then " full" else " partial") ^ "] swoops=" ^ string_of_int !swoop_total ^
                " distinct_regions=" ^ string_of_int !distinct_regions ^
                " replays=" ^ string_of_int !replay_total ^
                " region_solves=" ^ string_of_int !region_solve_total ^
                " core_miss=" ^ string_of_int !core_miss_total ^
                " max_core_growth=" ^ string_of_int !max_core_growth ^
                " core_updates=" ^ string_of_int !core_updates_total ^
                " eval_calls=" ^ string_of_int !eval_calls ^
                " nodes=" ^ string_of_int (pg_size game) ^ "\n");
  result

let mk ?(cu=false) km fr sc = fun g ->
  key_mode := km; full_response := fr; scoped := sc; core_update := cu;
  universal_solve (universal_solve_init_options_verbose !universal_solve_global_options)
    strategy_improvement_rrs_learnall_policy g

let register _ =
  register_sub_solver (mk '0' false false) "rrslearnall0" "rl0" "RR learn-all, key=raw-support (partial replay)";
  register_sub_solver (mk 'a' false false) "rrslearnalla" "rla" "RR learn-all, key=collapse-selector-pairs";
  register_sub_solver (mk 'b' false false) "rrslearnallb" "rlb" "RR learn-all, key=priority-skeleton";
  register_sub_solver (mk 'c' false false) "rrslearnallc" "rlc" "RR learn-all, key=(entry,dom-even-prio), partial replay";
  register_sub_solver (mk 'c' true  false) "rrslearnallcf" "rlcf" "RR learn-all, key=c (even-prio), FULL-response replay (global eval)";
  register_sub_solver (mk 'c' true  true)  "rrslearnallcs" "rlcs" "RR learn-all, key=c, FULL-response replay (SCOPED eval)";
  register_sub_solver (mk 'd' true  false) "rrslearnalldf" "rldf" "RR learn-all, key=d (entry,max-prio; game-agnostic), FULL-response";
  register_sub_solver (mk 'e' true  false) "rrslearnallef" "rlef" "RR learn-all, key=e (max-prio only; most agnostic), FULL-response";
  register_sub_solver (mk 'b' true  false) "rrslearnallbf" "rrslearnallbf" "RR learn-all, key=priority-skeleton, FULL-response replay";
  (* track-b HARDENED variants: grow the stored core on re-learn (core_update). *)
  register_sub_solver (mk ~cu:true 'd' true false) "rrslearnalldfu" "rldfu" "RR learn-all, key=d, FULL-response + CORE-UPDATE (hardened)";
  register_sub_solver (mk ~cu:true 'e' true false) "rrslearnallefu" "rlefu" "RR learn-all, key=e, FULL-response + CORE-UPDATE (hardened)"
