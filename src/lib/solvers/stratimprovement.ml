open Basics ;;
open Tcsset;;
open Tcsarray;;
open Tcsgraph;;
open Tcsbasedata;;
open Paritygame ;;
open Univsolve;;
open Transformations;;

(* hash tables and sets keyed by nodes use integer hashing/comparison *)
module IntTbl = Hashtbl.Make (struct type t = int let equal (a : int) b = a = b let hash (x : int) = x land max_int end);;


let solve' (game: paritygame) =
    (* let array_max a less = ArrayUtils.max_elt (fun x y -> if less x y then -1 else 1) a in *)

    let n = pg_size game in

    let msg_tagged v = message_autotagged v (fun _ -> "STRATIMPROV") in
    let msg_plain = message in


    let prio i = pg_get_priority game i in
    let pl i = pg_get_owner game i in
    let tra i = pg_get_successors game i in
    let isEven i = (prio i) mod 2 = 0 in
    let isOdd i = (prio i) mod 2 = 1 in
    let isP0 i = (pl i) = plr_Even in
    let isP1 i = (pl i) = plr_Odd in

    let lessRel i j =
        let pi = prio i in
        let pj = prio j in
            pi < pj || (pi = pj && i < j)
    in

    let lessRew i j =
        let pi = prio i in
        let pj = prio j in
        let fi = if pi mod 2 = 0 then 1 else -1 in
        let fj = if pj mod 2 = 0 then 1 else -1 in
            fi * pi < fj * pj || (pi = pj && fi * i < fj * j)
    in

    let module AscRewOrder = struct
      type t = int
      let compare x y = if lessRew x y then -1 else if lessRew y x then 1 else 0
    end in

    let module AscRewSet = Set.Make(AscRewOrder) in

    let module DescRelOrder = struct
      type t = int
      let compare x y = if lessRel x y then 1 else if lessRel y x then -1 else 0
    end in

    let module DescRelSet = Set.Make(DescRelOrder) in

    let module Graph =
       struct
         let make n =
         	(ref AscRewSet.empty, ref DescRelSet.empty, IntTbl.create n)

         let size (_, _, t) = IntTbl.length t

         let hasNode (a, d, t) n =
         	IntTbl.mem t n

         let hasEdge (a, d, t) n m =
         	(hasNode (a, d, t) n) && TreeSet.mem m (snd (IntTbl.find t n))

         let addNode (a, d, t) n =
         	if hasNode (a, d, t) n
         	then ()
         	else (a := AscRewSet.add n !a;
         	      d := DescRelSet.add n !d;
         	      IntTbl.add t n ((TreeSet.empty Int.compare), (TreeSet.empty Int.compare)))

         let addEdge (a, d, t) n m =
         	addNode (a, d, t) n;
         	addNode (a, d, t) m;
         	let (prevn, nextn) = IntTbl.find t n in
         	IntTbl.replace t n (prevn, TreeSet.add m nextn);
         	let (prevm, nextm) = IntTbl.find t m in
         	IntTbl.replace t m (TreeSet.add n prevm, nextm)

         let delEdge (a, d, t) n m =
         	if hasEdge (a, d, t) n m
         	then let (prevn, nextn) = IntTbl.find t n in
                 IntTbl.replace t n (prevn, TreeSet.remove m nextn);
                 let (prevm, nextm) = IntTbl.find t m in
                 IntTbl.replace t m (TreeSet.remove n prevm, nextm)
         	else ()

         let delNode (a, d, t) n =
         	if hasNode (a, d, t) n
         	then let (prev, next) = IntTbl.find t n in
         		 (a := AscRewSet.remove n !a;
         	      d := DescRelSet.remove n !d;
         	      TreeSet.iter (fun i -> delEdge (a, d, t) i n) prev;
         	      TreeSet.iter (fun i -> delEdge (a, d, t) n i) next;
         	      IntTbl.remove t n)
         	else ()

         let prev (a, d, t) n =
         	fst (IntTbl.find t n)

         let next (a, d, t) n =
         	snd (IntTbl.find t n)

         let iterAsc (a, d, t) f = AscRewSet.iter f (!a)

         let iterDesc (a, d, t) f = DescRelSet.iter f (!d)

         let iter (a, d, t) f = IntTbl.iter f t

         let subGraphByEdgePred gr pred =
         	let gr' = make 10 in
         	let add n e = if pred n e then addEdge gr' n e else () in
         		iter gr (fun n (_, e) -> TreeSet.iter (add n) e);
         		gr'

         let subGraphByNodeClosure (a, d, t) nex init =
         	let gr' = make 10 in
         	let rec iterate x =
         		if hasNode gr' x then ()
         		else (add x; TreeSet.iter iterate (nex x))
         	and add n =
         		addNode gr' n;
         		let (pr, ne) = IntTbl.find t n in
         		(TreeSet.iter (fun x -> if (hasNode gr' x)
         		                       then addEdge gr' x n else ()) pr;
         		 TreeSet.iter (fun x -> if (hasNode gr' x)
         		                       then addEdge gr' n x else ()) ne) in
           iterate (init);
           gr'

           let formatgraph (a, d, t) =
           	IntTbl.fold (fun n (_, e) s -> s ^ (string_of_int n) ^ (TreeSet.format string_of_int e) ^ "\n") t ""

    end in

    let formatvaluentry (a, b, c) =
         let t = DescRelSet.fold (fun el s -> s ^ (string_of_int el) ^", ") b "" in
         (string_of_int a) ^ " [" ^ t ^ "] " ^ (string_of_int c)
    in
    (*
    let formatvalu valu =
    	let s = ref "" in
		for i = 0 to n - 1 do
    		s := !s ^ (string_of_int i) ^ " : " ^ formatvaluentry valu.(i) ^ "\n"
    	done;
    	!s
    in
*)
    let lessValu valu x y =
      let symdiff (i: DescRelSet.t) (j: DescRelSet.t) =
          DescRelSet.union (DescRelSet.diff i j) (DescRelSet.diff j i)
      in
      let (u, p, e) = valu.(x) in
      let (v, q, f) = valu.(y) in
        (lessRew u v) ||
        ((u = v) &&
        (let r = symdiff p q in
           if DescRelSet.cardinal r = 0 then
             ((isOdd v) && e < f) || ((isEven v) && e > f)
           else
             let w = DescRelSet.min_elt r in
             ((isEven w) && DescRelSet.mem w q) || ((isOdd w) && DescRelSet.mem w p)))
    in


    (* reach sets are marked with a stamp in [reach_mark] and listed as [members] *)
    let reach_mark = Array.make n 0 in
    let reach_ctr = ref 0 in

    let subvaluation valu gr w =
      (* the nodes reaching [start] backwards without passing through [skip] *)
      let buildReachSet start skip =
        incr reach_ctr;
        let c = !reach_ctr in
        let members = ref [start] in
        reach_mark.(start) <- c;
        let rec go x =
          TreeSet.iter (fun v -> if v <> skip && reach_mark.(v) <> c then (
                          reach_mark.(v) <- c; members := v :: !members; go v)) (Graph.prev gr x)
        in
        go start;
        (c, !members)
      in
      let mem v (c, _) = reach_mark.(v) = c in
      let iter f (_, members) = List.iter f members in
      let innerLoop u =
        let adder' m u v =
          if mem v m then ()
          else let (a, b, c) = valu.(v) in
          	valu.(v) <- (a, DescRelSet.add u b, c);
        in
        let deleter m x =
          TreeSet.iter (fun y -> if mem y m
                                then () else (
                                	Graph.delEdge gr x y;
                                )) (Graph.next gr x)
        in
            if not (lessRel w u) then ()
            else (
				 if isEven u
            then let m = buildReachSet w u in
            		(
            		 Graph.iter gr (fun v _ -> adder' m u v);
            		 deleter m u;
            		 iter (deleter m) m)
            else let m = buildReachSet u w in
            		(
            		 iter (fun v ->
            		               let (a, b, c) = valu.(v) in
            		               	valu.(v) <- (a, DescRelSet.add u b, c);

            		               	) m;
            		 iter (fun x -> if x = u then () else deleter m x) m)
        )
      in
    	Graph.iter gr (fun x _ ->  valu.(x) <- (w, DescRelSet.empty, 0));
    	Graph.iterDesc gr innerLoop;
    	let distIter n i = let (p0, p1, _) = valu.(n) in valu.(n) <- (p0, p1, i) in
		if isEven w
		then GraphUtils.iterate_with_maximal_distance_single_loop2 (Pgdyngraph.node_occurrence ()) (w, (fun n -> TreeSet.to_iterator (Graph.prev gr n)),
		                                                           (fun n -> TreeSet.to_iterator (Graph.next gr n))) distIter
		else GraphUtils.iterate_with_minimal_distance2 (Pgdyngraph.node_occurrence ()) (w, (fun n -> TreeSet.to_iterator (Graph.prev gr n))) distIter
    in


	let stamps = Array.make n 0 in
	let stamp_ctr = ref 0 in
	let valuation valu gr =
		let work w =
			let gr' = Graph.subGraphByNodeClosure gr (Graph.prev gr) w in
            let delEdge x y =
            	if Graph.hasNode gr' y
            	then ()
            	else (Graph.delEdge gr x y)
            in
				subvaluation valu gr' w;
				Graph.iter gr' (fun x _ -> TreeSet.iter (delEdge x) (Graph.next gr x));
		in
		let iter n =
			let (w, _, _) = valu.(n) in
				(* is some x with an edge n -> x backwards reachable from n via
				   nodes k' with n = k' or lessRel k' n?  DFS with stamps *)
				let reach () =
				  incr stamp_ctr; let st = !stamp_ctr in
				  let rec go m =
				    if stamps.(m) = st then false
				    else (stamps.(m) <- st;
				          Graph.hasEdge gr n m ||
				          TreeSet.exists (fun k' -> (n = k' || lessRel k' n) && go k') (Graph.prev gr m))
				  in go n in
				if (w = -1) && reach ()
				then work n else ()
		in

(*			msg_tagged 3 (fun _ -> "Entering valuation on:\n");
			msg_tagged 3 (fun _ -> Graph.formatgraph gr); *)
            Graph.iterAsc gr iter;
(*            msg_tagged 3 (fun _ -> "Made valuation:\n");
            msg_tagged 3 (fun _ -> (formatvalu valu)^"\n") *)
	in


    (* ----- Solve ----- *)

    msg_tagged 2 (fun _ -> "Starting strategy improvement algorithm\n");
    if !verbosity > 2 then (
	    msg_tagged 3 (fun _ -> "Considering game: \n");
	    print_game game
	);

    let valu = Array.make n (-1, DescRelSet.empty, 0) in
    let strategy = Array.make n (-1) in
    let v0 = ref (TreeSet.empty Int.compare) in
    let ggraph = Graph.make n in


    (* Initial v0 + strategy *)
    for i = 0 to n - 1 do
    	if isP1 i
    	then ()
    	else (strategy.(i) <- ns_max (tra i) lessRew;
    	      v0 := TreeSet.add i (!v0))
    done;

    (* Game graph *)
    for i = 0 to n - 1 do
    	Graph.addNode ggraph i;
    	let arr = tra i in
    	ns_iter (fun w -> Graph.addEdge ggraph i w) arr
    done;

    (* Strategy improvement *)
    let changed = ref true in
    let counter = ref 0 in

    let selPred u v = (isP1 u) || (strategy.(u) = v) in
    	while (!changed) do
   		    incr counter;
   		    msg_tagged 2 (fun _ -> "Iteration: " ^ string_of_int !counter ^ "\r");
    		changed := false;
    		Array.fill valu 0 n (-1, DescRelSet.empty, 0);
    		valuation valu (Graph.subGraphByEdgePred ggraph selPred);
    		if !verbosity > 2 then (
    			let g = subgame_by_edge_pred game selPred in
    			for i = 0 to n - 1 do
    				pg_set_desc g i (Some ((string_of_int i) ^ " : " ^ formatvaluentry valu.(i)))
    			done;
    			msg_tagged 3 (fun _ -> "Made valuation:\n");
    			print_game g
    		);
    		let stratUpd x =
    			let w = ns_max (tra x) (lessValu valu) in
    				if lessValu valu strategy.(x) w
    				then (strategy.(x) <- w;
    				      changed := true)
    			    else ()
    		in
    			TreeSet.iter stratUpd (!v0)
    	done;

    msg_plain 2 (fun _ -> "\n");

    (* Finished *)
    let solution = sol_create game in
    Array.iteri (fun i (w, _, _) -> solution.(i) <- plr_benefits (prio w)) valu;
    let strategy = Array.make n (-1) in
    	for i = 0 to n - 1 do
    		strategy.(i) <-	if isP0 i
    				then ns_max (tra i) (lessValu valu)
    				else ns_max (tra i) (fun x y -> (lessValu valu) y x)
    	done;
    (solution, strategy);;

(*
let solve'' game =
	let game' = alternating_transformation game true in
	let (sol, strat) = solve' game' in
	let (sol', strat') = alternating_revertive_restriction game game' sol strat in
	for i = 0 to Array.length game - 1 do
		let (_, pl, _, _) = game.(i) in
		if sol'.(i) != pl then strat'.(i) <- -1
	done;
	(sol', strat');;
*)

let solve game =
	let opt = (universal_solve_init_options_verbose !universal_solve_global_options) in
	universal_solve opt solve' game;;


let register _ =
    Solverregistry.register_solver solve "stratimprove" "si" "use the strategy improvement algorithm due to Jurdzinski / Voege";;


