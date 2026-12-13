open Basics ;;
open Paritygame ;;
open Univsolve;;
open Transformations;;
open Tcsarray;;
open Tcslist;;


let array_max a less = ArrayUtils.max_elt (fun x y -> if less x y then -1 else 1) a


let msg_tagged v = message_autotagged_newline v (fun _ -> "OPTSTRATIMPR");;
let msg_plain = message;;


type estentry = PosInfty | Escape of int array;;
type estimation = estentry array [@@warning "-34"];;


let compare est1 = function
	PosInfty -> (match est1 with PosInfty -> 0 | _ -> -1)
|	Escape esc2 -> match est1 with
        PosInfty -> 1
    |   Escape esc1 ->
            let rec compare'' = function
                0 -> 0
            |   j -> let c = compare esc1.(j-1) esc2.(j-1) in
                     if c = 0 then compare'' (j-1)
                     else if j mod 2 = 0 then c else -c
            in
                compare'' (Array.length esc1)

(* [compare_add est1 est2 pr] = [compare est1 (add_est est2 pr)], without
   building the sum *)
let compare_add est1 est2 pr =
	match est2 with
		PosInfty -> (match est1 with PosInfty -> 0 | _ -> -1)
	|	Escape esc2 -> match est1 with
			PosInfty -> 1
		|	Escape esc1 ->
				let rec cmp j =
					if j = 0 then 0
					else let b = if j = pr then esc2.(j-1) + 1 else esc2.(j-1) in
					     let c = Int.compare esc1.(j-1) b in
					     if c = 0 then cmp (j-1)
					     else if j mod 2 = 0 then c else -c
				in
				cmp (Array.length esc1)

let add_est est pr =
	match est with
		Escape esc ->
            let esc' = Array.copy esc in
            if pr > 0 then esc'.(pr - 1) <- esc'.(pr - 1) + 1;
            Escape esc'
    |	other -> other;;

let initial_estimation game d =
	let n = pg_size game in
	let rew = reward plr_Even in
	Array.init n (fun i -> let pl = pg_get_owner game i in
			       let delta = pg_get_successors game i in
			       let e = Array.make d 0 in
			       if pl = plr_Odd then (
				 let pr = ns_fold (fun pr j -> let pr' = pg_get_priority game j in
							       if rew pr' > rew pr	then pr	else pr'
						  ) (2 * d) delta in
				 if pr > 0 then e.(pr - 1) <- 1
			       );
			       Escape e
	);;

let format_estentry = function PosInfty -> "+oo" | Escape esc ->
	ListUtils.format (fun (i, v) -> string_of_int i ^ ":" ^ string_of_int v) (List.filter (fun (_, v) -> v != 0) (Array.to_list (Array.mapi (fun i v -> (i + 1, v)) esc)))

let improvement_arena (game: paritygame) estimation =
	subgame_by_edge_pred game (fun u v ->
		compare_add estimation.(u) estimation.(v) (pg_get_priority game v) <= 0
	);;

let zero_arena arena estimation =
	let pred u v = compare_add estimation.(u) estimation.(v) (pg_get_priority arena v) = 0 in
	subgame_by_edge_pred arena (fun u v -> let pl = pg_get_owner arena u in
					       let delta = pg_get_successors arena u in
					       (pred u v) && ((pl = plr_Odd) || (ns_forall (pred u) delta))
	);;

let is_infty = function PosInfty -> true | _ -> false;;

let is_zero = function Escape esc -> ArrayUtils.forall esc (fun _ e -> e = 0) | _ -> false;;

let counter_strategy zero_arena estimation =
	let seed = collect_nodes zero_arena (fun i (_, pl, delta, _, _) -> pl = plr_Even && ns_size delta = 0 && (not (is_infty estimation.(i)))) in
	let strat = Array.make (pg_size zero_arena) (-1) in
	let _ = attr_closure_inplace zero_arena strat plr_Odd seed in
	strat;;

let addition d = function
 	(PosInfty, _) -> PosInfty
|	(_, PosInfty) -> PosInfty
|	(Escape a, Escape b) -> Escape (Array.mapi (fun i x -> x + b.(i)) a);;

let subtraction d = function
	(PosInfty, PosInfty) -> Escape (Array.make d 0)
|	(PosInfty, _) -> PosInfty
|	(_, PosInfty) -> failwith "neg infty"
|	(Escape a, Escape b) -> Escape (Array.mapi (fun i x -> x - b.(i)) a);;

let improv_pot game d (u, v) est =
    let est' = add_est est.(v) (pg_get_priority game v) in
    subtraction d (est', est.(u))

(* [pot_plus updg est u v pr] = [addition d (updg, improv_pot game d (u, v) est)]
   where [pr] is the priority of [v]; one array instead of three *)
let pot_plus updg est u v pr =
	match est.(v), est.(u) with
		PosInfty, PosInfty -> (match updg with PosInfty -> PosInfty | Escape g -> Escape (Array.copy g))
	|	PosInfty, _ -> PosInfty
	|	_, PosInfty -> failwith "neg infty"
	|	Escape a, Escape b -> (
			match updg with
				PosInfty -> PosInfty
			|	Escape g ->
					let r = Array.init (Array.length g) (fun i -> g.(i) + a.(i) - b.(i)) in
					if pr > 0 then r.(pr - 1) <- r.(pr - 1) + 1;
					Escape r
		)

(* binary min-heap of (estimation, node), ordered by estimation, then node *)
module EstHeap = struct
	type t = { mutable data: (estentry * int) array; mutable size: int }
	let create () = { data = [||]; size = 0 }
	let less (e1, i1) (e2, i2) =
		let c = compare e1 e2 in
		c < 0 || (c = 0 && i1 < i2)
	let push h x =
		if h.size = Array.length h.data then (
			let d = Array.make (max 16 (2 * h.size)) x in
			Array.blit h.data 0 d 0 h.size;
			h.data <- d
		);
		let a = h.data in
		let i = ref h.size in
		h.size <- h.size + 1;
		while !i > 0 && less x a.((!i - 1) / 2) do
			a.(!i) <- a.((!i - 1) / 2);
			i := (!i - 1) / 2
		done;
		a.(!i) <- x
	let pop_min h =
		if h.size = 0 then None
		else (
			let a = h.data in
			let top = a.(0) in
			h.size <- h.size - 1;
			let x = a.(h.size) in
			let n = h.size in
			let i = ref 0 in
			let continue = ref true in
			while !continue do
				let l = 2 * !i + 1 in
				if l >= n then continue := false
				else (
					let c = if l + 1 < n && less a.(l + 1) a.(l) then l + 1 else l in
					if less a.(c) x then (a.(!i) <- a.(c); i := c)
					else continue := false
				)
			done;
			if n > 0 then a.(!i) <- x;
			Some top
		)
end

let minop ests = if Array.length ests = 0 then PosInfty else array_max ests (fun x y -> compare x y > 0);;

let maxop ests = array_max ests (fun x y -> compare x y < 0);;

let format_estimation arr =
	let s = ref "" in
	for i = 0 to Array.length arr - 1 do
		s := !s ^ string_of_int i ^ " : " ^ (format_estentry arr.(i)) ^ "\n"
	done;
	!s;;

let basic_update_step arena d estimation =
    msg_tagged 3 (fun _ -> "\nEstimation:\n" ^ format_estimation estimation ^ "\n");
    msg_tagged 3 (fun _ -> "Arena:\n" ^ game_to_string arena ^ "\n");
	let n = pg_size arena in
	let upd = Array.make n PosInfty in
	(* 0 = not evaluated, 1 = evaluated, 2 = all_eval, 3 = red_one0_eval *)
	let eval_state = Array.make n 0 in
	let todo = ref n in
	let red_all_evaluated = ref [] in
	let red_one0_evaluated = ref [] in
	let green_all_evaluated = ref [] in
	(* pending.(j) = number of successors of j that are not evaluated yet *)
	let pending = Array.init n (fun j -> pg_succ_count arena j) in
	(* Rule 4: best.(r) is the minimum, over the evaluated successors g of the
	   red node r, of upd(g) plus the improvement potential of (r, g). The heap
	   holds the finite values; entries of nodes that have left state 0 or have
	   a smaller value now are skipped. Red nodes without such a value are taken
	   in increasing order via inf_next. As before, Rule 4 picks a node with the
	   least value and, among those, the least index. *)
	let best = Array.make n PosInfty in
	let heap = EstHeap.create () in
	let inf_next = ref 0 in
	let is_red_rest r = pg_get_owner arena r = plr_Odd && pg_succ_count arena r > 0 in
	let pot_from r g = pot_plus upd.(g) estimation r g (pg_get_priority arena g) in

	let dequeue l =
		let h = List.hd !l in
		l := List.tl !l;
		h
	in

        pg_iterate (fun i -> fun (_,pl,delta,_,_) -> if ns_size delta = 0 then (
						       if pl = plr_Even
						       then green_all_evaluated := i::!green_all_evaluated
						       else red_all_evaluated := i::!red_all_evaluated;
						       eval_state.(i) <- 2
						     )) arena;

	let update_todo i =
		eval_state.(i) <- 1;
		decr todo;
		pg_iter_pred (fun j ->
			   pending.(j) <- pending.(j) - 1;
			   let pl = pg_get_owner arena j in
			   let delta = pg_get_successors arena j in
			   if (eval_state.(j) = 0) || (eval_state.(j) = 3) then (
			     if pending.(j) = 0 then (
                	       if pl = plr_Even
			       then green_all_evaluated := j::!green_all_evaluated
			       else red_all_evaluated := j::!red_all_evaluated;
			       eval_state.(j) <- 2;
			     )
			     else if (pl = plr_Odd) then (
                	       if (ns_exists (fun k -> (eval_state.(k) = 1) && (is_zero upd.(k)) && (is_zero (improv_pot arena d (j, k) estimation))) delta)
                	       then (
                		 red_one0_evaluated := j::!red_one0_evaluated;
                		 eval_state.(j) <- 3;
                	       )
			     )
			   )
			  ) arena i
	in

	(* after upd.(g) is set: offer the new value to the red predecessors *)
	let relax g =
		if not (is_infty upd.(g)) then
			pg_iter_pred (fun r ->
				if eval_state.(r) = 0 && pg_get_owner arena r = plr_Odd then (
					let c = pot_from r g in
					if compare c best.(r) < 0 then (
						best.(r) <- c;
						EstHeap.push heap (c, r)
					)
				)
			) arena g
	in

	while !todo > 0 do
		if not (!red_all_evaluated = []) then (
			let r = dequeue red_all_evaluated in
			if eval_state.(r) = 2 then (
				msg_tagged 3 (fun _ -> "Rule 1 is applied to " ^ string_of_int r ^ " : ");
                update_todo r;
                let delta = Array.of_list (ns_nodes (pg_get_successors arena r)) in
                upd.(r) <- minop (Array.map (fun g -> pot_from r g) delta);
                relax r;
                msg_plain 3 (fun _ -> format_estentry upd.(r) ^ "\n");
            )
		)
		else if not (!red_one0_evaluated = []) then (
			let r = dequeue red_one0_evaluated in
			if eval_state.(r) = 3 then (
				msg_tagged 3 (fun _ -> "Rule 2 is applied to " ^ string_of_int r ^ " : ");
                update_todo r;
                upd.(r) <- Escape (Array.make d 0);
                relax r;
                msg_plain 3 (fun _ -> format_estentry upd.(r) ^ "\n");
            )
		)
		else if not (!green_all_evaluated = []) then (
			let r = dequeue green_all_evaluated in
			if eval_state.(r) = 2 then (
				msg_tagged 3 (fun _ -> "Rule 3 is applied to " ^ string_of_int r ^ " : ");
                update_todo r;
                let delta =  Array.of_list (ns_nodes (pg_get_successors arena r)) in
                if Array.length delta = 0
                then upd.(r) <- Escape (Array.make d 0)
                else upd.(r) <- maxop (Array.map (fun g -> pot_from r g) delta);
                relax r;
                msg_plain 3 (fun _ -> format_estentry upd.(r) ^ "\n");
            )
		)
		else (
			let rec pop () =
				match EstHeap.pop_min heap with
					Some (e, r) -> if eval_state.(r) = 0 && compare e best.(r) = 0 then Some (r, e) else pop ()
				|	None -> None
			in
			let (i, est) =
				match pop () with
					Some x -> x
				|	None ->
						while !inf_next < n && not (eval_state.(!inf_next) = 0 && is_red_rest !inf_next) do incr inf_next done;
						if !inf_next >= n then failwith "optstratimprov: no rule applicable";
						(!inf_next, PosInfty)
			in
			msg_tagged 3 (fun _ -> "Rule 4 is applied to " ^ string_of_int i ^ " : ");
			update_todo i;
			upd.(i) <- est;
			relax i;
			msg_plain 3 (fun _ -> format_estentry upd.(i) ^ "\n");
		)
 	done;

 	Array.mapi (fun i x -> addition d (x, upd.(i))) estimation;;



let update_strategy0 arena est_after strat =
	Array.iteri (fun i est ->
		     let pl = pg_get_owner arena i in
		     let delta =  Array.of_list (ns_nodes (pg_get_successors arena i)) in
		     if (pl = plr_Even) && (strat.(i) = -1) && (is_infty est)
		     then strat.(i) <- array_max delta (fun x y -> compare est_after.(x) est_after.(y) < 0)
		    ) est_after;;
  

let get_intermediate_strategy0 arena est_after strat' =
	let strat = Array.copy strat' in
	Array.iteri (fun i est ->
		let delta =  Array.of_list (ns_nodes (pg_get_successors arena i)) in
		if (pg_get_owner arena i = plr_Even) && (strat.(i) = -1) && (Array.length delta > 0)
		then strat.(i) <- array_max delta (fun x y -> compare (add_est est_after.(x) (pg_get_priority arena x))
		                                                      (add_est est_after.(y) (pg_get_priority arena y)) < 0)
	) est_after;
	strat


let solve_scc game' =
	let game = alternating_transformation game' false in

	let n = pg_size game in
	msg_tagged 3 (fun _ -> "Entering SCC of size " ^ string_of_int n ^ "\n");
	let d = pg_max_prio game in
	let est = ref (initial_estimation game d) in
	let eq = ref false in
	let strat = Array.make n (-1) in
	let arena = ref (pg_create 0) in
	let counter = ref 0 in
	while not (!eq) do
        incr counter;
        msg_tagged 2 (fun _ -> "Iteration: " ^ string_of_int !counter ^ "\r");
		arena := improvement_arena game !est;
		let est' = basic_update_step !arena d !est in
		update_strategy0 !arena est' strat;
        msg_tagged 3 (fun _ -> "\nIntermediate strategy: " ^ format_strategy (get_intermediate_strategy0 !arena est' strat) ^ "\n");
		eq := ArrayUtils.forall est' (fun i entry -> compare (!est).(i) entry = 0);
		est := est';
	done;
	if !verbosity = 2 then msg_plain 2 (fun _ -> "\n");
	let sol = sol_init game (fun i -> if is_infty (!est).(i) then plr_Even else plr_Odd) in

	let strat' = counter_strategy (zero_arena !arena !est) !est in
	merge_strategies_inplace strat strat';

	alternating_revertive_restriction game' game sol strat;;


let solve game = universal_solve (universal_solve_init_options_verbose !universal_solve_global_options) solve_scc game;;

let register _ =
    Solverregistry.register_solver solve "optstratimprov" "os" "use the optimal strategy impr. algorithm due to Schewe";;
