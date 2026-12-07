(* A copy of Tcsgraph.DynamicGraph from tcs-lib with the same interface, so
   that code doing "open Tcsgraph;; open Pgdyngraph;;" keeps working
   unchanged. The node map and the edge sets are ordered by integer
   comparison instead of polymorphic compare, which dominated the running
   time of policy iteration. *)

open Tcsset

let int_compare (a : int) b = Int.compare a b

module DynamicGraph = struct

    type 'a dynamic_graph = ((int TreeSet.t) array) ref *
                             ((int, ('a * (int TreeSet.t) * (int TreeSet.t))) TreeMap.t) ref *
                             int ref

    type comparison_func = int -> int -> int

    let make _ =
        (ref [||], ref (TreeMap.empty int_compare), ref 0)

    let add_cmp cmp (cmps, data, _) =
    	let s = TreeMap.fold (fun v _ -> TreeSet.add v) !data (TreeSet.empty cmp) in
        cmps := Array.append !cmps [|s|];
        Array.length !cmps - 1

    let copy_graph (cmps, data, number) =
        (ref (Array.copy !cmps), ref (TreeMap.fold TreeMap.add !data (TreeMap.empty int_compare)), ref !number)

    let head_copy (cmps, _, _) =
		let copy = make () in
    	Array.iter (fun s -> let _ = add_cmp (TreeSet.get_compare s) copy in ()) !cmps;
    	copy

    let size (_, _, number) =
        !number

    let has_node i (_, data, _) =
        TreeMap.mem i !data

    let has_edge i j (_, data, _) =
    	try
    		let (_, _, fwd) = TreeMap.find i !data in
    		TreeSet.mem j fwd
    	with Not_found ->
    		false

    let get_node_data v (_, data, _) =
    	let (d, _, _) = TreeMap.find v !data in d

    let set_node_data v d (_, data, _) =
    	let (_, bwd, fwd) = TreeMap.find v !data in
    	data := TreeMap.add v (d, bwd, fwd) !data

    let get_node_pred v (_, data, _) =
    	let (_, p, _) = TreeMap.find v !data in p

    let get_node_succ v (_, data, _) =
    	let (_, _, s) = TreeMap.find v !data in s

    let add_node v d (cmps, data, number) =
    	if not (has_node v (cmps, data, number)) then (
    		incr number;
    		data := TreeMap.add v (d, TreeSet.empty int_compare, TreeSet.empty int_compare) !data;
    		for i = 0 to Array.length !cmps - 1 do
    			(!cmps).(i) <- TreeSet.add v (!cmps).(i)
    		done
    	)

    let del_node v (cmps, data, number) =
    	if has_node v (cmps, data, number) then (
    		decr number;
    		let (_, _, vfwd) = TreeMap.find v !data in
    		TreeSet.iter (fun w ->
    			let (d, wbwd, wfwd) = TreeMap.find w !data in
		    	data := TreeMap.add w (d, TreeSet.remove v wbwd, wfwd) !data;
    		) vfwd;
    		let (_, vbwd, _) = TreeMap.find v !data in
    		TreeSet.iter (fun w ->
    			let (d, wbwd, wfwd) = TreeMap.find w !data in
		    	data := TreeMap.add w (d, wbwd, TreeSet.remove v wfwd) !data;
    		) vbwd;
    		data := TreeMap.remove v !data;
    		for i = 0 to Array.length !cmps - 1 do
    			(!cmps).(i) <- TreeSet.remove v (!cmps).(i)
    		done
    	)

    let add_edge v w (cmps, data, number) =
    	let (vdat, vbwd, vfwd) = TreeMap.find v !data in
    	data := TreeMap.add v (vdat, vbwd, TreeSet.add w vfwd) !data;
    	let (wdat, wbwd, wfwd) = TreeMap.find w !data in
    	data := TreeMap.add w (wdat, TreeSet.add v wbwd, wfwd) !data

    let del_edge v w (cmps, data, number) =
		if (has_node v (cmps, data, number)) && (has_node w (cmps, data, number)) then (
    		let (vdat, vbwd, vfwd) = TreeMap.find v !data in
    		data := TreeMap.add v (vdat, vbwd, TreeSet.remove w vfwd) !data;
    		let (wdat, wbwd, wfwd) = TreeMap.find w !data in
    		data := TreeMap.add w (wdat, TreeSet.remove v wbwd, wfwd) !data
    	)

    let iter f (_, data, _) =
    	TreeMap.iter f !data

    let iter_by f i (cmps, _, _) =
    	TreeSet.iter f (!cmps).(i)

    let sub_graph_by_edge_pred pred (cmps, data, number) =
    	let (cmps', data', number') = head_copy (cmps, data, number) in
    	TreeMap.iter (fun v (dat, _, fwd) ->
    		TreeSet.iter (fun w ->
    			if pred v w then (
    				add_node v dat (cmps', data', number');
    				add_node w (get_node_data w (cmps, data, number)) (cmps', data', number');
    				add_edge v w (cmps', data', number')
    			)
    		) fwd
    	) !data;
    	(cmps', data', number')

	let sub_graph_by_node_closure v next (cmps, data, number) =
		let (cmps', data', number') = head_copy (cmps, data, number) in
		let rec helper w =
			if not (has_node w (cmps', data', number')) then (
				add_node w (get_node_data w (cmps, data, number)) (cmps', data', number');
				next w helper
			)
		in
			helper v;
			iter (fun w _ ->
				let fwd = get_node_succ w (cmps, data, number) in
				TreeSet.iter (fun u ->
					if has_node u (cmps', data', number')
					then add_edge w u (cmps', data', number')
				) fwd
			) (cmps', data', number');
			(cmps', data', number')

	let depth_find v filt succ gr =
		let cache = ref (TreeSet.empty int_compare) in
		let rec process u =
			if TreeSet.mem u !cache then false else (
				cache := TreeSet.add u !cache;
				TreeSet.fold (fun w r -> r || (filt w && (succ w || process w))) (get_node_succ u gr) false
			)
		in
			process v
end

(* A fresh "seen before?" function on nodes for the ...2 variants of
   Tcsgraph.GraphUtils (whose default uses polymorphic compare): returns false
   the first time it sees a node and true afterwards. *)
module IntTbl = Hashtbl.Make (struct type t = int let equal (a : int) b = a = b let hash (x : int) = x land max_int end)

let node_occurrence () =
  let seen = IntTbl.create 64 in
  fun (x : int) -> if IntTbl.mem seen x then true else (IntTbl.replace seen x (); false)
