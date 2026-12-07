open Paritygame;;
open Bytes;;
  
(* Nodes are collected first and the game is built in bulk with pg_init, so
   that all successor and predecessor sets become sorted arrays. *)
let parse_init_parity_game in_channel =
	let nodes = ref [] in
	let max_node = ref (-1) in
	let init_value = ref 0 in
	let add v pr pl succs desc =
		nodes := (v, pr, pl, succs, desc) :: !nodes;
		max_node := max !max_node v
	in
	Tcsgameparser.parse_parity_game (fun n -> max_node := max !max_node (n - 1))
		(fun i -> init_value := i) add (fun _ -> ()) in_channel;
	let n = !max_node + 1 in
	let tab = Array.make n None in
	List.iter (fun ((v, _, _, _, _) as x) -> tab.(v) <- Some x) !nodes;
	nodes := [];
	let game = pg_init n (fun v ->
		match tab.(v) with
		  None -> (-1, plr_undef, [], None)
		| Some (_, pr, pl, succs, desc) ->
			(pr, (if pl = 0 then plr_Even else plr_Odd), succs, (if desc = "" then None else Some desc))
	) in
	(!init_value, game)

let parse_parity_game in_channel = snd (parse_init_parity_game in_channel)
     
let parse_solution in_channel =
	let (sol, str) = Tcsgameparser.parse_explicit_parity_solution in_channel in
	(Array.map (fun pl -> if pl = 0 then plr_Even else plr_Odd) sol, str)
