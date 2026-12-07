open Basics;;
open Tcsbasedata;;
open Tcsarray;;
open Tcsset;;
open Tcslist;;
open Tcsgraph;;
open Pgdyngraph;;
(* open Pgprofiling;; *)

(**************************************************************
 * nodes in a parity game                                     *
 **************************************************************)		    

type node = int

let nd_undef = -1
let nd_make v = v
let nd_reveal v = v		  

let nd_show = string_of_int
		
(**************************************************************
 * access functions for nodes in set-like data structures for *
 * successors and predecessors in a game                      *
 *                                                            *
 * here: sorted lists                                         *
 **************************************************************)


let ns_nodeCompare (a : int) (b : int) = compare a b

(* A node set is either a sorted, duplicate-free int array or an AVL tree.
   Both are persistent: arrays are never modified after construction.
   Successor and predecessor sets of games that are built in bulk are arrays,
   so iterating over them is a plain loop and pg_get_successors does not
   allocate. Sets that grow element by element switch to a tree once they
   are larger than [ns_small], so ns_add stays O(log n). *)
type nodeset =
  | NsArr of node array
  | NsTree of node TreeSet.t

let ns_small = 16

let ns_tree_empty = TreeSet.empty ns_nodeCompare

let ns_to_tree = function
  | NsTree t -> t
  | NsArr a -> Array.fold_left (fun t v -> TreeSet.add v t) ns_tree_empty a

let ns_to_array = function
  | NsArr a -> a
  | NsTree t ->
    let a = Array.make (TreeSet.cardinal t) 0 in
    let i = ref 0 in
    TreeSet.iter (fun v -> a.(!i) <- v; incr i) t;
    a

(* index of v in the sorted array a, or -1 *)
let ns_bsearch (a : node array) (v : node) =
  let lo = ref 0 and hi = ref (Array.length a - 1) and r = ref (-1) in
  while !r < 0 && !lo <= !hi do
    let m = (!lo + !hi) lsr 1 in
    let x = a.(m) in
    if x = v then r := m else if x < v then lo := m + 1 else hi := m - 1
  done;
  !r

let ns_of_sorted_array a = NsArr a

let ns_isEmpty = function NsArr a -> Array.length a = 0 | NsTree t -> TreeSet.is_empty t
let ns_empty = NsArr [||]
let ns_elem v = function NsArr a -> ns_bsearch a v >= 0 | NsTree t -> TreeSet.mem v t
let ns_fold f acc = function
  | NsArr a -> Array.fold_left f acc a
  | NsTree t -> TreeSet.fold (fun x y -> f y x) t acc
let ns_iter f = function NsArr a -> Array.iter f a | NsTree t -> TreeSet.iter f t
let ns_size = function NsArr a -> Array.length a | NsTree t -> TreeSet.cardinal t
let ns_exists f = function NsArr a -> Array.exists f a | NsTree t -> TreeSet.exists f t
let ns_forall f = function NsArr a -> Array.for_all f a | NsTree t -> TreeSet.for_all f t
let ns_first = function
  | NsArr a -> if Array.length a = 0 then raise Not_found else a.(0)
  | NsTree t -> TreeSet.min_elt t
let ns_last = function
  | NsArr a -> let n = Array.length a in if n = 0 then raise Not_found else a.(n - 1)
  | NsTree t -> TreeSet.max_elt t
let ns_nodes = function NsArr a -> Array.to_list a | NsTree t -> TreeSet.elements t

let ns_compare a b =
  match (a, b) with
  | (NsTree s, NsTree t) -> TreeSet.compare s t
  | _ -> compare (ns_to_array a) (ns_to_array b)

let ns_filter f = function
  | NsArr a -> NsArr (Array.of_list (List.filter f (Array.to_list a)))
  | NsTree t -> NsTree (TreeSet.filter f t)

let ns_map f ns = NsTree (ns_fold (fun t v -> TreeSet.add (f v) t) ns_tree_empty ns)

let ns_add v = function
  | NsArr a as ns ->
    let n = Array.length a in
    if ns_bsearch a v >= 0 then ns
    else if n >= ns_small then NsTree (TreeSet.add v (ns_to_tree ns))
    else begin
      let b = Array.make (n + 1) v in
      let j = ref 0 in
      while !j < n && a.(!j) < v do b.(!j) <- a.(!j); incr j done;
      Array.blit a !j b (!j + 1) (n - !j);
      NsArr b
    end
  | NsTree t -> NsTree (TreeSet.add v t)

let ns_del v = function
  | NsArr a as ns ->
    let i = ns_bsearch a v in
    if i < 0 then ns
    else begin
      let n = Array.length a in
      let b = Array.make (n - 1) 0 in
      Array.blit a 0 b 0 i;
      Array.blit a (i + 1) b i (n - 1 - i);
      NsArr b
    end
  | NsTree t -> NsTree (TreeSet.remove v t)

let ns_union a b =
  match (a, b) with
  | (NsArr x, NsArr y) ->
    let nx = Array.length x and ny = Array.length y in
    let r = Array.make (nx + ny) 0 in
    let i = ref 0 and j = ref 0 and k = ref 0 in
    while !i < nx || !j < ny do
      let v =
        if !j >= ny || (!i < nx && x.(!i) < y.(!j)) then (let v = x.(!i) in incr i; v)
        else if !i >= nx || y.(!j) < x.(!i) then (let v = y.(!j) in incr j; v)
        else (let v = x.(!i) in incr i; incr j; v) in
      r.(!k) <- v; incr k
    done;
    NsArr (Array.sub r 0 !k)
  | _ -> NsTree (TreeSet.union (ns_to_tree a) (ns_to_tree b))

let ns_make l = NsArr (Array.of_list (List.sort_uniq ns_nodeCompare l))

(* turn a tree into an array; used when a game has been built edge by edge *)
let ns_pack ns = match ns with NsArr _ -> ns | NsTree _ -> NsArr (ns_to_array ns)





(*
let ns_nodeCompare = compare

type nodeset = node list
   
let ns_compare = ListUtils.compare_lists ns_nodeCompare

let ns_isEmpty ws = ws = []
let ns_empty = []
let ns_elem = List.mem
let ns_fold = List.fold_left
let ns_iter = List.iter
let ns_filter = List.filter
let ns_map f = ns_fold (fun ns v -> let u = f v in if not (ns_elem u ns) then u::ns else ns) [] 
let ns_size = List.length
let ns_exists = List.exists
let ns_forall = List.for_all
let ns_first = List.hd
let rec ns_last = function []    -> failwith "Paritygame.ns_last: cannot extract node from empty node set"
                        | [u]   -> u
                        | _::us -> ns_last us

let ns_add v vs =
  let rec add = function []    -> [v]
                      | w::ws -> (match ns_nodeCompare v w with
                                    -1 -> v::w::ws
                                  | 0  -> w::ws
                                  | 1  -> w::(add ws)
                                  | _  -> failwith "Paritygame.ns_add: unexpected return value of function `compare´")
  in
  add vs

let ns_del v vs =
  let rec del = function []    -> []
                      | w::ws -> (match ns_nodeCompare v w with
                                    -1 -> w::ws
                                  | 0  -> ws
                                  | 1  -> w::(del ws)
                                  | _  -> failwith "Paritygame.ns_del: unexpected return value of function `compare´")
  in
  del vs

let ns_make = List.sort compare
let ns_nodes ws = ws

let ns_union a b = TreeSet.elements (TreeSet.union (TreeSet.of_list_def a) (TreeSet.of_list_def b))

*)


exception Ns_found of node

let ns_find f ns =
  try ns_iter (fun v -> if f v then raise (Ns_found v)) ns; raise Not_found
  with Ns_found v -> v

let ns_some = ns_first

let ns_random ws =
  let i = ref (Random.int (ns_size ws)) in
  ns_find (fun _ -> decr i; !i = -1) ws

let ns_max ns lessf = ns_fold (fun v -> fun w -> if lessf v w then w else v) (ns_some ns) ns



(**************************************************************
 * players                                                    *
 **************************************************************)

type player = int

let plr_Even = 0
let plr_Odd = 1
let plr_Zero = plr_Even
let plr_One = plr_Odd
let plr_undef = -1

let plr_random _ = Random.int 2
			      
let plr_opponent pl = 1 - pl
let plr_benefits pr = pr mod 2
			       
let plr_show = string_of_int

let plr_iterate f =
  f plr_Even; f plr_Odd
		
(**************************************************************
 * priorities                                                 *
 **************************************************************)

type priority = int

let prio_good_for_player pr pl = if pl = plr_Even then pr mod 2 = 0 else pr mod 2 = 1

let odd pr = pr mod 2 = 1 
let even pr = pr mod 2 = 0 
									   
(**************************************************************
 * Parity Game Definitions                                    *
 **************************************************************)

(* One array per attribute. prio.(v) < 0 marks an undefined node.
   succ/pred hold persistent node sets (see nodeset above); games built in
   bulk have sorted arrays there. *)
type paritygame = {
  prio  : priority array;
  owner : player array;
  succ  : nodeset array;
  pred  : nodeset array;
  desc  : string option array;
}
		    
type solution = player array
type strategy = node array

type global_solver = (paritygame -> solution * strategy)

(**************************************************************
 * Access Functions                                           *
 *                                                            *
 * these depend on the type paritygame                        *
 * independent functions should be listed below               *
 **************************************************************)

let pg_create n = {
  prio = Array.make n (-1);
  owner = Array.make n (-1);
  succ = Array.make n ns_empty;
  pred = Array.make n ns_empty;
  desc = Array.make n None;
}

let pg_size game = Array.length game.prio

let pg_isDefined game v = game.prio.(v) >= 0
  
let pg_get_node pg i = (pg.prio.(i), pg.owner.(i), pg.succ.(i), pg.pred.(i), pg.desc.(i))
let pg_set_node' pg i (pr, pl, succs, preds, desc) =
  pg.prio.(i) <- pr; pg.owner.(i) <- pl; pg.succ.(i) <- succs; pg.pred.(i) <- preds; pg.desc.(i) <- desc

let pg_sort cmp game =
  let a = Array.init (pg_size game) (pg_get_node game) in
  Array.sort cmp a;
  Array.iteri (pg_set_node' game) a

let pg_iterate f game =
  for i=0 to (pg_size game) - 1 do
    if pg_isDefined game i then f i (pg_get_node game i)
  done
    
let pg_map f game =
  let game' = pg_create (pg_size game) in
  for i = 0 to pg_size game - 1 do pg_set_node' game' i (f i (pg_get_node game i)) done;
  game'

let pg_map2 f game = Array.init (pg_size game) (fun i -> f i (pg_get_node game i))

let pg_edge_iterate f pg =
  for v = 0 to pg_size pg - 1 do
    if pg_isDefined pg v then ns_iter (fun w -> f v w) pg.succ.(v)
  done
		       
let pg_find_desc pg desc = ArrayUtils.find (fun desc' -> desc = desc') pg.desc

let pg_add_edge gm v u =
  gm.succ.(v) <- ns_add u gm.succ.(v);
  gm.pred.(u) <- ns_add v gm.pred.(u)
	      	    
let pg_del_edge gm v u =
  gm.succ.(v) <- ns_del u gm.succ.(v);
  gm.pred.(u) <- ns_del v gm.pred.(u)



(**********************************************************
 * access functions for parity games                      *
 **********************************************************)

(* for internal use only! *)
let pg_set_node pg i pr pl succs preds desc = pg_set_node' pg i (pr, pl, succs, preds, desc);;

let pg_get_priority pg i = pg.prio.(i)
let pg_set_priority pg i pr = pg.prio.(i) <- pr
let pg_get_owner pg i = pg.owner.(i)
let pg_set_owner pg i pl = pg.owner.(i) <- pl
let pg_get_desc pg i = pg.desc.(i)
let pg_set_desc pg i desc = pg.desc.(i) <- desc

let pg_get_desc' pg i = match pg_get_desc pg i with None -> "" | Some s -> s

let pg_set_desc' pg i desc = pg_set_desc pg i (if desc = "" then None else Some desc)

let pg_get_successors pg i = pg.succ.(i)
let pg_get_predecessors pg i = pg.pred.(i)

(* allocation-free adjacency access *)
let pg_succ_count pg v = ns_size pg.succ.(v)
let pg_pred_count pg v = ns_size pg.pred.(v)
let pg_iter_succ f pg v = ns_iter f pg.succ.(v)
let pg_iter_pred f pg v = ns_iter f pg.pred.(v)
let pg_fold_succ f acc pg v = ns_fold f acc pg.succ.(v)
let pg_fold_pred f acc pg v = ns_fold f acc pg.pred.(v)
let pg_exists_succ f pg v = ns_exists f pg.succ.(v)
let pg_forall_succ f pg v = ns_forall f pg.succ.(v)
let pg_has_edge pg v w = ns_elem w pg.succ.(v)

(* convert all adjacency sets to sorted arrays, e.g. after building a game
   edge by edge *)
let pg_pack pg =
  for v = 0 to pg_size pg - 1 do
    pg.succ.(v) <- ns_pack pg.succ.(v);
    pg.pred.(v) <- ns_pack pg.pred.(v)
  done


let pg_node_count game =
	let count = ref 0 in
	let n = pg_size game in
	for i = 0 to n - 1 do
		if pg_isDefined game i then incr count
	done;
	!count;;

let pg_edge_count game =
	let count = ref 0 in
	let n = pg_size game in
	for i = 0 to n - 1 do
		if pg_isDefined game i then count := !count + (ns_size (pg_get_successors game i))
	done;
	!count;;

(* node sets are persistent, so copying the arrays is a deep copy *)
let pg_copy pg =
  let n = pg_size pg in
  let pg' = pg_create n in
  for i = 0 to n - 1 do
    if pg_isDefined pg i then pg_set_node' pg' i (pg_get_node pg i)
  done;
  pg'

(* bulk construction: successor lists are sorted once, predecessor arrays
   are filled in a second pass, all adjacency sets end up as arrays *)
let pg_init n f =
  let game = pg_create n in
  let succs = Array.make n [||] in
  let indeg = Array.make n 0 in
  for i=0 to n-1 do
    let (pr,pl,ws,name) = f i in
    game.prio.(i) <- pr;
    game.owner.(i) <- pl;
    game.desc.(i) <- name;
    let a = Array.of_list (List.sort_uniq ns_nodeCompare ws) in
    succs.(i) <- a;
    Array.iter (fun w -> indeg.(w) <- indeg.(w) + 1) a
  done;
  let preds = Array.map (fun d -> Array.make d 0) indeg in
  let fill = Array.make n 0 in
  for i = 0 to n-1 do
    game.succ.(i) <- NsArr succs.(i);
    Array.iter (fun w -> preds.(w).(fill.(w)) <- i; fill.(w) <- fill.(w) + 1) succs.(i)
  done;
  for i = 0 to n-1 do game.pred.(i) <- NsArr preds.(i) done;
  game;;

  
let pg_remove_nodes game nodes =
  ns_iter (fun v -> let succs = pg_get_successors game v in
		      ns_iter (fun u -> pg_del_edge game v u) succs;
		      let preds = pg_get_predecessors game v in
		      ns_iter (fun u -> pg_del_edge game u v) preds;
		      pg_set_priority game v (-1);
		      pg_set_owner game v (-1);
		      pg_set_desc game v None
	    ) nodes

let pg_remove_edges game edges =
    List.iter (fun (v, w) -> pg_del_edge game v w) edges;;

  

 
(* A FIFO queue of nodes in which each node occurs at most once; the same
   interface as Tcsqueue.SingleOccQueue, with membership in a byte array
   instead of a polymorphic tree set *)
module NodeQueue = struct
  type t = { q : node Queue.t; mutable mem : Bytes.t }
  let create () = { q = Queue.create (); mem = Bytes.make 64 '\000' }
  let is_empty nq = Queue.is_empty nq.q
  let take nq =
    let i = Queue.take nq.q in
    Bytes.unsafe_set nq.mem i '\000';
    i
  let add i nq =
    let len = Bytes.length nq.mem in
    if i >= len then begin
      let m = Bytes.make (max (i + 1) (2 * len)) '\000' in
      Bytes.blit nq.mem 0 m 0 len;
      nq.mem <- m
    end;
    if Bytes.unsafe_get nq.mem i = '\000' then begin
      Bytes.unsafe_set nq.mem i '\001';
      Queue.add i nq.q
    end
end

(**************************************************************
 * Solutions                                                  *
 **************************************************************)

let sol_create game = Array.make (pg_size game) plr_undef
let sol_make n = Array.make n plr_undef
let sol_init game f = Array.init (pg_size game) f			    

let sol_number_solved sol =
  Array.fold_left (fun c e -> if e = plr_undef then c else c + 1) 0 sol

let sol_get sol v = sol.(v) 
let sol_set sol v pl = sol.(v) <- pl
let sol_iter = Array.iteri  

(***************************************************************
 * Strategies                                                  *
 ***************************************************************)
							   
let str_create game = Array.make (pg_size game) nd_undef
let str_make n = Array.make n nd_undef 
let str_init game f = Array.init (pg_size game) f 

let str_get str v = str.(v)
let str_set str v u = str.(v) <- u 
let str_iter = Array.iteri 





(**************************************************************
 * Formatting Functions                                       *
 **************************************************************)

let game_to_string game =
	let n = pg_size game in
	let b = Buffer.create (16 * n + 16) in
	Buffer.add_string b ("parity " ^ string_of_int (n-1) ^ ";\n");
	for i = 0 to n-1 do
	  let (pr, pl, succs, _ , desc) = pg_get_node game i in
	  if pr >= 0 && pl >= 0 && pl <= 1 then
	    begin
	      Buffer.add_string b (string_of_int i ^ " " ^ string_of_int pr ^ " " ^ string_of_int pl ^ " ");
	      Buffer.add_string b (String.concat "," (List.map string_of_int (ns_nodes succs)));
	      (match desc with
		 None   -> ()
	       | Some a -> if a <> "" then Buffer.add_string b (" \"" ^ a ^ "\""));
	      Buffer.add_string b ";\n"
	    end
	done;
	Buffer.contents b;;

let output_int c_out i = output_string c_out (string_of_int i);;
let output_newline c_out = output_char c_out '\n';;
let output_game c_out game =
	let n = pg_size game in
	output_string c_out ("parity " ^ string_of_int (n-1) ^ ";\n");
	for i = 0 to n - 1 do
	  let (pr, pl, succs, _, desc) = pg_get_node game i in
	  if pr >= 0 && pl >= 0 && pl <= 1 then (
            output_int c_out i;
            output_char c_out ' ';
            output_int c_out pr;
            output_char c_out ' ';
            output_int c_out pl;
            output_char c_out ' ';
            output_string c_out (String.concat "," (List.map string_of_int (ns_nodes succs)));
            (
             match desc with
               None -> () (* print_string (" \"" ^ string_of_int i ^ "\"") *)
             | Some s -> if s <> "" then output_string c_out (" \"" ^ s ^ "\"")
            );
            output_char c_out ';';
            output_newline c_out
           )
        done;
        flush c_out;;
let print_game = output_game stdout;;

let print_solution_strategy_parsable sol strat =
	let n = Array.length sol in
	print_string ("paritysol " ^ string_of_int (n-1) ^ ";\n");
	for i = 0 to n - 1 do
		if sol.(i) >= 0 then (
            print_int i;
            print_char ' ';
            print_int sol.(i);
            if strat.(i) >= 0 then (
                print_char ' ';
                print_int strat.(i)
            );
            print_char ';';
            print_char '\n'
        )
    done;
	flush stdout;;
        
let to_dotty game solution strategy h =
  let encode i = "N" ^ (string_of_int i) in

  output_string h "digraph G {\n";

  for i = 0 to (pg_size game)-1 do
    let (p,pl,succs,_,ann) = pg_get_node game i in

    if p >= 0 && pl >= 0 && pl <= 1
    then (let name = encode i in
          let label = (match ann with None -> ""
                                    | Some s -> s ^ ": ") ^ string_of_int p
          in
          let shape = if pl=0 then "diamond" else "box" in
          let color = try
                        match solution.(i) with
                              0 -> "green"
                            | 1 -> "red"
			    | _ -> "black"
                      with _ -> "black"
          in
          output_string h (name ^ " [ shape=\"" ^ shape ^ "\", label=\"" ^ label ^ "\", color=\"" ^ color ^ "\" ];\n");

	  ns_iter (fun w -> let color2 = try
				             if pl = 1 - solution.(i) || w = strategy.(i) then color else "black"
				           with _ -> "black"
			      in
			      output_string h (name ^ " -> " ^ encode w ^ " [ color=\"" ^ color2 ^ "\" ];\n" )) succs
	 )
  done;
  output_string h "}\n";;


let to_dotty_file game solution strategy filename =
  let h = open_out filename in
  to_dotty game solution strategy h;
  close_out h;;

let format_strategy st =
  let show i = match i with -1 -> "_" | _ -> string_of_int i in
  "[" ^ String.concat "," (Array.to_list (Array.mapi (fun i -> fun w -> string_of_int i ^ "->" ^ show w) st)) ^ "]"

let format_solution sol =
  let show i = match i with -1 -> "_" | _ -> string_of_int i in
  "[" ^ String.concat "," (Array.to_list (Array.mapi (fun i -> fun w -> string_of_int i ^ ":" ^ show w) sol)) ^ "]"

let format_game gm =
  "[" ^
  String.concat ";"
                (List.filter (fun s -> s <> "")
                             (Array.to_list (pg_map2 (fun i -> fun (p,pl,ws,_,_) ->
                                              if p <> -1 then string_of_int i ^ ":" ^ string_of_int p ^ "," ^
                                                              string_of_int pl ^ ",{" ^
                                                              String.concat "," (List.map string_of_int (ns_nodes ws))
                                                              ^ "}"
                                                         else "") gm)))
  ^ "]"



(**************************************************************
 * Node Orderings                                             *
 **************************************************************)

(* type pg_ordering      = int * int * int * int array -> int * int * int * int array -> int *)
type pg_ordering      = node * priority * player * nodeset -> node * priority * player * nodeset -> int

let reward player prio =
	if (not (prio mod 2 = player)) && (prio >= 0) then -prio else prio;;

let ord_rew_for pl (_, pr, _, _) (_, pr', _, _) =
	if (pr != -1) && (pr' != -1)
	then compare (reward pl pr) (reward pl pr')
	else compare pr pr';;

let ord_prio (_, pr, _, _) (_, pr', _, _) = compare pr pr';;

let ord_total_by ordering (i, pri, pli, tri) (j, prj, plj, trj) =
	let o = ordering (i, pri, pli, tri) (j, prj, plj, trj) in
	if o = 0 then compare i j else o;;

let pg_max pg o =
	let m = ref 0 in
	let n = pg_size pg in
	let (prm,plm,succm,_,_) = pg_get_node pg !m in
	let vm = ref (!m,prm,plm,succm) in
	for i = 1 to n - 1 do
	  let (pri,pli,succi,_,_) = pg_get_node pg i in
	  let vi = (i,pri,pli,succi) in
	  if o !vm vi < 0
	  then (m := i; vm := vi)
	done;
	!m;;

let pg_min pg o = pg_max pg (fun x y -> - (o x y));;

let pg_max_prio_node pg = pg_max pg ord_prio;;

let pg_max_rew_node_for pg pl = pg_max pg (ord_rew_for pl);;

let pg_max_prio pg = pg_get_priority pg (pg_max_prio_node pg);;

let pg_min_prio pg = pg_get_priority pg (pg_min pg ord_prio);;

let pg_max_prio_for pg player =
	let pr = pg_get_priority pg (pg_max_rew_node_for pg player) in
	if pr mod 2 = player then pr else -1;;

let pg_get_index pg = pg_max_prio pg - pg_min_prio pg + 1;;

let pg_prio_nodes pg p =
  let l = ref [] in
  for i = (pg_size pg)-1 downto 0 do
    if pg_get_priority pg i = p then l := i :: !l
  done;
  ns_of_sorted_array (Array.of_list !l)

let pg_get_selected_priorities game pred =
  let prios = ref [] in
  for v = 0 to pg_size game - 1 do
    let pr = pg_get_priority game v in
    if pr >= 0 && pred pr then prios := pr :: !prios
  done;
  List.sort_uniq Int.compare !prios

let pg_get_priorities game = pg_get_selected_priorities game (fun _ -> true)

(**************************************************************
 * Node Collect Functions                                     *
 **************************************************************)

let collect_nodes game pred =
    let l = ref [] in
    for i = (pg_size game) - 1 downto 0 do
    	if pg_isDefined game i && (pred i (pg_get_node game i)) then l := i :: !l
    done;
    ns_of_sorted_array (Array.of_list !l);;

let collect_nodes_by_prio game pred =
	collect_nodes game (fun _ (pr, _, _, _, _) -> pred pr);;

let collect_nodes_by_owner game pred =
  let ltrue = ref [] in
  let lfalse = ref [] in
  for i = pg_size game - 1 downto 0 do
    if pg_isDefined game i then
      begin
	if pred (pg_get_owner game i) then
	  ltrue := i :: !ltrue
	else
	  lfalse := i :: !lfalse
      end
  done;
  (ns_of_sorted_array (Array.of_list !ltrue), ns_of_sorted_array (Array.of_list !lfalse))

let collect_max_prio_nodes game =
	let m = pg_max_prio game in
	collect_nodes_by_prio game (fun pr -> pr = m);;

let collect_max_parity_nodes game =
	let (p0, p1) = (pg_max_prio_for game 0, pg_max_prio_for game 1) in
    let p = if p0 < 0 then p1 else if p1 < 0 then p0
            else if p0 < p1 then p0 + 1 else p1 + 1 in
    collect_nodes_by_prio game (fun pr -> pr >= p);;



(**************************************************************
 * Sub Game Creation                                          *
 **************************************************************)

let subgame_by_node_filter (game: paritygame) pred =
    let n = pg_size game in
    let map_to_sub = Array.make n (-1) in
    let count = ref 0 in
    pg_iterate (fun i _ ->
        if pred i then (map_to_sub.(i) <- !count; incr count)
    ) game;
    let map_to_game = Array.make !count (-1) in
    Array.iteri (fun i j -> if j >= 0 then map_to_game.(j) <- i) map_to_sub;
    let sub = pg_init !count (fun i ->
        let j = map_to_game.(i) in
        let li = ref [] in
        ns_iter (fun k ->
            let k' = map_to_sub.(k) in
            if k' >= 0 then li := k' :: !li
        ) (pg_get_successors game j);
        (pg_get_priority game j,
         pg_get_owner game j,
         !li,
         pg_get_desc game j)
    ) in
    let to_sub i = let j = map_to_sub.(i) in if j < 0 then raise Not_found else j in
    let to_game i = if i < 0 || i >= !count then raise Not_found else map_to_game.(i) in
    (sub, to_sub, to_game);;


let subgame_by_edge_pred (game: paritygame) pred =
	let n = pg_size game in
	let g = pg_create n in
	for i = 0 to n - 1 do
		pg_set_priority g i (pg_get_priority game i);
		pg_set_owner g i (pg_get_owner game i);
		pg_set_desc g i (pg_get_desc game i);
		ns_iter (fun j ->
			if pred i j then pg_add_edge g i j
		) (pg_get_successors game i)
	done;
	g;;

let subgame_by_node_pred game pred =
	let n = pg_size game in
	let g = pg_create n in
	for i = 0 to n - 1 do
		if (pred i) then (
			pg_set_priority g i (pg_get_priority game i);
			pg_set_owner g i (pg_get_owner game i);
			pg_set_desc g i (pg_get_desc game i);
			ns_iter (fun j ->
				pg_add_edge g i j
			) (pg_get_successors game i)
		)
	done;
	g;;

let subgame_by_strat game strat = subgame_by_edge_pred game (fun x y -> strat.(x) < 0 || strat.(x) = y);;

let subgame_by_strat_pl game strat pl =
	subgame_by_edge_pred game (fun i j ->
		let pl' = pg_get_owner game i in
		pl != pl' || strat.(i) = j
	);;

let subgame_by_list game li =
    (* the nodes of [li] are renamed 0..k-1 in increasing order; [index] maps
       an old name to the new one or -1 (a Hashtbl for small subgames of large
       games, an array otherwise) *)
    let nodes = ns_to_array li in
    let k = Array.length nodes in
    let index =
      if 8 * k >= pg_size game then begin
        let a = Array.make (pg_size game) (-1) in
        Array.iteri (fun i v -> a.(v) <- i) nodes;
        (fun w -> a.(w))
      end else begin
        let h = Hashtbl.create (2 * k + 1) in
        Array.iteri (fun i v -> Hashtbl.replace h v i) nodes;
        (fun w -> match Hashtbl.find_opt h w with Some j -> j | None -> -1)
      end
    in
    pg_init k (fun i ->
      let v = nodes.(i) in
      let succs = pg_fold_succ (fun l w -> let j = index w in if j >= 0 then j :: l else l) [] game v in
      (pg_get_priority game v, pg_get_owner game v, succs, pg_get_desc game v));;

(* DEPRECATED: use subgame_by_list instead; it has the graph information built in now
let subgame_and_subgraph_by_list game tgraph li =
    let n = List.length li in
    let g = pg_create n in
	let t = Array.make n [] in
    let i = ref 0 in
    List.iter (fun arri ->
        let (pr, pl, delta, desc) = game.(arri) in
        game.(arri) <- (-2, !i, delta, desc);
        g.(!i) <- (pr, pl, [||], desc);
        i := !i + 1
    ) li;
    let i = ref 0 in
    List.iter (fun arri ->
        let (pr, pl, _, desc) = g.(!i) in
        let (_, _, delta, _) = game.(arri) in
        let l = ref [] in
		for j = 0 to (Array.length delta) - 1 do
			let (h, k, _, _) = game.(delta.(j)) in
				if h = -2 then l := k::!l
		done;
        g.(!i) <- (pr, pl, Array.of_list !l, desc);
        let l = ref [] in
		List.iter (fun j ->
			let (h, k, _, _) = game.(j) in
				if h = -2 then l := k::!l
		) tgraph.(arri);
		t.(!i) <- !l;
        i := !i + 1
    ) li;
    let i = ref 0 in
    List.iter (fun arri ->
        let (_, _, delta, desc) = game.(arri) in
        let (pr, pl, _, _) = g.(!i) in
        game.(arri) <- (pr, pl, delta, desc);
        i := !i + 1
    ) li;
    (g,t);;
 *)


(**************************************************************
 * Solution / Strategy Update Functions                       *
 **************************************************************)

(* result := sol o perm *)
(*
let permute_solution perm sol =
	let n = Array.length sol in
	let sol' = Array.make n (-1) in

    for i = 0 to n - 1 do
        sol'.(i) <- sol.(perm.(i))
    done;
    sol'
*)

(* result := perm^-1 o strat o perm *)
(*
let permute_strategy perm perm' strat =
	let n = Array.length strat in
	let strat' = Array.make n (-1) in

    for i = 0 to n - 1 do
    	let j = strat.(perm.(i)) in
	        strat'.(i) <- if j = -1 then -1 else perm'.(j)
    done;
    strat'
*)

exception Unmergable

let merge_strategies_inplace st1 st2 =
  let l = Array.length st1 in
  for i=0 to l-1 do
   st1.(i) <-  match (st1.(i),st2.(i)) with
                     (-1,x) -> x
                   | (x,-1) -> x
	 	   | _      -> raise Unmergable
  done

let merge_solutions_inplace sol1 sol2 =
  let l = Array.length sol1 in
  for i=0 to l-1 do
   sol1.(i) <-  match (sol1.(i),sol2.(i)) with
                      (-1,x) -> x
                    | (x,-1) -> x
	  	    | _      -> raise Unmergable
  done



(**************************************************************
 * Decomposition Functions                                    *
 **************************************************************)

type scc = int
	     
let strongly_connected_components (game: paritygame) (*tgraph*) =
  let l = pg_size game in
  let dfsnum = Array.make l (-1) in
  let index = Array.make l (-1) in

  let todo = ref [] in
  for i=l-1 downto 0 do
    if pg_isDefined game i then todo := i :: !todo
  done;

  let n = ref 0 in
  let visited = Array.make l false in

  let dfs v =
  	let st = Stack.create () in
  	Stack.push v st;
  	while not (Stack.is_empty st) do
  		let u = Stack.pop st in
  		let pushed = ref false in
  		if not visited.(u) then (
  			visited.(u) <- true;
  			ns_iter (fun w ->
  				if not visited.(w) then (
  					if not !pushed then (
  						Stack.push u st;
  						pushed := true
  					);
  					Stack.push w st
  				)
  			) (pg_get_successors game u)
  		);
  		if (not !pushed) && (dfsnum.(u) < 0) then (
  			dfsnum.(u) <- !n;
  			index.(!n) <- u;
  			incr n
  		)
  	done
  in

  for i=0 to l-1 do
    if not visited.(i) && pg_isDefined game i then dfs i
  done;

  decr n;

  for i=0 to l-1 do
    visited.(i) <- false
  done;

  let sccs = DynArray.create ns_empty in
  let int_set_empty = TreeSet.empty (fun (a:int) b -> Int.compare a b) in
  let topology = DynArray.create int_set_empty in
  let scc_index = Array.make l (-1) in
  let next_index = ref 0 in
  let roots = ref int_set_empty in
  let is_root = ref true in

  while !n >= 0 do
    DynArray.insert topology !next_index int_set_empty;
    is_root := true;
    todo := [index.(!n)];
    let scc = ref [] in

    while !todo <> [] do
      let v = List.hd !todo in
      todo := List.tl !todo;

      if not visited.(v) && dfsnum.(v) >= 0
      then (visited.(v) <- true;
            scc := v :: !scc;
            let succs = List.sort (fun x -> fun y -> Int.compare dfsnum.(y) dfsnum.(x)) (ns_nodes (pg_get_predecessors game v)) in
            todo := succs @ !todo;
            List.iter (fun w -> let c = scc_index.(w) in
                                if c > -1
                                then (DynArray.set topology c (TreeSet.add !next_index (DynArray.get topology c));
                                      is_root := false))
                       succs)
    done;
    let scc = ns_make !scc in
    DynArray.insert sccs !next_index scc;
    if !is_root then roots := TreeSet.add !next_index !roots;
    ns_iter (fun v -> scc_index.(v) <- !next_index) scc;
    incr next_index;

    while !n >= 0 && visited.(index.(!n)) do
      decr n
    done
  done;
  (DynArray.to_array sccs,
   scc_index,
   DynArray.to_array (DynArray.map [] (fun s -> TreeSet.fold (fun x -> fun l -> x::l) s []) topology),
   TreeSet.fold (fun x -> fun l -> x::l) !roots []);;

  
let sccs_compute_leaves roots topology =
	let leafs = ref TreeSet.empty_def in
	let rec process r =
		if topology.(r) = []
		then leafs := TreeSet.add r !leafs
		else List.iter process topology.(r)
	in
	List.iter process roots;
	TreeSet.elements !leafs;;


let sccs_compute_transposed_topology topology =
	let n = Array.length topology in
	let transp = Array.make n [] in
	Array.iteri (fun r -> List.iter (fun ch -> transp.(ch) <- r::transp.(ch))) topology;
	transp;;


let sccs_compute_connectors game (sccs, sccindex, topology, roots) =
	let s = Array.length sccs in
	let conn = Hashtbl.create 10 in
	let computed = Array.make s false in

	let rec subcompute r =
		if (topology.(r) != []) && (not computed.(r)) then (
			computed.(r) <- true;
			let temp = Array.make s [] in
			List.iter subcompute topology.(r);
			ns_iter (fun v -> ns_iter (fun w ->
							if sccindex.(w) != r
							then temp.(sccindex.(w)) <- (v, w)::temp.(sccindex.(w))
						    )
						    (pg_get_successors game v)
				  ) sccs.(r);
			List.iter (fun c ->	Hashtbl.add conn (r, c) temp.(c)) topology.(r)
		)
	in

	List.iter subcompute roots;
	conn;;


let show_sccs sccs topology roots =
  let s = ref "}" in
  let l = Array.length sccs in

  s := " {" ^ String.concat "," (List.map string_of_int roots) ^ !s;

  for i=1 to l-1 do
    s := "," ^ string_of_int (l-i) ^ "->{" ^ String.concat "," (List.map string_of_int (Array.get topology (l-i))) ^ "}" ^ !s
  done;
  if l > 0 then s := "0:{" ^ String.concat "," (List.map string_of_int (Array.get topology 0)) ^ "}" ^ !s;

  s := " {" ^ !s;

  for i=1 to l-1 do
    s := "," ^ string_of_int (l-i) ^ ":{" ^ String.concat "," (List.map string_of_int (ns_nodes (Array.get sccs (l-i)))) ^ "}" ^ !s
  done;
  if l > 0 then s := "0:{" ^ String.concat "," (List.map string_of_int (ns_nodes (Array.get sccs 0))) ^ "}" ^ !s;
  "{" ^ !s;;



(**************************************************************
 * Attractor Closure                                          *
 **************************************************************)

(* Attractor of [region] for [player], restricted to nodes satisfying
   [includeNode]. Nodes of the region count as attracted from the start; they
   belong to the result if [include_region] holds, or if they are attracted
   by the region themselves. A player node needs one successor that satisfies
   [includeNode] and is attracted; an opponent node needs all its successors
   to be attracted. Escape counters make this linear in the number of edges
   looked at: each attracted node is dequeued once, and each of its incoming
   edges is processed once. *)
let attr_closure_inplace' (game: paritygame) strategy player region include_region includeNode overwrite_strat =
  let size = ns_size region in
  let attracted = Hashtbl.create (2 * size + 16) in   (* counts as attracted *)
  let added = Hashtbl.create (2 * size + 16) in       (* in the result *)
  let escapes = Hashtbl.create 64 in
  let result = ref [] in
  let todo = Queue.create () in
  ns_iter (fun v ->
    Hashtbl.replace attracted v ();
    if include_region then (Hashtbl.replace added v (); result := v :: !result);
    Queue.add v todo) region;
  let add v =
    Hashtbl.replace added v ();
    result := v :: !result;
    if not (Hashtbl.mem attracted v) then (
      Hashtbl.replace attracted v ();
      Queue.add v todo)
  in
  while not (Queue.is_empty todo) do
    let u = Queue.take todo in
    let u_included = includeNode u in
    pg_iter_pred (fun v ->
      if includeNode v && not (Hashtbl.mem added v) then begin
        if pg_get_owner game v = player then begin
          if u_included then begin
            if overwrite_strat || strategy.(v) < 0 then strategy.(v) <- u;
            add v
          end
        end else begin
          let c = match Hashtbl.find_opt escapes v with
            | Some c -> c
            | None -> pg_succ_count game v in
          let c = c - 1 in
          Hashtbl.replace escapes v c;
          if c = 0 then add v
        end
      end) game u
  done;
  ns_make !result;;


let attr_closure_inplace game strategy player region =
	attr_closure_inplace' game strategy player region true (fun _ -> true) true;;


let attractor_closure_inplace_sol_strat game deltafilter sol strat pl0 pl1 =
	let sol0 = attr_closure_inplace' game strat 0 pl0 true (fun v -> not (ns_elem v pl1)) true in
	let sol1 = attr_closure_inplace' game strat 1 pl1 true (fun v -> not (ns_elem v pl0)) true in
	ns_iter (fun q -> sol.(q) <- 0) sol0;
	ns_iter (fun q -> sol.(q) <- 1) sol1;
	(sol0, sol1);;



(**************************************************************
 * Dominion Functions                                         *
 **************************************************************)

let pg_set_closed pg nodeset pl =
    ns_forall (fun q ->
		     let pl' = pg_get_owner pg q in
		     let delta = pg_get_successors pg q in                              
		     if pl = pl'
		     then ns_fold (fun r i -> r || ns_elem i nodeset) false delta
		     else ns_fold (fun r i -> r && ns_elem i nodeset) true delta
    ) nodeset;;

let pg_set_dominion solver pg nodeset pl =
	if pg_set_closed pg nodeset pl then (
        let l = ns_nodes nodeset in
        let a = Array.of_list l in
        let (sol, strat') = solver (subgame_by_list pg nodeset) in
        if ArrayUtils.forall sol (fun _ pl' -> pl' = pl)
        then (
        	let strat = Array.make (pg_size pg) (-1) in
            let i = ref 0 in
            List.iter (fun q ->
                if strat'.(!i) != -1
                then strat.(q) <- a.(strat'.(!i));
                i := !i + 1
            ) l;
            Some strat
        )
        else None
    )
    else None;;



(**************************************************************
 * Partial Parity Game                                        *
 **************************************************************)

type partial_paritygame = int * (int -> int Enumerators.enumerator) * (int -> int * int) * (int -> string option)
type partial_solution = int -> int * int option
type partial_solver = partial_paritygame -> partial_solution

(* Canonically maps a paritygame to its associated paritygame2 *)
let induce_partialparitygame (pg: paritygame) start =
	let delta i = Enumerators.of_list (ns_nodes (pg_get_successors pg i)) in
	let data i = (pg_get_priority pg i, pg_get_owner pg i) in
	let desc i = pg_get_desc pg i in
	((start, delta, data, desc): partial_paritygame);;

let induce_counting_partialparitygame (pg: paritygame) start =
	let counter = ref 0 in
	let access = Array.make (pg_size pg) false in
	let delta i =
		if not access.(i) then (
			access.(i) <- true;
			incr counter
		);
		Enumerators.of_list (ns_nodes (pg_get_successors pg i))
	in
	let data i =
		if not access.(i) then (
			access.(i) <- true;
			incr counter
		);
		(pg_get_priority pg i, pg_get_owner pg i)
	in
	let desc i =
		if not access.(i) then (
			access.(i) <- true;
			incr counter
		);
		pg_get_desc pg i
	in
		(counter, ((start, delta, data, desc): partial_paritygame));;

		
let partially_solve_dominion (pg: paritygame) (start: int) (partially_solve: partial_solver) =
	let n = pg_size pg in
	let (_, delta, data, desc) = induce_partialparitygame pg start in
	let solution = Array.make n (-1) in
	let strategy = Array.make n (-1) in

	let rec expand i f =
		if solution.(i) > -1 then ()
		else let (winner, strat) = f i in
			 	solution.(i) <- winner;
			 	match strat with
			 		Some j -> (
			 			strategy.(i) <- j;
			 			expand j f
			 		)
			 	|   None -> ns_iter (fun x -> expand x f) (pg_get_successors pg i)
	in

    expand start (partially_solve (start, delta, data, desc));

	(solution, strategy);;


(*
	Takes a paritygame pg
	      and a partially solving function s
	      	taking a paritygame2
	      	       a starting node
	      	returning a map sol: int -> winner * strategy_decision option
	returning solution x strategy on the whole game
*)
let partially_solve_game (pg: paritygame) partially_solve =
	let n = pg_size pg in
	let (_, delta, data, desc) = induce_partialparitygame pg 0 in
	let solution = Array.make n (-1) in
	let strategy = Array.make n (-1) in
	let data' node =
		if solution.(node) = -1
		then data node
		else (solution.(node), snd (data node))
	in
	let delta' node =
		if solution.(node) = -1
		then delta node
		else Enumerators.singleton node
	in

	let rec expand i f =
		if solution.(i) > -1 then ()
		else let (winner, strat) = f i in
			 	solution.(i) <- winner;
			 	match strat with
			 		Some j -> (
			 			strategy.(i) <- j;
			 			expand j f
			 		)
			 	|   None -> ns_iter (fun x -> expand x f) (pg_get_successors pg i)
	in

    for i = 0 to n - 1 do
        if (solution.(i) > -1) || (pg_get_owner pg i < 0) then ()
        else expand i (partially_solve (i, delta', data', desc))
    done;

	(solution, strategy);;



(**************************************************************
 * Game Information                                           *
 **************************************************************)

let get_player_decision_info game =
    let hasPl0 = ref false in
    let hasPl1 = ref false in
    let n = pg_size game in
    let i = ref 0 in
    while (!i < n) && (not (!hasPl0 && !hasPl1)) do
        if (ns_size (pg_get_successors game !i) > 1) (* && (ArrayUtils.exists delta (fun _ el -> delta.(0) != el)) *)
        then (if pg_get_owner game !i = 0 then hasPl0 else hasPl1) := true;
        incr i
    done;
    (!hasPl0, !hasPl1);;


let is_single_parity_game game =
    let hasPar0 = ref false in
    let hasPar1 = ref false in
    let n = pg_size game in
    let i = ref 0 in
    while (!i < n) && (not (!hasPar0 && !hasPar1)) do
    	let pr = pg_get_priority game !i in
    	if pr >= 0
    	then (if pr mod 2 = 0 then hasPar0 else hasPar1) := true;
    	incr i
    done;
    if !hasPar0 && !hasPar1
    then None
    else Some (if !hasPar0 then 0 else 1);;


let number_of_strategies game pl m =
  let n = ref 1 in
  pg_iterate (fun v -> fun (_,p,vs,_,_) -> if !n < m && p=pl then n := !n * (ns_size vs)) game;
  min !n m


let compute_priority_reach_array game player =
    let maxprspm = (pg_max_prio_for game (1 - player)) / 2 in
    (* Dumb version (!)  *)
    let rec calc_iter (game': paritygame) maxvalues =
        let badPrio = pg_max_prio_for game' (1 - player) in
        let goodPrio = pg_max_prio_for game' player in
        if badPrio >= 0 then (
            let nodes = ref ns_empty in
            if goodPrio > badPrio then
                pg_iterate (fun i (pr, _, _, _, _) ->
                    if pr > badPrio then nodes := ns_add i !nodes
                ) game'
            else (
                let (sccs, sccindex, topology, roots): nodeset array * scc array * scc list array * scc list = strongly_connected_components game' in
                let sccs: nodeset array = sccs in
                let sccentry = Array.make (Array.length sccs) (-1) in
                let rec count_nodes r =
                	if sccentry.(r) = -1 then (
                        List.iter count_nodes topology.(r);
                        sccentry.(r) <- List.fold_left (fun a i -> a + sccentry.(i)) 0 topology.(r);
                        ns_iter (fun v ->
                        	if pg_get_priority game' v = badPrio then sccentry.(r) <- 1 + sccentry.(r)
                        ) sccs.(r)
					)
                in
                List.iter count_nodes roots;
                pg_iterate (fun i (pr, _, _, _, _) ->
                    if pr >= 0 then (maxvalues.(i)).(badPrio / 2) <- 1 + sccentry.(sccindex.(i));
                    if pr = badPrio then nodes := ns_add i !nodes
                ) game'
            );
            pg_remove_nodes game' !nodes;
            calc_iter game' maxvalues
        )
    in
    let game' = pg_copy game in
    let maxvalues = Array.make_matrix (pg_size game') (1 + maxprspm) 1 in
    calc_iter game' maxvalues;
    maxvalues;;




(**************************************************************
 * Dynamic Parity Game                                        *
 **************************************************************)

type dynamic_paritygame = (priority * player * string option) DynamicGraph.dynamic_graph

let paritygame_to_dynamic_paritygame game =
	let graph = DynamicGraph.make () in
	pg_iterate (fun i (pr, pl, _, _, desc) ->
		DynamicGraph.add_node i (pr, pl, desc) graph
	) game;
	pg_iterate (fun i (_, _, tr, _, _) ->
		ns_iter (fun j -> DynamicGraph.add_edge i j graph) tr
	) game;
	graph

let dynamic_subgame_by_strategy graph strat =
	DynamicGraph.sub_graph_by_edge_pred (fun v w ->
		strat.(v) = -1 || strat.(v) = w
	) graph

let paritygame_to_dynamic_paritygame_by_strategy game strat =
	let graph = DynamicGraph.make () in
	pg_iterate (fun i (pr, pl, _, _, desc) ->
		DynamicGraph.add_node i (pr, pl, desc) graph
	) game;
	pg_iterate (fun i (_, _, tr, _, _) ->
		if strat.(i) = -1
		then ns_iter (fun j -> DynamicGraph.add_edge i j graph) tr
		else DynamicGraph.add_edge i strat.(i) graph
	) game;
	graph


(********************************************************
 * a type and data structure for sets of game nodes     *
 ********************************************************)

module NodeSet = Set.Make(
struct
  type t = int
  let compare = Int.compare
end);;

module NodePairSet = Set.Make(
struct
  type t = int * int
  let compare = compare
end);;


(********************************************************
 * Modal logic operations on sets of game nodes.        *
 * takes a set of nodes, a parity game and its          *
 *  transposed graph                                    *
 ********************************************************)

(* return the set of all nodes which have a successors in t *)

  
let diamond game t =
  NodeSet.fold (fun v -> fun s -> 
                 ns_fold (fun s' -> fun u ->
                                   if pg_isDefined game u then 
                                     NodeSet.add u s'
                                   else s')  
                                 s (pg_get_predecessors game v)) 
               t NodeSet.empty 
  
  
(* return the set of all nodes for which all successors are in t *)

let box game t =
  let c = diamond game t in      
  NodeSet.filter (fun v -> if pg_isDefined game v then
                             ns_fold (fun b -> fun w -> b && NodeSet.mem w t) true (pg_get_successors game v)
                           else
                             false
                 ) c 
  


(********************************************************
 * Building Parity Games                                *
 ********************************************************)

module type PGDescription = 
  sig
    type gamenode

    val compare    : gamenode -> gamenode -> int

    val owner      : gamenode -> player
    val priority   : gamenode -> priority
    val successors : gamenode -> gamenode list
    val show_node  : gamenode -> string option

    val initnodes  : unit -> gamenode list
  end;;

module type PGBuilder = 
  sig
    type gamenode
	   
    val build            : unit -> paritygame
    val build_from_node  : gamenode -> paritygame
    val build_from_nodes : gamenode list -> paritygame
  end

module Build(T: PGDescription) : (PGBuilder with type gamenode = T.gamenode ) =
  struct

    type gamenode = T.gamenode  
	   
    module Encoding = Map.Make(
      struct 
        type t = T.gamenode 
        let compare = compare 
      end);;

    let codes = ref Encoding.empty

    let next_code = ref 0


    let encode v = try
                     Encoding.find v !codes
                   with Not_found -> begin
                                       codes := Encoding.add v !next_code !codes;
                                       incr next_code;
                                       !next_code - 1
                                     end

    let build_from_nodes vlist = 
      let rec iterate acc visited = 
        function []          -> acc
               | ((v,c)::vs) -> begin
                                if NodeSet.mem c visited then
                                  iterate acc visited vs
                                else
                                  let ws = T.successors v in
                                  let ds = List.map encode ws in
                                  iterate ((c, T.owner v, T.priority v, ds, T.show_node v) :: acc) (NodeSet.add c visited) ((List.combine ws ds) @ vs)
                              end
      in
      let nodes = iterate [] NodeSet.empty (List.map (fun v -> (v,encode v)) vlist) in
      let game = pg_create (List.length nodes) in
      let rec transform = 
        function []                  -> ()
	       | ((v,o,p,ws,nm)::ns) -> pg_set_priority game v p;
					pg_set_owner game v o;
					pg_set_desc game v nm;
					List.iter (fun w -> pg_add_edge game v w) ws;
                                        transform ns
      in
      transform nodes;
      game
			
    let build_from_node v = build_from_nodes [v]

    let build _ = build_from_nodes (T.initnodes ())
  end;;


