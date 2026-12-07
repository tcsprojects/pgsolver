(* Same interface as Tcsgraph.DynamicGraph in tcs-lib; see pgdyngraph.ml *)

open Tcsset

module DynamicGraph : sig

    type 'a dynamic_graph

    type comparison_func = int -> int -> int

    val make: unit -> 'a dynamic_graph

    val add_cmp: comparison_func -> 'a dynamic_graph -> int

    val copy_graph: 'a dynamic_graph -> 'a dynamic_graph

    val head_copy: 'a dynamic_graph -> 'a dynamic_graph

    val size: 'a dynamic_graph -> int

    val has_node: int -> 'a dynamic_graph -> bool

    val has_edge: int -> int -> 'a dynamic_graph -> bool

    val get_node_data: int -> 'a dynamic_graph -> 'a

    val set_node_data: int -> 'a -> 'a dynamic_graph -> unit

	val get_node_pred: int -> 'a dynamic_graph -> int TreeSet.t

	val get_node_succ: int -> 'a dynamic_graph -> int TreeSet.t

    val add_node: int -> 'a -> 'a dynamic_graph -> unit

    val del_node: int -> 'a dynamic_graph -> unit

    val add_edge: int -> int -> 'a dynamic_graph -> unit

    val del_edge: int -> int -> 'a dynamic_graph -> unit

    val iter: (int -> ('a * int TreeSet.t * int TreeSet.t) -> unit) -> 'a dynamic_graph -> unit

    val iter_by: (int -> unit) -> int -> 'a dynamic_graph -> unit
    
    val sub_graph_by_edge_pred: (int -> int -> bool) -> 'a dynamic_graph -> 'a dynamic_graph

	val sub_graph_by_node_closure: int -> (int -> (int -> unit) -> unit) -> 'a dynamic_graph -> 'a dynamic_graph

	val depth_find: int -> (int -> bool) -> (int -> bool)-> 'a dynamic_graph -> bool

end

(* A fresh "seen before?" function on nodes, for the ...2 variants of
   Tcsgraph.GraphUtils: false the first time a node is seen, true afterwards *)
val node_occurrence : unit -> int -> bool
