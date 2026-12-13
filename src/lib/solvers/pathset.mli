(* Persistent sets of elements with integer keys (priority, index), ordered by
   key. Elements with equal keys are considered equal. *)

type 'a t

val empty : 'a t
val cardinal : 'a t -> int                      (* O(1) *)
val add : int -> int -> 'a -> 'a t -> 'a t        (* add p i v s; no change if key (p, i) is in s *)
val mem : int -> int -> 'a t -> bool
val elements : 'a t -> 'a list                  (* in increasing key order *)

(* the element with the largest key that is in exactly one of the two sets,
   and whether it is in the first one; None if the key sets are equal *)
val max_diff : 'a t -> 'a t -> ('a * bool) option

val equal : 'a t -> 'a t -> bool                (* equality of the key sets *)
