(* Persistent sets of elements with integer keys (priority, index), as AVL
   trees ordered by key, with the size in every node. Used for the path sets
   of the local strategy improvement solvers: two sets are compared by walking
   them from the largest key down and stopping at the first difference;
   subtrees shared by both sets (after persistent updates) are skipped. *)

type 'a t = E | N of 'a t * int * int * 'a * 'a t * int * int
(* left, priority, index, element, right, height, size *)

let empty = E
let height = function E -> 0 | N (_, _, _, _, _, h, _) -> h
let cardinal = function E -> 0 | N (_, _, _, _, _, _, s) -> s
let mk l p i v r =
	let hl = height l and hr = height r in
	N (l, p, i, v, r, (if hl >= hr then hl + 1 else hr + 1), cardinal l + cardinal r + 1)

let bal l p i v r =
	let hl = height l and hr = height r in
	if hl > hr + 2 then (
		match l with
			E -> assert false
		|	N (ll, lp, li, lv, lr, _, _) ->
				if height ll >= height lr then mk ll lp li lv (mk lr p i v r)
				else match lr with
					E -> assert false
				|	N (lrl, lrp, lri, lrv, lrr, _, _) ->
						mk (mk ll lp li lv lrl) lrp lri lrv (mk lrr p i v r)
	)
	else if hr > hl + 2 then (
		match r with
			E -> assert false
		|	N (rl, rp, ri, rv, rr, _, _) ->
				if height rr >= height rl then mk (mk l p i v rl) rp ri rv rr
				else match rl with
					E -> assert false
				|	N (rll, rlp, rli, rlv, rlr, _, _) ->
						mk (mk l p i v rll) rlp rli rlv (mk rlr rp ri rv rr)
	)
	else mk l p i v r

let cmpk (p : int) (i : int) p' i' =
	if p <> p' then compare p p' else compare i i'

let rec add p i v t =
	match t with
		E -> N (E, p, i, v, E, 1, 1)
	|	N (l, p', i', v', r, _, _) ->
			let c = cmpk p i p' i' in
			if c = 0 then t
			else if c < 0 then bal (add p i v l) p' i' v' r
			else bal l p' i' v' (add p i v r)

let rec fold f t acc =
	match t with
		E -> acc
	|	N (l, _, _, v, r, _, _) -> fold f l (f v (fold f r acc))

let elements t = fold (fun v l -> v :: l) t []

(* descending enumeration: element, its left subtree, rest *)
type 'a enum = End | More of int * int * 'a * 'a t * 'a enum

let rec cons t e =
	match t with
		E -> e
	|	N (l, p, i, v, r, _, _) -> cons r (More (p, i, v, l, e))

(* the most relevant element that is in exactly one of the two sets, and
   whether it is in the first one *)
let max_diff t1 t2 =
	let rec go e1 e2 =
		match e1, e2 with
			End, End -> None
		|	More (_, _, v, _, _), End -> Some (v, true)
		|	End, More (_, _, v, _, _) -> Some (v, false)
		|	More (p1, i1, v1, l1, r1), More (p2, i2, v2, l2, r2) ->
				let c = cmpk p1 i1 p2 i2 in
				if c > 0 then Some (v1, true)
				else if c < 0 then Some (v2, false)
				else if l1 == l2 then go r1 r2
				else go (cons l1 r1) (cons l2 r2)
	in
	if t1 == t2 then None else go (cons t1 End) (cons t2 End)

let rec mem p i t =
	match t with
		E -> false
	|	N (l, p', i', _, r, _, _) ->
			let c = cmpk p i p' i' in
			c = 0 || mem p i (if c < 0 then l else r)

(* equality of the key sets; subtrees shared by both sets are skipped *)
let equal t1 t2 =
	let rec go e1 e2 =
		match e1, e2 with
			End, End -> true
		|	End, _ | _, End -> false
		|	More (p1, i1, _, l1, r1), More (p2, i2, _, l2, r2) ->
				cmpk p1 i1 p2 i2 = 0 &&
				(if l1 == l2 then go r1 r2 else go (cons l1 r1) (cons l2 r2))
	in
	t1 == t2 || (cardinal t1 = cardinal t2 && go (cons t1 End) (cons t2 End))
