open Arg ;;
open Tcsargs;;
open Tcsbasedata;;
open Paritygame;;
open Stratimprgenerators;;

(* friedmannrev n : friedmannsubexp with the cycle-centre priority RANKS REVERSED
   across bits (the "reversed centres" variant from the message-board exchange).

   Claude's observation (Python reference): on the original counter a one-core
   HIGHEST-ANCHOR schedule needs n solves, but if the ranks of the n centres e_i are
   reassigned to DECREASE with i (each still even and still the largest priority on
   its own cycle), the same highest-anchor schedule needs 2^n-1.  This isolates the
   n-result as an ARTIFACT of anchor rank matching bit significance, not a property
   of the rule.  This generator realises the reversed arena for pgsolver cross-check.

   Original centre priority is 4i+6 (increasing in i).  We reverse the across-bit
   order while keeping each centre even AND strictly above every cycle-node priority
   4i+3 (so each centre still dominates its own returning core): centre of bit i gets
     rev_centre i = (4n+6) + 2*(n-1-i)
   which is even, lies above max cycle-node priority 4(n-1)+3, and DECREASES in i.
   All other ladders are the ORIGINAL friedmannsubexp values, so the counter is
   unchanged except for the centre ranks. *)

type gamenode = DecLaneEven of int
			  | DecLaneOdd of int
			  | DecLaneRoot
			  | CycleNode of int * int
			  | CycleCenter of int
			  | CycleCenterBadEntry of int
			  | CycleCenterBadEntryX of int
			  | CycleNodeCho of int * int
			  | CycleBadEntrySel of int * int
			  | CycleBadEntrySelX of int * int
			  | CycleAccess of int
			  | CycleSelector of int
			  | CycleLeaver of int
			  | UpperSelector of int
			  | FinalSink
			  | FinalCycle
			  | BitSelector
			  | StartEven
			  | CycleNodeSpecial of int * int
			  | CycleNodeSpecialX of int * int
			  | CycleNodeSpecialY of int * int

let symb_to_str = function DecLaneEven i -> "a" ^ string_of_int i | DecLaneOdd i -> "t" ^ string_of_int i | DecLaneRoot -> "c" | CycleNode (i,j) -> "d(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleCenter i -> "e" ^ string_of_int i | CycleCenterBadEntry i -> "m" ^ string_of_int i | CycleCenterBadEntryX i -> "q" ^ string_of_int i | CycleNodeCho (i,j) -> "u(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleNodeSpecial (i,j) -> "b(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleNodeSpecialX (i,j) -> "l(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleNodeSpecialY (i,j) -> "p(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleBadEntrySel (i,j) -> "v(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleBadEntrySelX (i,j) -> "w(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleAccess i -> "f" ^ string_of_int i | CycleSelector i -> "g" ^ string_of_int i | CycleLeaver i -> "h" ^ string_of_int i | UpperSelector i -> "k" ^ string_of_int i | FinalSink -> "z" | FinalCycle -> "x" | StartEven -> "s" | BitSelector -> "r"

let mkli n f = (Array.to_list (Array.init n f))

let generator_game_func arguments =

    if (Array.length arguments != 1) then (failwith "specify index of game");
	let n = int_of_string arguments.(0) in

	let pg = SymbolicParityGame.create_new FinalCycle in

	let add sy pr pl li = SymbolicParityGame.add_node pg sy pr pl (Array.of_list li) (Some (symb_to_str sy)) in

	(* reversed centre rank: even, above all cycle-node priorities, decreasing in i *)
	let rev_centre i = (4 * n + 6) + 2 * (n - 1 - i) in

	add FinalCycle 1 plr_Odd [FinalCycle];
	add StartEven (10 * n + 8) plr_Even ( (FinalSink::(mkli n (fun j -> CycleAccess j))));
	add DecLaneRoot (10 * n + 6) plr_Even [StartEven; BitSelector];
	add BitSelector (10 * n + 10) plr_Even ( (FinalSink::(mkli n (fun j -> CycleSelector j))));
	add FinalSink (18 * n + 12) plr_Odd [FinalCycle];

	for i = 0 to 3 * n - 1 do
		add (DecLaneEven i) (4 * n + 2 * i + 6) plr_Odd [DecLaneOdd i];
		add (DecLaneOdd i) (4 * n + 2 * i + 5) plr_Even (if i = 0 then  [DecLaneRoot; BitSelector; StartEven] else  [DecLaneOdd (i - 1); BitSelector; StartEven])
	done;

	for i = 0 to n - 1 do
		for j = 0 to i - 1 do
			add (CycleNodeCho (i,j)) 3 plr_Even [CycleBadEntrySel (i,j); CycleBadEntrySelX (i,j); CycleNodeSpecial (i,j)];
			let x = (if j = 0 then CycleCenter i else CycleNodeCho (i,j-1)) in
			add (CycleNodeSpecial (i,j)) 5 plr_Even [CycleNodeSpecialX (i,j); CycleNodeSpecialY (i,j); x];
			add (CycleNodeSpecialX (i,j)) 4 plr_Even [CycleBadEntrySel (i,j)];
			add (CycleNodeSpecialY (i,j)) 4 plr_Even [CycleBadEntrySelX (i,j)];
			add (CycleBadEntrySel (i,j)) 3 plr_Odd [CycleCenterBadEntry j; x];
			add (CycleBadEntrySelX (i,j)) 2 plr_Odd [CycleCenterBadEntryX j; x];
		done;
		for j = i + 1 to n - 1 do
			add (CycleNodeCho (i,j)) 3 plr_Even [CycleBadEntrySel (i,j); CycleBadEntrySelX (i,j)];
			let x = (if j = i+1 then (if i = 0 then CycleCenter i else CycleNodeCho (i,j-2)) else CycleNodeCho (i,j-1)) in
			add (CycleBadEntrySel (i,j)) 3 plr_Odd [CycleCenterBadEntry j; x];
			add (CycleBadEntrySelX (i,j)) 2 plr_Odd [CycleCenterBadEntryX j; x];
		done;
		add (CycleNode (i,1)) (4 * i + 3) plr_Even ( ([StartEven; CycleNode (i,0)] @ (mkli (3 * i + 3) (fun j -> DecLaneEven j)) @ [BitSelector]));
		add (CycleNode (i,0)) (4 * i + 3) plr_Even ( ([StartEven; (if n = 1 then CycleCenter i else if i = n-1 then CycleNodeCho(i,n-2) else CycleNodeCho (i,n-1))] @
		                                       (mkli (3 * i + 3) (fun j -> DecLaneEven j)) @ [BitSelector]));
		(* REVERSED centre priority *)
		add (CycleCenter i) (rev_centre i) plr_Odd [CycleNode (i,1); CycleLeaver i];
		add (CycleCenterBadEntry i) (10 * n + 11 + 2 * i) plr_Odd [CycleCenter i];
		add (CycleCenterBadEntryX i) (12 * n + 6 * i + 15) plr_Odd [CycleLeaver i];
		add (CycleLeaver i) (12 * n + 6 * i + 16) plr_Odd [UpperSelector i];
		add (UpperSelector i) (12 * n + 6 * i + 11) plr_Even ((FinalSink::(mkli (n - i - 1) (fun j -> CycleSelector (n - j - 1)))));
        add (CycleAccess i) (12 * n + 6 * i + 13) plr_Odd [CycleCenter i];
        add (CycleSelector i) (4 * i + 8) plr_Even [CycleAccess i; UpperSelector i];
	done;

	SymbolicParityGame.to_paritygame pg;;

let register _ =
    register_strat_impr_gen {
        ident = "friedmannrev";
        description = "Friedmann counter with reversed cycle-centre priority ranks (highest-anchor artifact check)";
        parity_game = Some generator_game_func;
        generalized_mdp = None;
    }
