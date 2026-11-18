open Arg ;;
open Tcsargs;;
open Tcsbasedata;;
open Paritygame;;
open Stratimprgenerators;;

(* keydadversary n : fearnleysubexp grafted with an ALTERNATIVE return path per
   bit cycle -- the best of several attempts to defeat region key d
   = (entry r, max core priority p) + the frozen-core full-response replay.

   This is the ONLY attempt that both (a) keeps the counter's working back-edge
   dynamics (so strongly-stuck back edges actually form and Learn-All engages) and
   (b) adds a second P0 vertex (CycleNodeAlt i) on an alternative return to the SAME
   CycleCenter i with the SAME dominating priority 4i+4, intended to make key d's
   returning core GROW (the frozen stored core would then omit CycleNodeAlt i and
   replay could not pull it in).

   Measured outcome: back edges form and replays fire (correct vs `-global
   recursive`), but the core_miss / max_core_growth diagnostics stay 0 -- strategy
   improvement never routes the alternate path into the core as an improvable
   out-of-stored-core node.  The missing ingredient is a valuation-level TRIGGER
   that DELAYS the alternate path's profitability; a mere alternate edge is not
   enough.  Kept as the documented scaffold for adding such a trigger.

   Other attempts that FAILED and were discarded (see findings doc):
   - standalone hub / nested-shell gadgets: never produced a stuck back edge (the
     stuck dynamics are emergent from the counter's UpperSelector<->CycleSelector
     <->DecLane feedback, not reproducible in isolation);
   - merging CycleCenter vertices across bits (shared entry r): collapses the
     exponential hardness (couples the toggles) -> trivial, 1 swoop.
   The recurring obstruction: sharing key d's entry vertex r across bits couples
   the per-bit toggles and destroys the hardness, because r IS each toggle's return
   point. *)

type gamenode = DecLaneEven of int
			  | DecLaneOdd of int
			  | DecLaneRoot
			  | CycleNode of int * int
			  | CycleNodeAlt of int
			  | FlipSel of int        (* P1 route selector: flips which route to the center *)
			  | RouteU1 of int        (* even vertex on route A (priority < center) *)
			  | RouteU2 of int        (* even vertex on route B (priority < center) *)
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

let symb_to_str = function DecLaneEven i -> "a" ^ string_of_int i | DecLaneOdd i -> "t" ^ string_of_int i | DecLaneRoot -> "c" | CycleNode (i,j) -> "d(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleNodeAlt i -> "dalt" ^ string_of_int i | FlipSel i -> "flip" ^ string_of_int i | RouteU1 i -> "U1_" ^ string_of_int i | RouteU2 i -> "U2_" ^ string_of_int i | CycleCenter i -> "e" ^ string_of_int i | CycleCenterBadEntry i -> "m" ^ string_of_int i | CycleCenterBadEntryX i -> "q" ^ string_of_int i | CycleNodeCho (i,j) -> "u(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleBadEntrySel (i,j) -> "v(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleBadEntrySelX (i,j) -> "w(" ^ string_of_int i ^ "," ^ string_of_int j ^ ")" | CycleAccess i -> "f" ^ string_of_int i | CycleSelector i -> "g" ^ string_of_int i | CycleLeaver i -> "h" ^ string_of_int i | UpperSelector i -> "k" ^ string_of_int i | FinalSink -> "z" | FinalCycle -> "x" | StartEven -> "s" | BitSelector -> "r"

let mkli n f = (Array.to_list (Array.init n f))

let generator_game_func arguments =

    if (Array.length arguments != 1) then (failwith "specify index of game");
	let n = int_of_string arguments.(0) in
	let withfearnley = true in

	let pg = SymbolicParityGame.create_new FinalCycle in
	let add sy pr pl li = SymbolicParityGame.add_node pg sy pr pl (Array.of_list li) (Some (symb_to_str sy)) in

	add FinalCycle 1 plr_Odd [FinalCycle];
	add StartEven (10 * n + 6) plr_Even ( (FinalSink::(mkli n (fun j -> CycleAccess j))));
	add DecLaneRoot (10 * n + 4) plr_Even [StartEven; BitSelector];
	add BitSelector (10 * n + 8) plr_Even ( (FinalSink::(mkli n (fun j -> CycleSelector j))));
	add FinalSink (18 * n + 10) plr_Odd [FinalCycle];

	for i = 0 to 3 * n - 1 do
		add (DecLaneEven i) (4 * n + 2 * i + 4) plr_Odd [DecLaneOdd i];
		add (DecLaneOdd i) (4 * n + 2 * i + 3) plr_Even (if i = 0 then  [DecLaneRoot; BitSelector; StartEven] else  [DecLaneOdd (i - 1); BitSelector; StartEven])
	done;

	for i = 0 to n - 1 do
		if withfearnley then (
			for j = i + 1 to n - 1 do
				add (CycleNodeCho (i,j)) 3 plr_Even [CycleBadEntrySel (i,j); CycleBadEntrySelX (i,j)];
				add (CycleBadEntrySel (i,j)) 3 plr_Odd [CycleCenterBadEntry j; (if j = i+1 then CycleCenter i else CycleNodeCho (i,j-1))];
				add (CycleBadEntrySelX (i,j)) 2 plr_Odd [CycleCenterBadEntryX j; (if j = i+1 then CycleCenter i else CycleNodeCho (i,j-1))];
			done;
		);
		(* alternate return node: Even, same priority as the cycle nodes *)
		add (CycleNodeAlt i) (4 * i + 3) plr_Even ([CycleCenter i; StartEven] @ (mkli (3 * i + 3) (fun j -> DecLaneEven j)) @ [BitSelector]);
		(* track-a counterexample recipe: a P1 route-selector choosing between two
		   even vertices U1/U2 (both priority < center 4i+4), each a distinct route
		   back to CycleCenter i.  The P1 counter-strategy may flip which route is the
		   best response, so the returning core's improvable-P0 content can differ for
		   the SAME (CycleCenter i, 4i+4) -- the growing/shifting-core condition. *)
		add (FlipSel i) 2 plr_Odd [RouteU1 i; RouteU2 i];
		add (RouteU1 i) (4 * i + 2) plr_Even [CycleNode (i,0)];
		add (RouteU2 i) (4 * i + 2) plr_Even [CycleNodeAlt i];
		add (CycleNode (i,1)) (4 * i + 3) plr_Even ( ([StartEven; CycleNode (i,0)] @ (mkli (3 * i + 3) (fun j -> DecLaneEven j)) @ [BitSelector]));
		add (CycleNode (i,0)) (4 * i + 3) plr_Even ( ([StartEven; (if i = n-1 then CycleCenter i else CycleNodeCho (i,n-1)); CycleNodeAlt i; FlipSel i] @ (mkli (3 * i + 3) (fun j -> DecLaneEven j)) @ [BitSelector]));
		add (CycleCenter i) (4 * i + 4) plr_Odd [CycleNode (i,1); CycleLeaver i];
		if withfearnley then (
			add (CycleCenterBadEntry i) (10 * n + 9 + 2 * i) plr_Odd [CycleCenter i];
			add (CycleCenterBadEntryX i) (12 * n + 6 * i + 13) plr_Odd [CycleLeaver i];
		);
		add (CycleLeaver i) (12 * n + 6 * i + 14) plr_Odd [UpperSelector i];
		add (UpperSelector i) (12 * n + 6 * i + 9) plr_Even ((FinalSink::(mkli (n - i - 1) (fun j -> CycleSelector (n - j - 1)))));
        add (CycleAccess i) (12 * n + 6 * i + 11) plr_Odd [CycleCenter i];
        add (CycleSelector i) (4 * i + 6) plr_Even [CycleAccess i; UpperSelector i];
	done;

	SymbolicParityGame.to_paritygame pg;;

let register _ =
    register_strat_impr_gen {
        ident = "keydadversary";
        description = "Fearnley + alternate return path: attempted adversary for region key d replay";
        parity_game = Some generator_game_func;
        generalized_mdp = None;
    }
