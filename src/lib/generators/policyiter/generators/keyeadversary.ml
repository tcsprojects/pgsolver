open Arg ;;
open Tcsargs;;
open Tcsbasedata;;
open Paritygame;;
open Stratimprgenerators;;

(* keyeadversary n : a deliberately adversarial family for the game-agnostic
   region key e = "max priority on the returning core".

   It is Friedmann's subexponential binary counter (friedmannsubexp), but with the
   per-bit discriminating priorities COLLAPSED so that every bit cycle's returning
   core shares the SAME dominating priority.  The point: key e identifies a learned
   region purely by the dominating priority of the cycle a back edge closes.  On
   the original friedmannsubexp, each bit i's cycle has a distinct center priority
   (4*i+6), so key e sees n distinct regions (linear).  Here we make all bit cycles
   share one dominating priority band, so key e can no longer tell the n bit cycles
   apart -- yet the game still has 2^n reachable strategy configurations.  The
   learner stores ONE core for the shared priority and replays it; it is the wrong
   core for other bits, so the replay is useless and the scheme must grind.

   To keep the game a VALID and CORRECT parity game (same winner structure as the
   counter) while collapsing the key-visible priority, we keep the relative ORDER
   of priorities intact within each bit's own cycle (so each center is still the
   dominating vertex of its own cycle and the local winner is unchanged), but we
   compress the per-bit OFFSET so that the dominating priority VALUE a back edge
   closes is the same parity band for every bit.  Concretely: give every
   CycleCenter the SAME even priority P (chosen > all within-cycle priorities and
   < the final-sink band), and shift the within-cycle node priorities to a shared
   low band so bit i's cycle is still dominated by its own center P.

   Correctness is checked empirically against `-global recursive` for each n. *)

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

	(* Shared collapsed cycle-center priority.  ALL bit cycle centers get the SAME
	   even priority C = 4n+6.  It is even (so "stay in the cycle" is still an Even
	   win for every bit) and strictly greater than every cycle-node priority
	   4*i+3 (i<n, max 4n-1) so each center still dominates its own returning core.
	   Crucially we leave ALL OTHER per-bit ladders (DecLane, CycleLeaver,
	   UpperSelector, CycleAccess, CycleSelector, bad-entry) at their ORIGINAL
	   distinct, i-increasing values, so the counter's carry/valuation semantics are
	   preserved -- the game stays a genuine 2^n counter.  Only the returning-core
	   DOMINATING priority is collapsed, which is exactly what region key e reads. *)
	let shared_center = 4 * n + 6 in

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
		(* CycleNode priorities kept at the ORIGINAL 4*i+3 (odd, below shared_center),
		   so each bit's returning core is still dominated by its even center. *)
		add (CycleNode (i,1)) (4 * i + 3) plr_Even ( ([StartEven; CycleNode (i,0)] @ (mkli (3 * i + 3) (fun j -> DecLaneEven j)) @ [BitSelector]));
		add (CycleNode (i,0)) (4 * i + 3) plr_Even ( ([StartEven; (if n = 1 then CycleCenter i else if i = n-1 then CycleNodeCho(i,n-2) else CycleNodeCho (i,n-1))] @
		                                       (mkli (3 * i + 3) (fun j -> DecLaneEven j)) @ [BitSelector]));
		(* COLLAPSED: every cycle center gets the same dominating priority. *)
		add (CycleCenter i) shared_center plr_Odd [CycleNode (i,1); CycleLeaver i];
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
        ident = "keyeadversary";
        description = "Collapsed-priority Friedmann counter: adversary for region key e (dominating-priority)";
        parity_game = Some generator_game_func;
        generalized_mdp = None;
    }
