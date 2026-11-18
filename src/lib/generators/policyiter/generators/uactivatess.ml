open Arg ;;
open Tcsargs;;
open Tcsbasedata;;
open Paritygame;;
open Stratimprgenerators;;

(* uactivatess : Codex's 12-vertex "U activates S" fixture (from codex_1794433012 /
   fixed_core_replay_probe.py --example).  Used to verify the cross-phase fixed-scope
   boundary-witness logger: solving the core U must unsettle the PREVIOUSLY solved
   scope S={r,t} (a boundary gain at target a, leading coordinate H=18) -- an
   activation event that happens INSIDE U's confined solve, which an endpoint-only
   logger would miss.  The integer argument is ignored (single fixture).

   Graph (vertex: priority, owner -> successors):
     AUX  0 P0 -> BOT
     BOT  1 P1 -> AUX
     r    2 P0 -> t,a,BOT
     t    4 P1 -> r,v,TOP
     a    6 P1 -> u,TOP
     u   10 P0 -> q,BOT
     q   12 P1 -> u,H,TOP
     v   14 P0 -> s,BOT
     s   16 P1 -> v,J,TOP
     H   18 P0 -> BOT
     J   22 P0 -> BOT
     TOP 24 P0 -> BOT
   S=(r,4) support {r,t}; U=(u,12) support {u,q}; V=(v,16) support {v,s}. *)

type gamenode = AUX | BOT | R | T | A | U | Q | V | S | H | J | TOP

let symb_to_str = function
    AUX -> "AUX" | BOT -> "BOT" | R -> "r" | T -> "t" | A -> "a" | U -> "u"
  | Q -> "q" | V -> "v" | S -> "s" | H -> "H" | J -> "J" | TOP -> "TOP"

let generator_game_func _arguments =
	let pg = SymbolicParityGame.create_new BOT in
	let add sy pr pl li = SymbolicParityGame.add_node pg sy pr pl (Array.of_list li) (Some (symb_to_str sy)) in
	add AUX 0  plr_Even [BOT];
	add BOT 1  plr_Odd  [AUX];
	add R   2  plr_Even [T; A; BOT];
	add T   4  plr_Odd  [R; V; TOP];
	add A   6  plr_Odd  [U; TOP];
	add U   10 plr_Even [Q; BOT];
	add Q   12 plr_Odd  [U; H; TOP];
	add V   14 plr_Even [S; BOT];
	add S   16 plr_Odd  [V; J; TOP];
	add H   18 plr_Even [BOT];
	add J   22 plr_Even [BOT];
	add TOP 24 plr_Even [BOT];
	SymbolicParityGame.to_paritygame pg;;

let register _ =
    register_strat_impr_gen {
        ident = "uactivatess";
        description = "Codex 12-vertex U-activates-S fixture (cross-phase witness test)";
        parity_game = Some generator_game_func;
        generalized_mdp = None;
    }
