open Tcsset ;;
open Mucalculus ;;
  
let rec range i j = if j >= i then i :: (range (i+1) j) else []

let rec insert x = function []    -> [x]
                          | y::ys -> if x=y then y::ys else y::(insert x ys)

let storeys = ref 0

(* fair means that any new request will be added to the end of the list (FIFO),
   whereas unfair means that it will be added to the beginning (LIFO) *)
let fair = ref true

		
module ElevatorProblem = 
  struct
    type state = { position: int;
                   dooropen: bool;
                   requests: int list }
			   
    type proposition = IsAt of int
		     | IsPressed of int

    let show_proposition = function IsAt(i) -> "at_" ^ string_of_int i
				  | IsPressed(i) -> "pressed_" ^ string_of_int i
									       
    type action = Step
    let actions _ = [ Step ]
    let show_action = function Step -> "*"
					 
    let successors el _ = 
      (* any button could be pressed or no requests could come in *)
      let els = el::(List.map (fun i -> { position = el.position; 
					  dooropen = el.dooropen; 
					  requests = if !fair 
                                                     then insert i el.requests
                                                     else i::(List.filter (fun j -> j<>i) el.requests)}) 
			      (range 0 (!storeys-1)))
      in
      
      (* for each possibility decide in which direction to go *)
      TreeSet.remove_list_dups (List.map (fun el -> if el.requests <> [] && not el.dooropen then
						      begin
							let r = List.hd el.requests in
							let delta = compare r el.position in
							let newposition = el.position + delta in
							{ position = newposition;
							  dooropen = (newposition=r);
							  requests = if newposition=r then List.tl el.requests else el.requests }
						      end
						    else
						      { position = el.position;
							dooropen = false;
							requests = el.requests })
					 els)

    let initstate _ = {position = 0; dooropen = false; requests = []}


    let show_state el = "[" ^ (String.make el.position '.') ^ (if el.dooropen then "O" else "X") ^ 
			  (String.make (!storeys - el.position - 1) '.') ^ "] " ^
			    String.concat "," (List.map string_of_int el.requests)

    let labels el = function IsAt(i)      -> el.position = i
			   | IsPressed(i) -> List.mem i el.requests 		   

    (* 
     CTL* formula:    A(GF isPressed(i) -> GF isAt(i)) == -E(GF isPressed(i) /\ FG -isAT(i))
     in mu-calculus:  nu X.mu Y.nu Z.[]X /\ (isAt(i) \/ ([]Z /\ (-isPressed(i) \/ []Y)))  
     *)

    let property _ = Nu("X", Mu("Y", Nu("Z", Conj[ Box(None,Var("X"));
  					           Disj[ Prop(IsAt(!storeys - 1));
							 Conj[ Box(None,Var("Z"));
						               Disj[ Neg(Prop(IsPressed(!storeys - 1))); 
								     Box(None,Var("Y"))] ] ] ])))


		     
  end;;

module EVGame = Make(ElevatorProblem);;
		   

let elevator_verification_func arguments = 

  let show_help _ =
    print_string (Info.get_title "Elevator Verification Game Generator");
    print_string ("Usage: elevatorverificationgame [-u] n \n\n" ^
		  "       where n = Number of storeys that the elevator serves (>= 1)\n" ^
                  "             the optional argument -u causes the elevator to be unfair " ^
                  "(and thus not have the desired property\n\n")
  in
  if (Array.length arguments > 2 || Array.length arguments < 1) then (show_help (); raise Generatorregistry.Invalid_arguments);

  (try
    if arguments.(0) = "-u" then
      begin
        fair := false;
        storeys := int_of_string arguments.(1)
      end
    else
      storeys := int_of_string arguments.(0)
  with _ -> (show_help (); raise Generatorregistry.Invalid_arguments));

  EVGame.build ()


let register _ = Generatorregistry.register_generator elevator_verification_func "elevatorvergm" "Elevator Verification Game";;

















