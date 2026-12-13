open Pgsolver
open Basics ;;
open Tcsargs;;
open Arg ;;
open Paritygame ;;
open Generators ;;

module CommandLine =
struct
  type generator = NoGenerator
                 | YesGenerator of string * (string array -> paritygame)
  let generator = ref NoGenerator

  let set_verbosity i = if i >=0 && i <= 3 then verbosity := i

  let genlist = fold_generators (fun _ ident _ t -> t ^ " " ^ ident) ""
  let genargs = ref []

  let seed = ref None

  let speclist =  [(["--seed"], Int(fun i -> seed := Some i),
                      "<n>\n     initialise the random number generator with <n>, for reproducible runs of random generators and randomised solvers");
                      (["-v"], Int(set_verbosity),
                      "<level>\n     sets the verbosity level, valid arguments are 0 (quiet), 1 (default), 2 (verbose) and 3 (very verbose)");
                    (["--generator"; "-gen"], 
                      String (fun s -> let (gen, ident) = find_generator s in generator := YesGenerator (ident, gen)),
                     "<generator> use generator, valid ones are" ^ genlist);
                    (["--args"; "-x"],
                      String (fun s -> List.iter (fun a -> if a <> "" then genargs := a :: !genargs) (String.split_on_char ' ' s)),
                     "\"<args>\"\n     arguments for the generator, also those that start with '-', e.g. -gen elevatorvergm -x \"-u 5\"") ]

  let header = Info.get_title "Parity Game Generator"
end ;;

open CommandLine ;;

let _ =
  SimpleArgs.parsedef speclist (fun a -> genargs := a :: !genargs) (header ^ "Usage:
    pgsolver-generator --generator <generator family> <args>\n" ^
                                              "Generates parity games to STDOUT.\n");
  (match !seed with Some i -> Random.init i | None -> Random.self_init ());
  let genargs = List.rev !genargs in

  let game =
  match !generator with
  | NoGenerator ->
      failwith "Error: You must specify --generator <generator> <args>."
  | YesGenerator (_, gen) ->
      (try gen (Array.of_list (genargs))
       with Generatorregistry.Invalid_arguments -> exit 1)
  in

  flush stdout;
	Paritygame.print_game game;
