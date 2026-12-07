open Paritygame;;

(* raised by a generator when its arguments are invalid, after it has printed
   its usage; the applications catch it and exit with status 1 *)
exception Invalid_arguments

val register_generator: (string array -> paritygame) -> string -> string -> unit

val mem_generator: string -> bool

val find_generator: string -> (string array -> paritygame) * string

val enum_generators: ((string array -> paritygame) -> string -> string -> unit) -> unit

val fold_generators: ((string array -> paritygame) -> string -> string -> 'a -> 'a) -> 'a -> 'a
