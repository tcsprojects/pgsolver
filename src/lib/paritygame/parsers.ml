open Paritygame;;

(* A hand-written reader for the PGSolver game format. It accepts the same
   language as the ocamlyacc parser in tcs-lib (Tcsgameparser):

     [parity N ;] [start N ;] { id prio owner succ{,succ} ["desc"] ; } EOF

   with spaces, tabs and newlines between tokens. Nodes are collected into
   arrays and the game is built in bulk with pg_init, so that all successor
   and predecessor sets are sorted arrays. Errors raise
   Tcsgameparser.GameParserException (message, line, column), like the
   ocamlyacc parser. *)

let read_all in_channel =
  let buf = Buffer.create 65536 in
  let chunk = Bytes.create 65536 in
  let rec loop () =
    let k = input in_channel chunk 0 65536 in
    if k > 0 then (Buffer.add_subbytes buf chunk 0 k; loop ())
  in
  loop ();
  Buffer.contents buf

let parse_init_parity_game in_channel =
  let s = read_all in_channel in
  let len = String.length s in
  let pos = ref 0 in
  (* line and column of the current position, only computed for errors *)
  let error msg =
    let line = ref 0 and line_start = ref 0 in
    for i = 0 to min !pos len - 1 do
      if String.unsafe_get s i = '\n' then (incr line; line_start := i + 1)
    done;
    raise (Tcsgameparser.GameParserException (msg, !line, !pos - !line_start)) in
  (* the hot loops work on a local copy of the position *)
  let skip_ws () =
    let p = ref !pos in
    while !p < len &&
          (match String.unsafe_get s !p with ' ' | '\t' | '\r' | '\n' -> true | _ -> false) do
      incr p
    done;
    pos := !p
  in
  let is_digit c = c >= '0' && c <= '9' in
  (* next non-blank character, or '\000' at the end of the input *)
  let peek () = skip_ws (); if !pos < len then String.unsafe_get s !pos else '\000' in
  let read_int () =
    skip_ws ();
    if !pos >= len || not (is_digit (String.unsafe_get s !pos)) then error "Parse error.";
    let v = ref 0 in
    let p = ref !pos in
    while !p < len && is_digit (String.unsafe_get s !p) do
      let d = Char.code (String.unsafe_get s !p) - 48 in
      if !v > (max_int - d) / 10 then (pos := !p; error "Invalid Argument: int_of_string");
      v := !v * 10 + d;
      incr p
    done;
    pos := !p;
    !v
  in
  let expect c = if Char.equal (peek ()) c then incr pos else error "Parse error." in
  let keyword w =
    (* a keyword is only recognised if the input continues with it *)
    skip_ws ();
    let k = String.length w in
    if !pos + k <= len && String.sub s !pos k = w then (pos := !pos + k; true) else false
  in

  (* growable per-node arrays, indexed by node id *)
  let cap = ref 1024 in
  let prio = ref (Array.make !cap (-1)) in
  let owner = ref (Array.make !cap plr_undef) in
  let succs = ref (Array.make !cap [||]) in
  let desc = ref (Array.make !cap None) in
  let defined = ref (Array.make !cap false) in
  let max_node = ref (-1) in
  let grow v =
    if v >= !cap then begin
      let c = max (v + 1) (2 * !cap) in
      let ext a d = let b = Array.make c d in Array.blit a 0 b 0 !cap; b in
      prio := ext !prio (-1); owner := ext !owner plr_undef; succs := ext !succs [||];
      desc := ext !desc None; defined := ext !defined false;
      cap := c
    end
  in
  let init_value = ref 0 in
  (* successors of the current node *)
  let wbuf = ref (Array.make 64 0) in
  let wlen = ref 0 in
  let push_succ w =
    if !wlen >= Array.length !wbuf then begin
      let b = Array.make (2 * !wlen) 0 in
      Array.blit !wbuf 0 b 0 !wlen;
      wbuf := b
    end;
    !wbuf.(!wlen) <- w;
    incr wlen
  in

  if keyword "parity" then begin
    let n = read_int () in
    expect ';';
    if n > 0 then (grow (n - 1); max_node := max !max_node (n - 1));
    if keyword "start" then (init_value := read_int (); expect ';')
  end;
  while !pos < len && (skip_ws (); !pos < len) do
    let v = read_int () in
    let pr = read_int () in
    let pl = read_int () in
    if pl > 1 then error ("Unknown Player: " ^ string_of_int pl);
    wlen := 0;
    push_succ (read_int ());
    while Char.equal (peek ()) ',' do
      incr pos;
      push_succ (read_int ())
    done;
    let d =
      if Char.equal (peek ()) '"' then begin
        incr pos;
        let st = !pos in
        let p = ref st in
        while !p < len && String.unsafe_get s !p <> '"' && String.unsafe_get s !p <> '\n' do incr p done;
        pos := !p;
        if !pos >= len || s.[!pos] <> '"' then error "Parse error.";
        let d = String.sub s st (!pos - st) in
        incr pos;
        if d = "" then None else Some d
      end else None
    in
    expect ';';
    grow v;
    (* as before: the first definition of a node wins *)
    if not !defined.(v) then begin
      !defined.(v) <- true;
      !prio.(v) <- pr;
      !owner.(v) <- (if pl = 0 then plr_Even else plr_Odd);
      !succs.(v) <- Array.sub !wbuf 0 !wlen;
      !desc.(v) <- d
    end;
    if v > !max_node then max_node := v
  done;
  let n = !max_node + 1 in
  let prio = !prio and owner = !owner and succs = !succs and desc = !desc in
  let game = pg_init_arrays n (fun v -> (prio.(v), owner.(v), succs.(v), desc.(v))) in
  (!init_value, game)

let parse_parity_game in_channel = snd (parse_init_parity_game in_channel)
     
let parse_solution in_channel =
	let (sol, str) = Tcsgameparser.parse_explicit_parity_solution in_channel in
	(Array.map (fun pl -> if pl = 0 then plr_Even else plr_Odd) sol, str)
