(* ................................
    lexer.ml

    Tokenizes the program
   ................................
*)

open Token
module Token = Token

let keyword_or_ident s =
  match s with
  | "def" -> Def
  | "return" -> Return
  | "print" -> Print
  | _ -> Identifier s

let tokenize (src : string) : token list =
  let len = String.length src in
  let i = ref 0 in
  let eof () = !i >= len in
  let peek () = if eof () then '\000' else String.get src !i in
  let advance () = let c = peek () in incr i; c in

  let skip_whitespace () =
    while not (eof ()) && (peek () = ' ' || peek () = '\n' || peek () = '\t') do
      ignore (advance ())
    done
  in

  let read_ident () =
    let buf = Buffer.create 16 in
    while not (eof ()) &&
          (Char.code (peek ()) >= Char.code 'a' && Char.code (peek ()) <= Char.code 'z'
          || Char.code (peek ()) >= Char.code 'A' && Char.code (peek ()) <= Char.code 'Z'
          || Char.code (peek ()) >= Char.code '0' && Char.code (peek ()) <= Char.code '9'
          || peek () = '_') do
      Buffer.add_char buf (advance ())
    done;
    keyword_or_ident (Buffer.contents buf)
  in

  let read_number () =
    let buf = Buffer.create 16 in
    while not (eof ()) && Char.code (peek ()) >= Char.code '0' && Char.code (peek ()) <= Char.code '9' do
      Buffer.add_char buf (advance ())
    done;
    IntLit (int_of_string (Buffer.contents buf))
  in

  let read_string () =
    ignore (advance ());
    let buf = Buffer.create 16 in
    while not (eof ()) && peek () <> '"' do
      Buffer.add_char buf (advance ())
    done;
    ignore (advance ());
    StringLit (Buffer.contents buf)
  in

  let tokens = ref [] in

  while not (eof ()) do
    skip_whitespace ();
    if eof () then () else
    match peek () with
    | '{' -> ignore (advance ()); tokens := LBrace :: !tokens
    | '}' -> ignore (advance ()); tokens := RBrace :: !tokens
    | '(' -> ignore (advance ()); tokens := LParen :: !tokens
    | ')' -> ignore (advance ()); tokens := RParen :: !tokens
    | ',' -> ignore (advance ()); tokens := Comma :: !tokens
    | ':' -> ignore (advance ()); tokens := Colon :: !tokens
    | ';' -> ignore (advance ()); tokens := Semicolon :: !tokens
    | '+' -> ignore (advance ()); tokens := Plus :: !tokens
    | '-' ->
        ignore (advance ());
        if peek () = '>' then (ignore (advance ()); tokens := Arrow :: !tokens)
        else tokens := Minus :: !tokens
    | '*' -> ignore (advance ()); tokens := Star :: !tokens
    | '/' -> ignore (advance ()); tokens := Slash :: !tokens
    | '=' -> ignore (advance ()); tokens := Equal :: !tokens
    | '"' -> tokens := read_string () :: !tokens
    | c when Char.code c >= Char.code '0' && Char.code c <= Char.code '9' ->
        tokens := read_number () :: !tokens
    | c when
        (Char.code c >= Char.code 'a' && Char.code c <= Char.code 'z')
        || (Char.code c >= Char.code 'A' && Char.code c <= Char.code 'Z')
        || c = '_' ->
        tokens := read_ident () :: !tokens
    | c ->
        failwith (Printf.sprintf "Unexpected character: %c" c)
  done;

  List.rev (EOF :: !tokens)
