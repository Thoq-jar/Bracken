open Bracken
open Bracken.Parser

(* ANSI colors *)
let purple = "\027[35m"
let dim = "\027[90m"
let reset = "\027[0m"

let print_step label =
  Printf.printf "%s▶ %s%s\n" purple label reset

let print_substep label =
  Printf.printf "  %s├─ %s%s\n" dim label reset

let usage () =
  print_endline (purple ^ "Usage: bracken build myfile.bk" ^ reset);
  exit 1

let build filename =
  print_step ("Building " ^ filename ^ "...");
  let chan = open_in filename in
  let file_len = in_channel_length chan in
  let src = really_input_string chan file_len in
  close_in chan;

  print_substep "Converting source";
  let tokens = Lexer.tokenize src in

  print_substep "Validating the source";
  try
    let program = parse_program tokens in

    print_substep "Checking validity of types";
    if Bracken.Typechecker.check_program program then (
      print_substep "Generating python";

      let python_code = Bracken.Codegen.codegen_program program in
      let output_filename = (Filename.chop_extension filename) ^ ".py" in
      let out_chan = open_out output_filename in

      output_string out_chan python_code;
      close_out out_chan;

      print_step ("Output: " ^ output_filename);
      exit 0
    ) else (
      print_step "Type checking failed!";
      exit 1
    )
  with
  | Failure msg ->
      Printf.printf "%sParse error: %s%s\n" purple msg reset;
      exit 1
  | e ->
      Printf.printf "%sGeneric Error: %s%s\n" purple (Printexc.to_string e) reset;
      exit 1

let () =
  let args = Sys.argv in
  if Array.length args < 3 then
    usage ()
  else
    let command = args.(1) in
    let filename = args.(2) in
    match command with
    | "build" ->
        build filename
    | _ -> usage ()
