(* ................................
    parser.ml

    Parsers the program and generates
    an abstract syntax tree of it
   ................................
*)

open Ast
open Lexer.Token
module Ast = Ast

type parser_state = {
  tokens : token array;
  mutable pos : int;
}

let current_token st =
  if st.pos >= Array.length st.tokens then EOF else st.tokens.(st.pos)

let advance st =
  if st.pos < Array.length st.tokens then st.pos <- st.pos + 1

let expect st expected =
  if current_token st = expected then advance st
  else failwith ("Expected different token")

let match_token st tok =
  if current_token st = tok then (advance st; true)
  else false

let parse_type st =
  match current_token st with
  | Identifier "int" -> advance st; Ast.TInt
  | Identifier "string" -> advance st; Ast.TString
  | Identifier s -> advance st; Ast.TCustom s
  | _ -> failwith "Expected type"

let rec parse_primary st =
  match current_token st with
  | IntLit n -> advance st; Ast.IntLit n
  | StringLit s -> advance st; Ast.StringLit s
  | LParen ->
    advance st;
    let e = parse_expr st in
    expect st RParen;
    e
  | Identifier name ->
    advance st;
    if match_token st LParen then
      let rec parse_args acc =
        if current_token st = RParen then List.rev acc
        else
          let e = parse_expr st in
          if match_token st Comma then parse_args (e::acc)
          else
            if current_token st <> RParen then failwith "Expected ',' or ')'"
            else List.rev (e::acc)
      in
      let args = parse_args [] in
      expect st RParen;
      Ast.Call (name, args)
    else Ast.Var name
  | _ -> failwith "Expected primary expression"

(* Parse multiplication and division (higher precedence) *)
and parse_term st =
  let rec loop left =
    match current_token st with
    | Star -> advance st; let right = parse_primary st in loop (Ast.BinOp(left, Ast.Mul, right))
    | Slash -> advance st; let right = parse_primary st in loop (Ast.BinOp(left, Ast.Div, right))
    | _ -> left
  in
  let left = parse_primary st in
  loop left

(* Parse addition and subtraction (lower precedence) *)
and parse_expr st =
  let rec loop left =
    match current_token st with
    | Plus -> advance st; let right = parse_term st in loop (Ast.BinOp(left, Ast.Add, right))
    | Minus -> advance st; let right = parse_term st in loop (Ast.BinOp(left, Ast.Sub, right))
    | Equal -> advance st; let right = parse_term st in loop (Ast.BinOp(left, Ast.Equal, right))
    | _ -> left
  in
  let left = parse_term st in
  loop left

let rec parse_stmt st =
  match current_token st with
  | Return -> advance st; 
      let e = parse_expr st in
      expect st Semicolon;
      Ast.Return e
  | Print -> advance st;
      let e = parse_expr st in
      expect st Semicolon;
      Ast.Print e
  | Identifier name ->
      (* Could be var decl, assignment, or expr *)
      advance st;
      if current_token st = Colon then (
        (* Variable declaration: name : type = expr; *)
        advance st;
        let t = parse_type st in
        let init =
          if current_token st = Equal then (
            advance st;
            Some (parse_expr st)
          ) else None
        in
        expect st Semicolon;
        Ast.VarDecl(name, t, init)
      ) else if current_token st = Equal then (
        (* Assignment: name = expr; *)
        advance st;
        let e = parse_expr st in
        expect st Semicolon;
        (* Note: Assignment should be added to AST, for now treat as expression *)
        Ast.Expr (Ast.BinOp(Ast.Var name, Ast.Equal, e))
      ) else (
        (* Expression statement: just an expression *)
        (* Put back the identifier and parse as expression *)
        st.pos <- st.pos - 1;
        let e = parse_expr st in
        expect st Semicolon;
        Ast.Expr e
      )
  | LBrace ->
      advance st;
      let stmts = ref [] in
      while current_token st <> RBrace do
        stmts := parse_stmt st :: !stmts
      done;
      expect st RBrace;
      Ast.Block (List.rev !stmts)
  | _ -> failwith "Unknown statement"

let parse_param st =
  match current_token st with
  | Identifier name ->
      advance st;
      expect st Colon;
      let t = parse_type st in
      (name, t)
  | _ -> failwith "Expected parameter name"

let parse_params st =
  expect st LParen;
  let params = ref [] in
  (if current_token st <> RParen then
    let rec loop () =
      params := parse_param st :: !params;
      if match_token st Comma then loop () else ()
    in
    loop ());
  expect st RParen;
  List.rev !params

let parse_func st =
  expect st Def;
  let name =
    match current_token st with
    | Identifier s -> advance st; s
    | _ -> failwith "Expected function name"
  in
  let params = parse_params st in
  expect st Arrow;
  let return_type = parse_type st in
  let body =
    match current_token st with
    | LBrace -> parse_stmt st
    | _ -> failwith "Expected function body"
  in
  match body with
  | Block stmts -> { name; params; return_type; body = stmts }
  | _ -> failwith "Function body must be block"

(* Parse a complete program: functions followed by statements *)
let parse_program tokens =
  let st = { tokens = Array.of_list tokens; pos = 0 } in
  let funcs = ref [] in
  (* Parse all function definitions first *)
  while current_token st = Def do
    funcs := parse_func st :: !funcs
  done;
  (* Parse remaining statements *)
  let stmts = ref [] in
  while current_token st <> EOF do
    stmts := parse_stmt st :: !stmts
  done;
  (List.rev !funcs, List.rev !stmts)
