(* ................................
    codegen.ml

    Python code generator for bracken language
   ................................
*)

open Parser.Ast

let rec codegen_expr = function
  | IntLit n -> string_of_int n
  | StringLit s -> "\"" ^ s ^ "\""
  | Var name -> name
  | BinOp (left, op, right) ->
      let left_code = codegen_expr left in
      let right_code = codegen_expr right in
      let op_str = match op with
        | Add -> "+"
        | Sub -> "-" 
        | Mul -> "*"
        | Div -> "/"
        | Equal -> "=="
      in
      "(" ^ left_code ^ " " ^ op_str ^ " " ^ right_code ^ ")"
  | Call (name, args) ->
      let args_code = String.concat ", " (List.map codegen_expr args) in
      name ^ "(" ^ args_code ^ ")"

let rec codegen_stmt indent = function
  | Expr e -> 
      indent ^ codegen_expr e
  | Return e ->
      indent ^ "return " ^ codegen_expr e
  | VarDecl (name, _typ, init) ->
      (match init with
       | Some e -> indent ^ name ^ " = " ^ codegen_expr e
       | None -> indent ^ name ^ " = None")
  | Print e ->
      indent ^ "print(" ^ codegen_expr e ^ ")"
  | Block stmts ->
      String.concat "\n" (List.map (codegen_stmt indent) stmts)

let codegen_func func =
  let params_str = String.concat ", " (List.map fst func.params) in
  let func_header = "def " ^ func.name ^ "(" ^ params_str ^ "):" in
  let body_code = String.concat "\n" (List.map (codegen_stmt "    ") func.body) in
  func_header ^ "\n" ^ body_code

let codegen_program (funcs, stmts) =
  let func_codes = List.map codegen_func funcs in
  let stmt_codes = List.map (codegen_stmt "") stmts in
  let all_code = func_codes @ [""] @ stmt_codes in
  String.concat "\n\n" (List.filter (fun s -> s <> "") all_code)
