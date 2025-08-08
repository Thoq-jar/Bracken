(* ................................
    typechecker.ml

    Static type checker for bracken language
   ................................
*)

open Parser.Ast

exception TypeError of string

(* type environment for variables & functions *)
module StrMap = Map.Make(String)

type type_env = {
  vars : typ StrMap.t;
  funcs : (typ list * typ) StrMap.t;
}

let empty_env = { vars = StrMap.empty; funcs = StrMap.empty }

let add_var env name typ = { env with vars = StrMap.add name typ env.vars }

let add_func env name params return_type = 
  let param_types = List.map snd params in
  { env with funcs = StrMap.add name (param_types, return_type) env.funcs }

let lookup_var env name =
  try StrMap.find name env.vars
  with Not_found -> raise (TypeError ("Variable '" ^ name ^ "' not found"))

let lookup_func env name =
  try StrMap.find name env.funcs
  with Not_found -> raise (TypeError ("Function '" ^ name ^ "' not found"))

let rec check_expr env = function
  | IntLit _ -> TInt
  | StringLit _ -> TString
  | Var name -> lookup_var env name
  | BinOp (left, op, right) ->
      let left_type = check_expr env left in
      let right_type = check_expr env right in
      (match op with
       | Add | Sub | Mul | Div ->
           if left_type = TInt && right_type = TInt then TInt
           else raise (TypeError "Arithmetic operations require int operands")
       | Equal ->
           if left_type = right_type then TInt  (* return int for boolean result *)
           else raise (TypeError "Equality comparison requires same types"))
  | Call (name, args) ->
      let (param_types, return_type) = lookup_func env name in
      let arg_types = List.map (check_expr env) args in
      if List.length param_types = List.length arg_types then (
        List.iter2 (fun expected actual ->
          if expected <> actual then
            raise (TypeError ("Function '" ^ name ^ "' expects " ^ 
                            string_of_type expected ^ " but got " ^ string_of_type actual)))
          param_types arg_types;
        return_type
      )
      else
        raise (TypeError ("Function '" ^ name ^ "' expects " ^ 
                        string_of_int (List.length param_types) ^ 
                        " arguments but got " ^ string_of_int (List.length arg_types)))

and string_of_type = function
  | TInt -> "int"
  | TString -> "string"
  | TVoid -> "void"
  | TCustom s -> s

let rec check_stmt env expected_return = function
  | Expr e -> 
      let _ = check_expr env e in
      env
  | Return e ->
      let expr_type = check_expr env e in
      if expr_type <> expected_return then
        raise (TypeError ("Expected return type " ^ string_of_type expected_return ^ 
                        " but got " ^ string_of_type expr_type))
      else env
  | VarDecl (name, decl_type, init) ->
      (match init with
       | Some e ->
           let expr_type = check_expr env e in
           if expr_type <> decl_type then
             raise (TypeError ("Variable '" ^ name ^ "' declared as " ^ 
                             string_of_type decl_type ^ " but initialized with " ^ 
                             string_of_type expr_type))
           else add_var env name decl_type
       | None -> add_var env name decl_type)
  | Print e ->
      let _ = check_expr env e in
      env
  | Block stmts ->
      List.fold_left (fun acc_env stmt -> check_stmt acc_env expected_return stmt) env stmts

let check_func env func =
  let param_env = List.fold_left (fun acc_env (name, typ) -> 
    add_var acc_env name typ) env func.params in
  
  let _ = List.fold_left (fun acc_env stmt -> 
    check_stmt acc_env func.return_type stmt) param_env func.body in
  
  add_func env func.name func.params func.return_type

let check_program (funcs, stmts) =
  try
    let final_env = List.fold_left check_func empty_env funcs in
    
    let _ = List.fold_left (fun acc_env stmt -> 
      check_stmt acc_env TVoid stmt) final_env stmts in
    true
  with
  | TypeError msg -> 
      print_endline ("Type error: " ^ msg);
      false
