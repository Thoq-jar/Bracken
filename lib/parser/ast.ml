(* ................................
    ast.ml

    The abstract syntax tree
   ................................
*)

type typ =
  | TInt
  | TString
  | TVoid
  | TCustom of string  (* for named types *)

type expr =
  | IntLit of int
  | StringLit of string
  | Var of string
  | BinOp of expr * binop * expr
  | Call of string * expr list

and binop = Add | Sub | Mul | Div | Equal

type stmt =
  | Expr of expr
  | Return of expr
  | VarDecl of string * typ * expr option
  | Print of expr
  | Block of stmt list

type func_decl = {
  name : string;
  params : (string * typ) list;
  return_type : typ;
  body : stmt list;
}

type program = func_decl list * stmt list
