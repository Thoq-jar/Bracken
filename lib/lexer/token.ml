(* ................................
    tokens.ml

    The definitions for tokens in Bracken
   ................................
*)

type token =
  (* keywords *)
  | Def
  | Return
  | Print

  (* symbols *)
  | LBrace      (* { *)
  | RBrace      (* } *)
  | LParen      (* ( *)
  | RParen      (* ) *)
  | Colon       (* : *)
  | Arrow       (* -> *)
  | Comma       (* , *)
  | Semicolon   (* ; *)
  | Plus        (* + *)
  | Minus       (* - *)
  | Star        (* * *)
  | Slash       (* / *)
  | Equal       (* = *)

  (* literals & identifiers *)
  | Identifier of string
  | IntLit of int
  | StringLit of string

  (* special *)
  | EOF
