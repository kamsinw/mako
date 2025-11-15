(** Pretty printer for expressions and values *)

open Ast
open Env

(** Convert a binary operator to string *)
let binop_to_string = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | Eq -> "=="

(** Pretty print an expression with minimal parentheses *)
let rec pp_expr (e : expr) : string =
  match e with
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | Var x -> x
  | Let (x, e1, e2) ->
      "let " ^ x ^ " = " ^ pp_expr e1 ^ " in " ^ pp_expr e2
  | LetRec (f, x, e1, e2) ->
      "let rec " ^ f ^ " " ^ x ^ " = " ^ pp_expr e1 ^ " in " ^ pp_expr e2
  | If (e1, e2, e3) ->
      "if " ^ pp_expr e1 ^ " then " ^ pp_expr e2 ^ " else " ^ pp_expr e3
  | Fun (x, body) -> "fun " ^ x ^ " -> " ^ pp_expr body
  | App (e1, e2) ->
      let s1 = match e1 with
        | Var _ | Int _ | Bool _ | App _ -> pp_expr e1
        | _ -> "(" ^ pp_expr e1 ^ ")"
      in
      let s2 = match e2 with
        | Var _ | Int _ | Bool _ -> pp_expr e2
        | _ -> "(" ^ pp_expr e2 ^ ")"
      in
      s1 ^ " " ^ s2
  | BinOp (op, e1, e2) ->
      let s1 = match e1 with
        | BinOp _ -> "(" ^ pp_expr e1 ^ ")"
        | _ -> pp_expr e1
      in
      let s2 = match e2 with
        | BinOp _ -> "(" ^ pp_expr e2 ^ ")"
        | _ -> pp_expr e2
      in
      s1 ^ " " ^ binop_to_string op ^ " " ^ s2
  | Seq (e1, e2) -> pp_expr e1 ^ "; " ^ pp_expr e2
  | Tuple es ->
      "(" ^ String.concat ", " (List.map pp_expr es) ^ ")"

(** Pretty print a value *)
let rec pp_value (v : value) : string =
  match v with
  | VInt n -> string_of_int n
  | VBool b -> string_of_bool b
  | VClosure (x, _, _) -> "<fun " ^ x ^ " -> ...>"
  | VTuple vs ->
      "(" ^ String.concat ", " (List.map pp_value vs) ^ ")"

