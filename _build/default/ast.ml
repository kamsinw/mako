(** Abstract syntax tree for the interpreter *)

type binop =
  | Add
  | Sub
  | Mul
  | Div
  | Lt
  | Le
  | Gt
  | Ge
  | Eq

type expr =
  | Int of int
  | Bool of bool
  | Var of string
  | Let of string * expr * expr
  | LetRec of string * string * expr * expr
  | If of expr * expr * expr
  | Fun of string * expr
  | App of expr * expr
  | BinOp of binop * expr * expr
  | Seq of expr * expr
  | Tuple of expr list

