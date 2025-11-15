(** Environment and runtime values *)

open Ast

type value =
  | VInt of int
  | VBool of bool
  | VClosure of string * expr * env
  | VTuple of value list

and env = (string * value) list

(** Look up a variable in the environment *)
let lookup (x : string) (e : env) : value =
  let rec aux = function
    | [] -> raise (Failure ("Unbound variable: " ^ x))
    | (y, v) :: rest -> if x = y then v else aux rest
  in
  aux e

(** Extend environment with a new binding *)
let extend (x : string) (v : value) (e : env) : env =
  (x, v) :: e

(** Extend environment recursively for let rec *)
let extend_rec (f : string) (x : string) (body : expr) (e : env) : env =
  let rec closure_env = (f, VClosure (x, body, closure_env)) :: e in
  closure_env

(** Empty environment *)
let empty : env = []

