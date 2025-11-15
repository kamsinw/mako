(** Evaluator with call-by-value semantics *)

open Ast
open Env

exception RuntimeError of string

(** Evaluate a binary operation *)
let eval_binop (op : binop) (v1 : value) (v2 : value) : value =
  match op, v1, v2 with
  | Add, VInt n1, VInt n2 -> VInt (n1 + n2)
  | Sub, VInt n1, VInt n2 -> VInt (n1 - n2)
  | Mul, VInt n1, VInt n2 -> VInt (n1 * n2)
  | Div, VInt n1, VInt n2 ->
      if n2 = 0 then raise (RuntimeError "Division by zero")
      else VInt (n1 / n2)
  | Lt, VInt n1, VInt n2 -> VBool (n1 < n2)
  | Le, VInt n1, VInt n2 -> VBool (n1 <= n2)
  | Gt, VInt n1, VInt n2 -> VBool (n1 > n2)
  | Ge, VInt n1, VInt n2 -> VBool (n1 >= n2)
  | Eq, VInt n1, VInt n2 -> VBool (n1 = n2)
  | Eq, VBool b1, VBool b2 -> VBool (b1 = b2)
  | _, _, _ -> raise (RuntimeError "Type error in binary operation")

(** Evaluate an expression in an environment *)
let rec eval (e : expr) (env : env) : value =
  match e with
  | Int n -> VInt n
  | Bool b -> VBool b
  | Var x -> lookup x env
  | Let (x, e1, e2) ->
      let v1 = eval e1 env in
      let env' = extend x v1 env in
      eval e2 env'
  | LetRec (f, x, e1, e2) ->
      let env' = extend_rec f x e1 env in
      eval e2 env'
  | If (e1, e2, e3) ->
      (match eval e1 env with
      | VBool true -> eval e2 env
      | VBool false -> eval e3 env
      | _ -> raise (RuntimeError "Condition must be a boolean"))
  | Fun (x, body) -> VClosure (x, body, env)
  | App (e1, e2) ->
      (match eval e1 env with
      | VClosure (x, body, closure_env) ->
          let v2 = eval e2 env in
          let env' = extend x v2 closure_env in
          eval body env'
      | _ -> raise (RuntimeError "Application of non-function"))
  | BinOp (op, e1, e2) ->
      let v1 = eval e1 env in
      let v2 = eval e2 env in
      eval_binop op v1 v2
  | Seq (e1, e2) ->
      ignore (eval e1 env);
      eval e2 env
  | Tuple es ->
      let vs = List.map (fun e -> eval e env) es in
      VTuple vs

