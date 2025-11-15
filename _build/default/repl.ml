(** Read-Eval-Print Loop *)

open Lexing
open Ast
open Eval
open Env
open Pretty

let print_position outx lexbuf =
  let pos = lexbuf.lex_curr_p in
  Printf.fprintf outx "%s:%d:%d" pos.pos_fname
    pos.pos_lnum (pos.pos_cnum - pos.pos_bol + 1)

let parse_with_error lexbuf =
  try Parser.prog Lexer.token lexbuf with
  | Lexer.Error msg ->
      Printf.eprintf "%a: %s\n" print_position lexbuf msg;
      exit 1
  | Parser.Error ->
      Printf.eprintf "%a: syntax error\n" print_position lexbuf;
      exit 1

let eval_expr (input : string) (env : env) : value * env =
  let lexbuf = Lexing.from_string input in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = "<stdin>" };
  let expr = parse_with_error lexbuf in
  try
    let value = eval expr env in
    (value, env)
  with
  | RuntimeError msg ->
      Printf.eprintf "Runtime error: %s\n" msg;
      exit 1
  | Failure msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1

let rec repl_loop (env : env) : unit =
  print_string "> ";
  flush stdout;
  try
    let line = read_line () in
    if line = "" then repl_loop env
    else
      let value, env' = eval_expr line env in
      print_endline (pp_value value);
      repl_loop env'
  with
  | End_of_file ->
      print_endline "\nGoodbye!";
      exit 0

let run_repl () : unit =
  print_endline "Welcome to the interpreter!";
  print_endline "Type expressions to evaluate, or Ctrl-D to exit.";
  repl_loop Env.empty

