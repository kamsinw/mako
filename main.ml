(** Main entry point *)

open Repl
open Lexing
open Ast
open Eval
open Env
open Pretty

let parse_file filename =
  let inx = open_in filename in
  let lexbuf = Lexing.from_channel inx in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = filename };
  try
    let expr = Parser.prog Lexer.token lexbuf in
    close_in inx;
    expr
  with
  | Lexer.Error msg ->
      Printf.eprintf "%a: %s\n" print_position lexbuf msg;
      close_in inx;
      exit 1
  | Parser.Error ->
      Printf.eprintf "%a: syntax error\n" print_position lexbuf;
      close_in inx;
      exit 1

let eval_file filename =
  let expr = parse_file filename in
  try
    let value = eval expr Env.empty in
    print_endline (pp_value value)
  with
  | RuntimeError msg ->
      Printf.eprintf "Runtime error: %s\n" msg;
      exit 1
  | Failure msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1

let () =
  match Array.to_list Sys.argv with
  | [_] -> run_repl ()
  | [_; filename] -> eval_file filename
  | _ ->
      Printf.eprintf "Usage: %s [filename]\n" Sys.argv.(0);
      exit 1

