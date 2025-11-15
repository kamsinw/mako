(** Test suite for the interpreter *)

open Ast
open Eval
open Env
open Pretty

let assert_equal expected actual msg =
  if expected <> actual then
    (Printf.eprintf "FAIL: %s\n  Expected: %s\n  Got: %s\n" msg
       (pp_value expected) (pp_value actual);
     exit 1)
  else
    Printf.printf "PASS: %s\n" msg

let test_int () =
  let expr = Int 42 in
  let result = eval expr Env.empty in
  assert_equal (VInt 42) result "Integer literal"

let test_bool () =
  let expr = Bool true in
  let result = eval expr Env.empty in
  assert_equal (VBool true) result "Boolean literal"

let test_arithmetic () =
  let expr = BinOp (Add, Int 10, BinOp (Mul, Int 2, Int 3)) in
  let result = eval expr Env.empty in
  assert_equal (VInt 16) result "Arithmetic: 10 + 2 * 3"

let test_comparison () =
  let expr = BinOp (Lt, Int 5, Int 10) in
  let result = eval expr Env.empty in
  assert_equal (VBool true) result "Comparison: 5 < 10"

let test_if () =
  let expr = If (Bool true, Int 1, Int 2) in
  let result = eval expr Env.empty in
  assert_equal (VInt 1) result "If-then-else: true branch"

let test_let () =
  let expr = Let ("x", Int 5, BinOp (Add, Var "x", Int 3)) in
  let result = eval expr Env.empty in
  assert_equal (VInt 8) result "Let binding"

let test_let_rec () =
  let expr = LetRec ("fact", "n",
    If (BinOp (Eq, Var "n", Int 0),
        Int 1,
        BinOp (Mul, Var "n",
               App (Var "fact", BinOp (Sub, Var "n", Int 1)))),
    App (Var "fact", Int 5)) in
  let result = eval expr Env.empty in
  assert_equal (VInt 120) result "Let rec: factorial of 5"

let test_lambda () =
  let expr = App (Fun ("x", BinOp (Add, Var "x", Int 1)), Int 5) in
  let result = eval expr Env.empty in
  assert_equal (VInt 6) result "Lambda application"

let test_tuple () =
  let expr = Tuple [Int 1; Bool true; Int 3] in
  let result = eval expr Env.empty in
  assert_equal (VTuple [VInt 1; VBool true; VInt 3]) result "Tuple"

let test_seq () =
  let expr = Seq (Int 1, Int 2) in
  let result = eval expr Env.empty in
  assert_equal (VInt 2) result "Sequence expression"

let test_nested_let () =
  let expr = Let ("x", Int 10,
             Let ("y", Int 20,
               BinOp (Add, Var "x", Var "y"))) in
  let result = eval expr Env.empty in
  assert_equal (VInt 30) result "Nested let bindings"

let test_closure () =
  let expr = Let ("x", Int 5,
             Let ("f", Fun ("y", BinOp (Add, Var "x", Var "y")),
               App (Var "f", Int 3))) in
  let result = eval expr Env.empty in
  assert_equal (VInt 8) result "Closure captures environment"

let test_complex () =
  let expr = Let ("add", Fun ("x", Fun ("y", BinOp (Add, Var "x", Var "y"))),
             App (App (Var "add", Int 10), Int 20)) in
  let result = eval expr Env.empty in
  assert_equal (VInt 30) result "Curried function application"

let run_all_tests () =
  Printf.printf "\n=== Running Tests ===\n\n";
  test_int ();
  test_bool ();
  test_arithmetic ();
  test_comparison ();
  test_if ();
  test_let ();
  test_let_rec ();
  test_lambda ();
  test_tuple ();
  test_seq ();
  test_nested_let ();
  test_closure ();
  test_complex ();
  Printf.printf "\n=== All Tests Passed ===\n"

let () = run_all_tests ()

