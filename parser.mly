%{
  open Ast
%}

%token <int> INT
%token <bool> BOOL
%token <string> ID
%token LET REC IN IF THEN ELSE FUN ARROW
%token PLUS MINUS MUL DIV LT LE GT GE EQ
%token LPAREN RPAREN COMMA SEMICOLON
%token EOF

%start prog
%type <Ast.expr> prog

%%

prog:
  | e = expr EOF { e }
  ;

expr:
  | e = seq_expr { e }
  ;

seq_expr:
  | e = if_expr { e }
  | e1 = seq_expr SEMICOLON e2 = if_expr { Seq (e1, e2) }
  ;

if_expr:
  | e = let_expr { e }
  | IF e1 = let_expr THEN e2 = let_expr ELSE e3 = if_expr { If (e1, e2, e3) }
  ;

let_expr:
  | e = fun_expr { e }
  | LET x = ID EQ e1 = fun_expr IN e2 = let_expr { Let (x, e1, e2) }
  | LET REC f = ID x = ID EQ e1 = fun_expr IN e2 = let_expr { LetRec (f, x, e1, e2) }
  ;

fun_expr:
  | e = comp_expr { e }
  | FUN x = ID ARROW e = fun_expr { Fun (x, e) }
  ;

comp_expr:
  | e = arith_expr { e }
  | e1 = comp_expr LT e2 = arith_expr { BinOp (Lt, e1, e2) }
  | e1 = comp_expr LE e2 = arith_expr { BinOp (Le, e1, e2) }
  | e1 = comp_expr GT e2 = arith_expr { BinOp (Gt, e1, e2) }
  | e1 = comp_expr GE e2 = arith_expr { BinOp (Ge, e1, e2) }
  | e1 = comp_expr EQ e2 = arith_expr { BinOp (Eq, e1, e2) }
  ;

arith_expr:
  | e = app_expr { e }
  | e1 = arith_expr PLUS e2 = app_expr { BinOp (Add, e1, e2) }
  | e1 = arith_expr MINUS e2 = app_expr { BinOp (Sub, e1, e2) }
  | e1 = arith_expr MUL e2 = app_expr { BinOp (Mul, e1, e2) }
  | e1 = arith_expr DIV e2 = app_expr { BinOp (Div, e1, e2) }
  ;

app_expr:
  | e = atom_expr { e }
  | e1 = app_expr e2 = atom_expr { App (e1, e2) }
  ;

atom_expr:
  | n = INT { Int n }
  | b = BOOL { Bool b }
  | x = ID { Var x }
  | LPAREN e = expr RPAREN { e }
  | LPAREN es = tuple_elems RPAREN { Tuple es }
  ;

tuple_elems:
  | e = expr { [e] }
  | e = expr COMMA es = tuple_elems { e :: es }
  ;

