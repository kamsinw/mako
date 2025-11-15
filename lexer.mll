{
  open Parser
  exception Error of string
}

let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z' '_']
let alnum = ['a'-'z' 'A'-'Z' '0'-'9' '_']

rule token = parse
  | [' ' '\t' '\r' '\n'] { token lexbuf }
  | "(*" { comment lexbuf; token lexbuf }
  | digit+ as n { INT (int_of_string n) }
  | "true" { BOOL true }
  | "false" { BOOL false }
  | "let" { LET }
  | "rec" { REC }
  | "in" { IN }
  | "if" { IF }
  | "then" { THEN }
  | "else" { ELSE }
  | "fun" { FUN }
  | "->" { ARROW }
  | '+' { PLUS }
  | '-' { MINUS }
  | '*' { MUL }
  | '/' { DIV }
  | '<' { LT }
  | "<=" { LE }
  | '>' { GT }
  | ">=" { GE }
  | "==" { EQ }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | ',' { COMMA }
  | ';' { SEMICOLON }
  | alpha alnum* as id { ID id }
  | eof { EOF }
  | _ as c { raise (Error ("Unexpected character: " ^ String.make 1 c)) }

and comment = parse
  | "*)" { () }
  | eof { raise (Error "Unclosed comment") }
  | _ { comment lexbuf }

