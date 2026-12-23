{
open Lexing
open Parser

exception SyntaxError of string
}

let newline = ['\n']
let whitespace = [' ' '\t']+

let ident_rest = ['a'-'z' 'A'-'Z' '0'-'9' '\'' '_']*
let ident = ['a'-'z'] ident_rest
let const = ['A'-'Z' '0'-'9'] ident_rest
let rel = ['$'] ident_rest

rule read =
    parse
    | whitespace      { read lexbuf }
    | newline         { new_line lexbuf; read lexbuf }
    | "%" [^ '\n']+   { read lexbuf }

    | "("             { LPAREN }
    | ")"             { RPAREN }
    | "["             { LBRACKET }
    | "]"             { RBRACKET }

    | ":-"            { WHENEVER }
    | ","             { COMMA }
    | "."             { PERIOD }

    | "+"             { PLUS }
    | "*"             { TIMES }
    | "0"             { ZERO }
    | "1"             { ONE }
    | "-o"            { LOLLY }

    | ident           { IDENT (Lexing.lexeme lexbuf) }
    | const           { CONST (Lexing.lexeme lexbuf) }
    | rel             { REL (Lexing.lexeme lexbuf) }

    (* Non-program tokens *)
    | eof             { EOF }
    | _ as c          { failwith (Printf.sprintf "unexpected character: %C" c) }
