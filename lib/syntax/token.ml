open! Core

type sexpable_token =
  | ZERO
  | WHENEVER
  | TIMES
  | RPAREN
  | REL of string
  | RBRACKET
  | PLUS
  | PERIOD
  | ONE
  | LPAREN
  | LOLLY
  | LBRACKET
  | IDENT of string
  | EOF
  | CONST of string
  | COMMA
[@@deriving sexp]

let sexp_of_token (token : Parser.token) : Sexp.t =
  let sexpable_token : sexpable_token =
    match token with
    | ZERO -> ZERO
    | WHENEVER -> WHENEVER
    | TIMES -> TIMES
    | RPAREN -> RPAREN
    | REL rel -> REL rel
    | RBRACKET -> RBRACKET
    | PLUS -> PLUS
    | PERIOD -> PERIOD
    | ONE -> ONE
    | LPAREN -> LPAREN
    | LOLLY -> LOLLY
    | LBRACKET -> LBRACKET
    | IDENT ident -> IDENT ident
    | EOF -> EOF
    | CONST const -> CONST const
    | COMMA -> COMMA
  in
  sexp_of_sexpable_token sexpable_token
;;
