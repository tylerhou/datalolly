open! Core

type term =
  | Var of string
  | Const of string
[@@deriving sexp]

type atom = string * term list [@@deriving sexp]

type gatom =
  | Atom of atom
  | Zero
  | One
[@@deriving sexp]

type literal =
  | Gatom of gatom
  | Lolly of gatom * gatom
  | Sum of gatom list
[@@deriving sexp]

type chead =
  | Zero
  | One
  (* TODO(tylerhou): Should these be atoms? *)
  | Product of gatom list
  | Sum of gatom list
[@@deriving sexp]

type body = literal list [@@deriving sexp]

type rule =
  | Atomic of atom * body
  (* TODO(tylerhou): Change paper to have three types of rules as syntax *)
  | Connective of chead * body
  | Hypothesis of atom * body
[@@deriving sexp]

type prog = rule list [@@deriving sexp]
