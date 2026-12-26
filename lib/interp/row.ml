open! Core

type id = int [@@deriving sexp]

type t =
  { tuple : Tup.t
  ; poly : id
  ; delta : id
  }
[@@deriving sexp]
