open! Core

module T = struct
  type t = int [@@deriving compare, equal, hash, sexp]
end

include T
include Hashable.Make (T)
