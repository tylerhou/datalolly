open! Core
open Syntax

let tuple_arities (ast : Parsetree.t) =
  let add_atom acc ((pred, terms) : Parsetree.atom) =
    Map.add_multi ~key:pred ~data:(List.length terms) acc
  in
  let add_gatom acc (gatom : Parsetree.gatom) =
    match gatom with
    | Atom atom -> add_atom acc atom
    | Zero | One -> acc
  in
  let add_chead acc (chead : Parsetree.chead) =
    match chead with
    | Zero | One -> acc
    | Product gatoms | Sum gatoms -> List.fold gatoms ~init:acc ~f:add_gatom
  in
  let add_literal acc (literal : Parsetree.literal) =
    match literal with
    | Gatom gatom -> add_gatom acc gatom
    | Lolly (ante, conc) ->
      let acc = add_atom acc ante in
      add_gatom acc conc
    | Sum gatoms -> List.fold gatoms ~init:acc ~f:add_gatom
  in
  let add_body acc (body : Parsetree.body) = List.fold body ~init:acc ~f:add_literal in
  let add_rule acc (rule : Parsetree.rule) =
    match rule with
    | Atomic (head, body) | Hypothesis (head, body) ->
      let acc = add_atom acc head in
      add_body acc body
    | Connective (chead, body) ->
      let acc = add_chead acc chead in
      add_body acc body
  in
  let arities_by_pred = List.fold ast ~init:String.Map.empty ~f:add_rule in
  arities_by_pred
  |> Map.to_alist
  |> List.filter_map ~f:(fun (predicate, arities) ->
    let arities = Int.Set.of_list arities in
    if Set.length arities > 1
    then Some [%message "conflicting arities" (predicate : string) (arities : Int.Set.t)]
    else None)
;;

let test_check ~check progs =
  List.iter progs ~f:(fun prog ->
    print_endline prog;
    let ast = Parse.parse_or_print_error prog in
    let errors = check ast in
    List.iter ~f:print_s errors)
;;

let%expect_test "conflicting arities" =
  test_check
    ~check:tuple_arities
    [ "q :- p(x), p."
    ; "q :- p(x) + p."
    ; "q + q(x) :- p(x)."
    ; "q * q(x) :- p(x)."
    ; "q :- r(1) -o p, r."
    ; "a. a(1)."
    ; "a. [a(1)]."
    ];
  [%expect
    {|
    q :- p(x), p.
    ("conflicting arities" (predicate p) (arities (0 1)))
    q :- p(x) + p.
    ("conflicting arities" (predicate p) (arities (0 1)))
    q + q(x) :- p(x).
    ("conflicting arities" (predicate q) (arities (0 1)))
    q * q(x) :- p(x).
    ("conflicting arities" (predicate q) (arities (0 1)))
    q :- r(1) -o p, r.
    ("conflicting arities" (predicate r) (arities (0 1)))
    a. a(1).
    ("conflicting arities" (predicate a) (arities (0 1)))
    a. [a(1)].
    ("conflicting arities" (predicate a) (arities (0 1)))
    |}]
;;

let%expect_test "correct arities" =
  test_check
    ~check:tuple_arities
    [ "q :- p, p."; "q :- p + p."; "q :- r -o p, r."; "a(0). a(1)."; "a(0). [a(1)]." ];
  [%expect
    {|
    q :- p, p.
    q :- p + p.
    q :- r -o p, r.
    a(0). a(1).
    a(0). [a(1)].
    |}]
;;

(* TODO(tylerhou): Update paper with correct grounding rules *)
let grounded_variables (ast : Parsetree.t) =
  let atom_vars ((_, terms) : Parsetree.atom) =
    terms
    |> List.filter_map ~f:(function
      | Var v -> Some v
      | Const _ -> None)
    |> String.Set.of_list
  in
  let gatom_vars (gatom : Parsetree.gatom) =
    match gatom with
    | Atom atom -> atom_vars atom
    | Zero | One -> String.Set.empty
  in
  List.concat_map ast ~f:(fun rule ->
    let body =
      match rule with
      | Atomic (_, body) -> body
      | Connective (_, body) -> body
      | Hypothesis (_, body) -> body
    in
    let ground_vars : String.Set.t =
      body
      |> List.map ~f:(fun literal ->
        match literal with
        | Gatom gatom -> gatom_vars gatom
        | Lolly (_, conc) -> gatom_vars conc
        | Sum gatoms -> gatoms |> List.map ~f:gatom_vars |> List.reduce_exn ~f:Set.inter)
      |> String.Set.union_list
    and ante_vars : String.Set.t =
      body
      |> List.map ~f:(fun literal ->
        match literal with
        | Lolly (ante, _) -> atom_vars ante
        | Gatom _ | Sum _ -> String.Set.empty)
      |> String.Set.union_list
    and head_vars : String.Set.t =
      match rule with
      | Atomic (atom, _) | Hypothesis (atom, _) -> atom_vars atom
      | Connective (chead, _) ->
        (match chead with
         | Zero | One -> String.Set.empty
         | Product gatoms | Sum gatoms ->
           gatoms |> List.map ~f:gatom_vars |> String.Set.union_list)
    in
    (if not (Set.is_subset head_vars ~of_:ground_vars)
     then
       [ [%message
           "ungrounded variable" (head_vars : String.Set.t) (ground_vars : String.Set.t)]
       ]
     else [])
    @
    if not (Set.is_subset ante_vars ~of_:ground_vars)
    then
      [ [%message
          "ungrounded variable" (ante_vars : String.Set.t) (ground_vars : String.Set.t)]
      ]
    else [])
;;

let%expect_test "ungrounded" =
  test_check
    ~check:grounded_variables
    [ "q(y) :- p(x)."
    ; "q(x, y, z) :- p(x)."
    ; "q(x) :- e(z) -o p(x)."
    ; "q(x, y) :- p(x) + p(y)."
    ; "q(x) :- p(x) + 1."
    ; "q(x) + r(y) :- p(x)."
    ; "q(x) * r(y) :- p(x)."
    ; "q(x) :- p(x). r(x) :- s(y)."
    ; "p :- a(x) -o 0."
    ; "p :- a(x) -o 1."
    ; "q(x)."
    ; "[q(x)]."
    (* The following are logically safe but syntactically annoying. *)
    ; "q(x) :- p(x) + 0."
    ; "q(x) :- 0 + 0."
    ; "q(x) :- 0."
    ];
  [%expect
    {|
    q(y) :- p(x).
    ("ungrounded variable" (head_vars (y)) (ground_vars (x)))
    q(x, y, z) :- p(x).
    ("ungrounded variable" (head_vars (x y z)) (ground_vars (x)))
    q(x) :- e(z) -o p(x).
    ("ungrounded variable" (ante_vars (z)) (ground_vars (x)))
    q(x, y) :- p(x) + p(y).
    ("ungrounded variable" (head_vars (x y)) (ground_vars ()))
    q(x) :- p(x) + 1.
    ("ungrounded variable" (head_vars (x)) (ground_vars ()))
    q(x) + r(y) :- p(x).
    ("ungrounded variable" (head_vars (x y)) (ground_vars (x)))
    q(x) * r(y) :- p(x).
    ("ungrounded variable" (head_vars (x y)) (ground_vars (x)))
    q(x) :- p(x). r(x) :- s(y).
    ("ungrounded variable" (head_vars (x)) (ground_vars (y)))
    p :- a(x) -o 0.
    ("ungrounded variable" (ante_vars (x)) (ground_vars ()))
    p :- a(x) -o 1.
    ("ungrounded variable" (ante_vars (x)) (ground_vars ()))
    q(x).
    ("ungrounded variable" (head_vars (x)) (ground_vars ()))
    [q(x)].
    ("ungrounded variable" (head_vars (x)) (ground_vars ()))
    q(x) :- p(x) + 0.
    ("ungrounded variable" (head_vars (x)) (ground_vars ()))
    q(x) :- 0 + 0.
    ("ungrounded variable" (head_vars (x)) (ground_vars ()))
    q(x) :- 0.
    ("ungrounded variable" (head_vars (x)) (ground_vars ()))
    |}]
;;

let%expect_test "grounded" =
  test_check
    ~check:grounded_variables
    [ "q(x) :- p(x)."
    ; "q(x, y, z) :- p(x, y, z)."
    ; "q(x) :- e(x) -o p(x)."
    ; "q(x, y) :- p(x) + p(y), p(x), p(y)."
    ; "q(x) :- p(x) + r(x)."
    ; "q(x) + 0 :- p(x)."
    ; "q(x) :- p(x), 0."
    ; "r(y) :- q(x), a(x) -o c(y)."
    ];
  [%expect
    {|
    q(x) :- p(x).
    q(x, y, z) :- p(x, y, z).
    q(x) :- e(x) -o p(x).
    q(x, y) :- p(x) + p(y), p(x), p(y).
    q(x) :- p(x) + r(x).
    q(x) + 0 :- p(x).
    q(x) :- p(x), 0.
    r(y) :- q(x), a(x) -o c(y).
    |}]
;;
