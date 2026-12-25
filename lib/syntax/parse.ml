open! Core

let line_and_column (pos : Lexing.position) = pos.pos_lnum, pos.pos_cnum - pos.pos_bol

let print_position outx (lexbuf : Lexing.lexbuf) =
  let pos = lexbuf.lex_curr_p in
  let line, col = line_and_column pos in
  fprintf outx "%s:%d:%d" pos.pos_fname line col
;;

let print_code_context code (line, col) (start, limit) =
  let lines = String.split_lines code in
  lines
  |> List.iteri ~f:(fun i l ->
    let cur_line = i + 1 in
    if cur_line < start
    then ()
    else (
      if cur_line < limit then fprintf stderr "%s\n" l;
      if cur_line = line then fprintf stderr "%s^\n" (String.make (col - 1) ' ')))
;;

let print_lexing_context code (line, col) (start, limit) =
  let lexbuf = Lexing.from_string code in
  try
    (* prev_l is used to print a '\n' character once the line changes. *)
    let rec loop (tok : Parser.token option) ~prev_l =
      match tok with
      | Some EOF -> ()
      | _ ->
        let tok = Lexer.read lexbuf in
        let l, c = line_and_column lexbuf.lex_curr_p in
        if l < start
        then loop None ~prev_l:l
        else if l < limit
        then (
          if prev_l < l then fprintf stderr "\n";
          let token_str = tok |> Token.sexp_of_token |> Sexp.to_string_hum in
          if l = line && c = col
          then fprintf stderr "%s <here> " token_str
          else fprintf stderr "%s " token_str;
          loop (Some tok) ~prev_l:l)
    in
    loop None ~prev_l:1
  with
  | _ -> ()
;;

let print_error ?(print_tokens = false) code lexbuf =
  fprintf stderr "%a: syntax error\n" print_position lexbuf;
  let err_pos = line_and_column lexbuf.lex_curr_p in
  let line, _ = err_pos in
  let start = line - 2 in
  let limit = line + 3 in
  print_code_context code err_pos (start, limit);
  if print_tokens
  then (
    fprintf stderr "\n --- Tokens ---\n";
    fprintf stderr "%s" (Lexing.lexeme lexbuf);
    print_lexing_context code err_pos (start, limit))
;;

let parse_or_print_error ?(print_tokens = false) code =
  let lexbuf = code |> Lexing.from_string in
  Lexing.set_filename lexbuf "<inline str>";
  try Parser.prog Lexer.read lexbuf with
  | error ->
    print_error ~print_tokens code lexbuf;
    raise error
;;


let%expect_test "paths" =
  let prog =
    parse_or_print_error
      ~print_tokens:true
      {|
    path(x, y) :- edge(x, y).
    path(x, y) :- path(x, z), edge(z, y).
    edge(1, 2).
    edge(2, 3).
    edge(3, 4).
  |}
  in
  print_s [%message "" ~_:(prog : Parsetree.t)];
  [%expect
    {|
    ((Atomic (path ((Var x) (Var y))) ((Gatom (Atom (edge ((Var x) (Var y)))))))
     (Atomic (path ((Var x) (Var y)))
      ((Gatom (Atom (path ((Var x) (Var z)))))
       (Gatom (Atom (edge ((Var z) (Var y)))))))
     (Atomic (edge ((Const 1) (Const 2))) ())
     (Atomic (edge ((Const 2) (Const 3))) ())
     (Atomic (edge ((Const 3) (Const 4))) ()))
    |}]
;;

let%expect_test "lolly" =
  let ast =
    parse_or_print_error
      ~print_tokens:true
      {|
    c(x) :- b(x).
    b(x) :- a(x, z).
    p :- a(x, y) -o c(x).
  |}
  in
  print_s [%message "" ~_:(ast : Parsetree.t)];
  [%expect
    {|
    ((Atomic (c ((Var x))) ((Gatom (Atom (b ((Var x)))))))
     (Atomic (b ((Var x))) ((Gatom (Atom (a ((Var x) (Var z)))))))
     (Atomic (p ()) ((Lolly (Atom (a ((Var x) (Var y)))) (Atom (c ((Var x))))))))
    |}]
;;

let%expect_test "hypothesis rule" =
  let ast =
    parse_or_print_error
      ~print_tokens:true
      {|
    b :- a.
    c :- b.
    [a].
  |}
  in
  print_s [%message "" ~_:(ast : Parsetree.t)];
  [%expect
    {|
    ((Atomic (b ()) ((Gatom (Atom (a ())))))
     (Atomic (c ()) ((Gatom (Atom (b ()))))) (Hypothesis (a ()) ()))
    |}]
;;

let%expect_test "connective rules" =
  let ast =
    parse_or_print_error
      ~print_tokens:true
      {|
    0 :- a.
    1 :- b.
    x + y :- c.
    x * y :- d.
    x :- e.  % atomic
  |}
  in
  print_s [%message "" ~_:(ast : Parsetree.t)];
  [%expect
    {|
    ((Connective Zero ((Gatom (Atom (a ())))))
     (Connective One ((Gatom (Atom (b ())))))
     (Connective (Sum ((Atom (x ())) (Atom (y ())))) ((Gatom (Atom (c ())))))
     (Connective (Product ((Atom (x ())) (Atom (y ())))) ((Gatom (Atom (d ())))))
     (Atomic (x ()) ((Gatom (Atom (e ()))))))
    |}]
;;

let%expect_test "lolly" =
  let ast =
    parse_or_print_error
      ~print_tokens:true
      {|
    c(x) :- b(x).
    b(x) :- a(x, z).
    p :- a(x, y) -o c(x).
  |}
  in
  print_s [%message "" ~_:(ast : Parsetree.t)];
  [%expect
    {|
    ((Atomic (c ((Var x))) ((Gatom (Atom (b ((Var x)))))))
     (Atomic (b ((Var x))) ((Gatom (Atom (a ((Var x) (Var z)))))))
     (Atomic (p ()) ((Lolly (Atom (a ((Var x) (Var y)))) (Atom (c ((Var x))))))))
    |}]
;;

let%expect_test "syntax error" =
  try
    ignore
      (parse_or_print_error
         ~print_tokens:true
         {|
    path(x, y) :- edge(x, y).
    path(x, y) :- path(x, z), edge(z, y).
    edge()().
    edge(1, 2).
    edge(2, 3).
    edge(3, 4).
  |})
  with
  | _ ->
    ();
    [%expect
      {|
      <inline str>:4:11: syntax error
          path(x, y) :- edge(x, y).
          path(x, y) :- path(x, z), edge(z, y).
          edge()().
                ^
          edge(1, 2).
          edge(2, 3).

       --- Tokens ---
      (
      (IDENT path) LPAREN (IDENT x) COMMA (IDENT y) RPAREN WHENEVER (IDENT edge) LPAREN (IDENT x) COMMA (IDENT y) RPAREN PERIOD
      (IDENT path) LPAREN (IDENT x) COMMA (IDENT y) RPAREN WHENEVER (IDENT path) LPAREN (IDENT x) COMMA (IDENT z) RPAREN COMMA (IDENT edge) LPAREN (IDENT z) COMMA (IDENT y) RPAREN PERIOD
      (IDENT edge) LPAREN RPAREN LPAREN <here> RPAREN PERIOD
      (IDENT edge) LPAREN ONE COMMA (CONST 2) RPAREN PERIOD
      (IDENT edge) LPAREN (CONST 2) COMMA (CONST 3) RPAREN PERIOD
      |}]
;;
