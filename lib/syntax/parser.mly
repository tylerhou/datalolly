%{
open! Core
%}

%token <string> IDENT
%token <string> CONST
%token <string> REL

%token LPAREN
%token RPAREN
%token LBRACKET
%token RBRACKET

%token WHENEVER
%token COMMA
%token PERIOD

%token PLUS
%token TIMES
%token ZERO
%token ONE
%token LOLLY

%token EOF


%type <Parsetree.term> term
%type <Parsetree.atom> atom
%type <Parsetree.gatom> gatom
%type <Parsetree.literal> literal
%type <Parsetree.chead> chead
%type <Parsetree.body> body
%type <Parsetree.rule> rule

%start <Parsetree.t> prog
%%

term :
    | const = CONST  { Const const }
    | ident = IDENT  { Var ident }
    | ZERO           { Const "0" }
    | ONE            { Const "1" }

rel :
    | ident = IDENT  { ident}
    | rel = REL      { rel }

atom :
    | rel = rel                                                     { (rel, []) }
    | rel = rel LPAREN terms = separated_list(COMMA, term) RPAREN   { (rel, terms) }

gatom :
    | atom = atom  { Atom atom }
    | ZERO         { Zero }
    | ONE          { One }

literal :
    | gatom = gatom                                             { Gatom gatom }
    | ante = atom LOLLY conc = gatom                            { Lolly (ante, conc) }
    | x = gatom PLUS xs = separated_nonempty_list(PLUS, gatom)  { Sum (x :: xs) }

chead :
    | ZERO                                                        { Zero }
    | ONE                                                         { One }
    | x = gatom PLUS  xs = separated_nonempty_list(PLUS, gatom)   { Sum (x :: xs) }
    | x = gatom TIMES xs = separated_nonempty_list(TIMES, gatom)  { Product (x :: xs) }

body :
    |                                                          { [] }
    | WHENEVER lits = separated_nonempty_list(COMMA, literal)  { lits }

rule :
    |          head = atom           body = body PERIOD  { Atomic (head, body) }
    |          head = chead          body = body PERIOD  { Connective (head, body) }
    | LBRACKET head = atom  RBRACKET body = body PERIOD  { Hypothesis (head, body) }

prog :
    | v = rule* EOF { v }
