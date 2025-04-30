module Parser
open System
open Combinator
open AST

(*
 <expr >::=< operation >< expr > | < matrix >< expr > | < eqn >< expr > | < assing >< expr >
 <assign >::=< uvar >=< matrix >
 <equation >::=< matrix >< var >=< vector >
 <vector >=< col > | < row >
 <operation >::=< plus > | < subt > | < mult > | < inv > | < det > | < transpose >
 <plus >::=< matrix > + < matrix >
 <subt >::=< matrix > − < matrix >
 <mult >::=< matrix > ∗ < matrix >
 <inv >::= (< matrix >)−1
 <transpose >= (< matrix >)T
 <det >=det(< matrix >)
 <matrix >::=< row >+ | < col >+
 <col >::= row{< num >,< row >}| < num >,< morenum > |
 <col >::= col{< num >,< col >}| < num >,< morenum > |
 <morenum >=<num>,<morenum>|<num>|ϵ
 <var >=a|b|c|e|...|z
 <uvar >=A|B|C|D|...|Z
 <num>::=<d>+
 <d>::= 0|1|2|3|4|5|6|7|8|9

*)

let expr, exprImpl = recparser()

let pad p = pbetween pws0 p pws0

let number : Parser<Number> = 
  (pseq (pchar '-' |>> string) (pmany1 pdigit |>> stringify)
    (fun (a, b) -> Num (int (a + b))))
  <|>
  (pmany1 pdigit
    |>> stringify
    |>> int
    |>> Num)
    <!> "num"

let c_num = pseq (pchar ',')(pad number) (fun (a,b) -> b)

let colrow_inner = pseq number (pmany0 c_num) (fun (x,y) -> x::y) 
  
let pcol = 
    pbetween (pstr "col{") colrow_inner (pstr "}") 
    |>> fun (a) -> {init_col= a}
    <!> "col"

let prow = 
    pbetween (pstr "row{") colrow_inner (pstr "}") 
    |>> fun (a) -> {init_row = a}
    <!> "row" 

let pmatrixRepr =
    (pmany1 pcol |>> (fun cols -> MatrixRepr.Cols cols))  // Explicitly use MatrixRepr.Cols
    <|>
    (pmany1 prow |>> (fun rows -> MatrixRepr.Rows rows))  // Explicitly use MatrixRepr.Rows
    <!> "matrix representation"

let pmatrix =
    pmatrixRepr
    |>> Expr.Matrix // Create Matrix record
    <!> "matrix"

let plus = 
    pseq
        (pad expr)
        (pright (pad (pchar '+')) (pad expr))
        (fun (l, r) -> Expr.Plus(l, r))  // Explicit Expr.Plus
    <!> "plus"

let mult = 
    pseq
        (pad expr)
        (pright (pad (pchar '*')) (pad expr))
        (fun (l, r) -> Expr.Mult(l, r))  // Explicit Expr.Mult
    <!> "mult"


exprImpl := 
    plus
    <|> mult
    <|> pmatrix
    <!> "expression"
    
let grammar = pleft expr peof <!> "grammar"

let parse (input: string) : Expr option =
    // change DEBUG above to make the
    // <!> parser print or not print
    let i = prepare input
    match grammar i with
    | Success(ast,_) -> Some ast
    | Failure(_,_) -> None
