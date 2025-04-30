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



let pexpr, exprImpl = recparser()

let pad p = pbetween pws0 p pws0

let number : Parser<Expr> = 
  (pseq (pchar '-' |>> string) (pmany1 pdigit |>> stringify)
    (fun (a, b) -> JNumber (int (a + b))))
  <|>
  (pmany1 pdigit
    |>> stringify
    |>> int
    |>> Number)
    <!> "num"

let c_num = pseq pchar ',' (pad number) (fun (x,y) -> [y])

let colrow_inner = pseq number (pmany0 c_num) (fun (x.y) -> x::y) 
  
let pcol = pbetween (pstr "col{" colrow_inner pstr "}") 
  
  |>> fun (l,r) -> Col (l,r)
  <!> "col"

let prow = pbetween (pstr "row{" colrow_inner pstr "}") 
  
  |>> fun (l,r) -> Row (l,r)
  <!> "row"

let pmatrx = 
  pmany1 pcol |>> fun a -> Cols (a)
  <|>
  pmany1 prow |>> fun a -> Rows (a)

let plus =
    pseq
      (pad expr)
      (pright
        (pad pchar '+')
        (pad expr)
      )
      (fun (l,r) -> Plus (l,r))
    <!> "plus"

let mult =
    pseq
      (pad expr)
      (pright
        (pad pchar '*')
        (pad expr)
      )
      (fun (l,r) -> Mult (l,r))
    <!> "plus"

exprImpl := plus <|> mult <|> pmatrx <!> "expr"

let grammar = pleft expr peof <!> "grammar"

let parse (input: string) : Expr option =
    // change DEBUG above to make the
    // <!> parser print or not print
    let i = if DEBUG then
                debug input
            else
                prepare input
    match grammar i with
    | Success(ast,_) -> Some ast
    | Failure(_,_) -> None
