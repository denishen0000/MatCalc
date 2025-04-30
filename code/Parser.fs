module Parser
open System
open Combinator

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

type Expr = 
| Matrix
| Size of SizeRecord

type SizeRecord = {row: int; col: int}


//for future use
//let pexpr, exprImpl = recparser()

//parsing numbers
let pnumber = (pmany1 pdigit) |>> stringify |>> int
let pnegnumber = pseq (pstr "-") (pmany1 pdigit |>> stringify) (fun(a,b) -> "-" + b) |>> int

let pnum = pnegnumber <|> pnumber

//parsing a letter
let pltr = pupper <|> pletter 

//more numbers!
let rec pmorenum = pseq (pnum pchar ',' |> (fun a -> a::[])) pmorenum (fun(a,b) -> a::b) <|> (pnum |> (fun a -> a::[])) //TODO: idk what to do with epsilon

 <col >::= row{< num >,< row >}| < num >,< morenum > |

//Comment: I think we just need to specity row or column once rather than doing it for every row. 

//let pcol = pseq (pstr "row" (pbetween pchar'{'  <sth>  pchar'}') 


let pmatrix = (pmany1 prow) <|> (pmany1 pcol)


exprImpl = pmatrix //will be changed to match implementation

let grammar = pleft expr peof

let parse (input: string) = 
  let i = prepare input
  let result = grammar i
  match result with
  | Success(ast, _) -> Some ast
  | Failure(_,_) -> None