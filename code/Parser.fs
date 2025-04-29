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



let pexpr, exprImpl = recparser()

//parsing numbers
let pnumber = (pmany1 pdigit) |>> stringify |>> int
let pnegnumber = pseq (pstr "-") (pmany1 pdigit |>> stringify) (fun(a,b) -> "-" + b) |>> int

let pnum = pnegnumber <|> pnumber

//parsing a letter
let pltr = pupper <|> pletter 

