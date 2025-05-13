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

let reserved = [ ]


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
    |>> Col
    <!> "col"

let prow = 
    pbetween (pstr "row{") colrow_inner (pstr "}") 
    |>> Row
    <!> "row" 

let pmatrixRepr =
    (pmany1 pcol |>> (fun cols -> MatrixRepr.Cols cols))  // Explicitly use MatrixRepr.Cols
    <|>
    (pmany1 prow |>> (fun rows -> MatrixRepr.Rows rows))  // Explicitly use MatrixRepr.Rows
    <!> "matrix representation"

let pmatrix =
    pmatrixRepr |>> (fun mtxRepr ->
        match mtxRepr with
        | Rows(rows) ->
            let num_row = List.length rows
            let num_col = 
                match rows with
                | (Row a)::_ -> List.length a  
                | [] -> 0
            { mat = mtxRepr
              num_row = num_row
              num_col = num_col
              col_given = false }
        | Cols(cols) ->
            let num_col = List.length cols
            let num_row =
                match cols with
                | (Col a)::_ -> List.length a  
                | [] -> 0
            { mat = mtxRepr
              num_row = num_row
              num_col = num_col
              col_given = true }
    )
    |>> Expr.Mat
    <!> "matrix"


let pvarchar: Parser<char> = pletter <|> pdigit <!> "pvarchar"
let pvar: Parser<Expr> = pseq pletter (pmany0 pvarchar |>> stringify)
                           (fun (c: char, s: string) -> (string c) + s)
                           |>> (fun v ->
                                 if List.contains v reserved then
                                     failwith ("'" + v + "' is a reserved word.")
                                 else
                                     Variable v
                               ) <!> "pvar"

let term = 
    pmatrix <|> pvar <!> "term"

let parens =
    pbetween (pchar '(') expr (pchar ')')
    <!> "parens"


let ptranspose =
    pleft (pad (parens <|> term <|> expr)) (pstr "^T")
    |>> Expr.Transpose
    <!> "transpose"


let plusminus_inner = 
    pseq
        (pad (ptranspose <|> term <|> parens))
        (pright (pad (pchar '-')) (pad ptranspose <|> term <|> parens))
        (fun (l, r) -> Expr.PlusMinus (l, r,false))
    <|>
    pseq
        (pad (ptranspose <|> term <|> parens))
        (pright (pad (pchar '+')) (pad ptranspose <|> term <|> parens))
        (fun (l, r) -> Expr.PlusMinus(l, r, true))
    <!> "plusminus"

let plusminus = 
    pseq
        (pad (plusminus_inner <|> ptranspose <|> term <|> parens))
        (pright (pad (pchar '-')) (pad expr))
        (fun (l, r) -> Expr.PlusMinus (l, r,false))
    <|>
    pseq
        (pad (plusminus_inner <|> ptranspose <|> term <|> parens))
        (pright (pad (pchar '+')) (pad expr))
        (fun (l, r) -> Expr.PlusMinus(l, r, true))
    <|> plusminus_inner
    <!> "plusminus"

let rec mult_inner = 
    pseq
        (pad (ptranspose <|> term <|> parens))
        (pright (pad (pchar '*')) (pad (ptranspose <|> term <|> parens)))
        (fun (l, r) -> Expr.Mult(l, r))
   
    <!> "mult"

let rec mult = 
    pseq
        (pad (mult_inner<|>ptranspose <|> term <|> parens))
        (pright (pad (pchar '*')) (pad expr))
        (fun (l, r) -> Expr.Mult(l, r))
     <|> mult_inner
   
    <!> "mult"






let passign = 
    pseq 
        (pleft (pad pvar) (pad (pstr ":="))) 
        (pad (ptranspose <|> mult <|> plusminus <|> parens <|> term <|> pvar))
        (fun (l, r) -> Expr.Assignment(l, r))
    <!> "passign"

let rec seq_inner = 
    pseq
        (pad (passign<|>ptranspose<|> mult <|> plusminus <|> term <|> parens))
        (pright (pad (pchar ';')) (pad (passign<|>ptranspose<|> mult <|> plusminus  <|> term <|> parens)))
        (fun (l, r) -> Expr.Sequence(l, r))
   
    <!> "seq_iinner"

//experiment
let ref  =
    pleft (pad (parens <|> term <|> expr)) (pstr "?")
    |>> Expr.REF
    <!> "REF"

let rec seq = 
    pseq
        (pad (seq_inner<|> passign<|> ptranspose <|> mult <|> plusminus <|> ref <|> term <|> parens))
        (pright (pad (pchar ';')) (pad expr))
        (fun (l, r) -> Expr.Sequence(l, r))
     <|> seq_inner
     <|> pad (passign<|>ptranspose<|> mult<|> plusminus<|> ref <|> parens<|> term)
     
   
    <!> "seq"



exprImpl := 
    seq
    <|> ptranspose
    <|> mult
    <|> plusminus
    <|> ref
    <|> parens
    <|> term
    <|> passign

    <!> "expression"

// Grammar entry point (unchanged)
let grammar = pleft seq peof <!> "grammar"


let parse (input: string) : Expr option =
    // change DEBUG above to make the
    // <!> parser print or not print
    let i = prepare input
    match grammar i with
    | Success(ast,_) -> Some ast
    | Failure(_,_) -> None
 