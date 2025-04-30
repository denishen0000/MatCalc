open System
open Combinator
open Parser
open AST

(*
type Col = Col of Number list
type Row = Row of Number list
type MatrixRepr =
    | Cols of Col list
    | Rows of Row list 

type Matrix = { mat: MatrixRepr; num_row: int; num_col: int; col_given: Boolean} // add # of rows and cols later
type Expr =
    | Mat of Matrix
    | Plus of Expr * Expr
    | Mult of Expr * Expr
*)

//prettyprint and their helpers
let rowpp(i: Row): string = //" " + List.fold (fun acc x -> acc + " " + (x|> stringify)) "" i
  match i with
  | [] -> " "
  | a::rest -> (string) a + rowpp rest


let rowspp(i: MatrixRepr): string = 
  match i with
  | Cols a -> "will come back to this"
  | Rows a -> System.Environment.NewLine + List.fold (fun acc x -> rowpp x) "" a

let matpp(i: Matrix): string = 
  match i with
  | { mat = Cols a; num_row = _ ; num_col = _ ; col_given = _ } -> "will be back"
  | { mat = Rows a; num_row = _ ; num_col = _ ; col_given = _ } -> List.fold (fun x -> rowspp x) "" a

let rec prettyprint(i: Expr): string =
  match i with
  | Mat a -> "[ " + (matpp a) + " ]"
  | Plus (a, b) -> "not yet implemented: adding stuff"
  | Mult (a, b) -> "not yet implemented: multiplying stuff"


[<EntryPoint>]

let main argv =
  let filename = argv.[0]
  let input = System.IO.File.ReadAllText filename
  let ast_maybe = parse input
  match ast_maybe with
  | Some ast -> 
    printfn "%A" ast
    let res = eval ast
    printfn "%A" res
  | None -> printfn "Invalid"
  0 // return an integer exit code