open System
open Combinator
open Parser
open AST
open Evaluator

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
let numtostring(i: Number): string =
  match i with
  | Num n -> 
    let value = string n
    let digit = value.Length
    if digit = 1 then
      "   " + value
    elif digit = 2 then
      "  " + value
    else //this calculator assumes that it will only interact with numbers up to 2 digit
      " " + value


let rowpp(Row nums: Row): string = System.Environment.NewLine + "|"  + (nums |> List.map numtostring |> List.fold (fun acc x -> acc + "" + x) "" ) + "  |"

let rec rowspp (i: MatrixRepr): string =
 match i with
 | Cols _ -> "should not happen 1" //everything should be in rows
 | Rows a -> a |> List.map rowpp |> List.fold (fun acc x -> acc + x) "" 

let matpp (i: Matrix): string =
 match i.mat with
 | Cols _ -> "should not happen 2" //everything should be in rows
 | Rows _ -> rowspp i.mat

let rec prettyprint(i: Expr): string =
 match i with
 | Mat a -> 
   match a.mat with
     | Cols x -> matpp (col_to_row (Mat a))
     | Rows x -> matpp a
 | PlusMinus (a, b,_) -> prettyprint a + " + " + prettyprint b
 | Mult (a, b) -> prettyprint a + " * " + prettyprint b
 | Transpose a -> prettyprint a

let usage() =
    printfn "Usage: dotnet run <program.matcalc>"
    exit 1

[<EntryPoint>]
let main args =
  if Array.length args <> 1 then
        printfn "ERROR: Must provide an input matcalc program."
        usage()
  let filename = args.[0]
  let input = System.IO.File.ReadAllText filename
  let ast_maybe = parse input
  match ast_maybe with
  | Some ast -> printfn "%A" (prettyprint (eval ast))
  | None -> printfn "Invalid matcalc!"
  0

