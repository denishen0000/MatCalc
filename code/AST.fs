module AST
open System
type Number = int 


type Col = Number list
type Row = Number list
type MatrixRepr =
    | Cols of Col list
    | Rows of Row list

type Matrix = { mat: MatrixRepr} // add # of rows and cols later
type Expr =
    | Matrix 
    | Plus of Expr * Expr
    | Mult of Expr * Expr