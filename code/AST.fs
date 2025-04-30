module AST
open System
type Number =  Num of int 


type Col = {init_col: Number list}
type Row = {init_row: Number list}
type MatrixRepr =
    | Cols of Col list
    | Rows of Row list

type Matrix = { mat: MatrixRepr} // add # of rows and cols later
type Expr =
    | Matrix of MatrixRepr
    | Plus of Expr * Expr
    | Mult of Expr * Expr