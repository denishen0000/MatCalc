
module AST
open System
type Number =  Num of int 

type Col = Col of Number list
type Row = Row of Number list

type MatrixRepr =
    | Cols of Col list
    | Rows of Row list 

type Matrix = { mat: MatrixRepr; num_row: int; num_col: int; col_given: Boolean} // add # of rows and cols later
type Expr =
    | Mat of Matrix
    | PlusMinus of Expr * Expr * Boolean
    | Mult of Expr * Expr
    | Transpose of Expr
    | Assignment of Expr*Expr
    | Variable of string
    | Sequence of Expr*Expr
    | REF of Expr

type Env = Map<string,Expr>