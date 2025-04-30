module Evaluator
open Parser
open AST

let transpose matrix =
    match matrix with
    | Expr.Mat m ->
        match m.mat with
        | Cols cols ->
        
            let rows = 
                cols 
                |> List.map (fun (Col c) -> Row c)
            Expr.Mat {
                mat = Rows rows
                num_row = m.num_col  
                num_col = m.num_row
                col_given = false
            }
        | Rows rows ->
            
            let cols = 
                rows 
                |> List.map (fun (Row r) -> Col r)
            Expr.Mat {
                mat = Cols cols
                num_row = m.num_col
                num_col = m.num_row
                col_given = true
            }
    | _ -> failwith "Input must be a matrix"
(*let col_to_row m1 =
  match m1 with
  | Mat b ->
    match a.mat with 
    | Cols col ->
      let rowCount = m.num_row
      let colCount = m.num_col
      let emptyRows = List.init rowCount (fun _ -> [])
*)
let colrow_product (Col col) (Row row) =
    List.map2 (fun (Num x) (Num y) -> x * y) col row
    |> List.fold (fun acc product -> acc + product) 0
    |> Num


let multiply cols rows =
    List.map (fun (Col col) ->
        Col (List.map (fun (Row row) ->
            colrow_product (Col col) (Row row)
        ) rows)
    ) cols
let matMult m1 m2 =
  match m1,m2 with
  | Mat a, Mat b ->
    match a.col_given, b.col_given with 
    | true, true   -> m1
    | true, false  ->
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b.num_row
      let colCount3 = b.num_col
      if not (colCount1 = rowCount2) then 
        failwith "Cannot multiply such matrices"
      else
        match a.mat, b.mat with
        | Cols cols_list, Rows rows_list ->
          Expr.Mat {
                mat = Cols (multiply cols_list rows_list)
                num_row = a.num_row
                num_col = b.num_col
                col_given = true
            }
        
    | false, true  -> m1
    | false, false -> m1
    //have to finsih all case later. For now, assume the best-case version

let rec eval (e: Expr) : Expr =
    match e with
    | Mat matrix1 -> Mat matrix1
    | Plus (lhs,rhs) ->
        // eval lhs + eval rhs
        let lres = eval lhs
        let rres = eval rhs
        matMult lres rres
    | Mult (lhs,rhs) ->
        // eval lhs + eval rhs
        let lres = eval lhs
        let rres = eval rhs
        matMult lres rres
