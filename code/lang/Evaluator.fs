module Evaluator
open Parser
open AST
open System

//TODO implement matrix checker: is it an actual matrix?
//TODO implement the checkers for all operations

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

let col_to_row m1 =
  match m1 with
  | Mat { mat = Cols cols; num_row = rowCount; num_col = _ ; col_given = true} ->
    
      let emptyRows = List.init rowCount (fun _ -> Row [])
      let process_one_col (rows: Row list) (Col col) =
        List.map2 (fun (Row row) (Num elem) -> Row (row @ [Num elem])) rows col

      let filledRows =
        List.fold process_one_col emptyRows cols
      { mat = Rows filledRows; num_row = rowCount; num_col = List.length cols; col_given = false }
  | Mat a -> a
  | _ -> failwith "can only convert matrices"
        
let row_to_col m1 =
  match m1 with
  | Mat { mat = Rows rows; num_row = _; num_col = colCount ; col_given = false} ->
    
      let emptyCols = List.init colCount (fun _ -> Col [])
      let process_one_row (cols: Col list) (Row row) =
        List.map2 (fun (Col col) (Num elem) -> Col (col @ [Num elem])) cols row

      let filledCols =
        List.fold process_one_row emptyCols rows
      { mat = Cols filledCols; num_row = List.length rows; num_col = colCount; col_given = true}
  | Mat a -> a
  | _ -> failwith "can only convert matrices"     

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
    | true, true   -> 
      let b_row = col_to_row (Mat b)
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b_row.num_row
      let colCount2 = b_row.num_col
      if not (colCount1 = rowCount2) then 
        failwith "Cannot multiply such matrices"
      else
        match a.mat, b_row.mat with
        | Cols cols_list, Rows rows_list ->
          Expr.Mat {
                mat = Cols (multiply cols_list rows_list)
                num_row = a.num_row
                num_col = b_row.num_col
                col_given = true
            }
        |_ -> failwith "Unhandled error"
    | true, false  ->
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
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
        
        |_ -> failwith "Unhandled error"   
    | false, true  -> 
      let b_row = col_to_row (Mat b)
      let a_col = row_to_col (Mat a)
      let rowCount1 = a_col.num_row
      let colCount1 = a_col.num_col
      let rowCount2 = b_row.num_row
      let colCount2 = b_row.num_col
      if not (colCount1 = rowCount2) then 
        failwith "Cannot multiply such matrices"
      else
        match a_col.mat, b_row.mat with
        | Cols cols_list, Rows rows_list ->
          Expr.Mat {
                mat = Cols (multiply cols_list rows_list)
                num_row = a_col.num_row
                num_col = b_row.num_col
                col_given = true
            }
        |_ -> failwith "Unhandled error"
    | false, false ->
      let a_col = row_to_col (Mat a)
      let rowCount1 = a_col.num_row
      let colCount1 = a_col.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
      if not (colCount1 = rowCount2) then 
        failwith "Cannot multiply such matrices"
      else
        match a_col.mat, b.mat with
        | Cols cols_list, Rows rows_list ->
          Expr.Mat {
                mat = Cols (multiply cols_list rows_list)
                num_row = a_col.num_row
                num_col = b.num_col
                col_given = true
            }
        |_ -> failwith "Unhandled error"
  |_,_-> 
       failwith "Error: can only multiply matrices"
       
    //have to finsih all case later. For now, assume the best-case version

let add_two_rows (Row row1) (Row row2) =
    Row (List.map2 (fun (Num a) (Num b) -> Num( a+b)) row1 row2)

let add_two_cols (Col col1) (Col col2) =
    Col (List.map2 (fun (Num a) (Num b) -> Num( a+b)) col1 col2)

let matPlus m1 m2 =
  
  match m1,m2 with
  | Mat a, Mat b ->
    match a.col_given, b.col_given with 
    | false, false   ->
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a.mat, b.mat with
        |Rows rows_list1, Rows rows_list2 ->
          Expr.Mat {
                mat = Rows (List.map2 (fun (r1) (r2)-> add_two_rows r1 r2) rows_list1 rows_list2)
                num_row = a.num_row
                num_col = b.num_col
                col_given = false
            }
        |_ -> failwith "Unhandled error"   
    | false, true  -> 
      let b_row = col_to_row (Mat b)
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b_row.num_row
      let colCount2 = b_row.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a.mat, b_row.mat with
        |Rows rows_list1, Rows rows_list2 ->
          Expr.Mat {
                mat = Rows (List.map2 (fun (r1) (r2)-> add_two_rows r1 r2) rows_list1 rows_list2)
                num_row = a.num_row
                num_col = b_row.num_col
                col_given = false
            }
        |_ -> failwith "Unhandled error"
    | true, false  -> 
      let a_row = col_to_row (Mat a)
      let rowCount1 = a_row.num_row
      let colCount1 = a_row.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a_row.mat, b.mat with
        |Rows rows_list1, Rows rows_list2 ->
          Expr.Mat {
                mat = Rows (List.map2 (fun (r1) (r2)-> add_two_rows r1 r2) rows_list1 rows_list2)
                num_row = a_row.num_row
                num_col = b.num_col
                col_given = false
            }
        |_ -> failwith "Unhandled error"      
    | true, true -> 
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a.mat, b.mat with
        |Cols cols_list1, Cols cols_list2 ->
          Expr.Mat {
                mat = Cols (List.map2 (fun (r1) (r2)-> add_two_cols r1 r2) cols_list1 cols_list2)
                num_row = a.num_row
                num_col = b.num_col
                col_given = true
            }
        |_ -> failwith "Unhandled error"      
  |_,_-> 
    failwith "Error: can only multiply matrices"
       
let sub_two_rows (Row row1) (Row row2) =
    Row (List.map2 (fun (Num a) (Num b) -> Num(a-b)) row1 row2)

let sub_two_cols (Col col1) (Col col2) =
    Col (List.map2 (fun (Num a) (Num b) -> Num(a-b)) col1 col2)

let matMinus m1 m2 =
  
  match m1,m2 with
  | Mat a, Mat b ->
    match a.col_given, b.col_given with 
    | false, false   ->
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a.mat, b.mat with
        |Rows rows_list1, Rows rows_list2 ->
          Expr.Mat {
                mat = Rows (List.map2 (fun (r1) (r2)-> sub_two_rows r1 r2) rows_list1 rows_list2)
                num_row = a.num_row
                num_col = b.num_col
                col_given = false
            }
        |_ -> failwith "Unhandled error"      
    | false, true  -> 
      let b_row = col_to_row (Mat b)
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b_row.num_row
      let colCount2 = b_row.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a.mat, b_row.mat with
        |Rows rows_list1, Rows rows_list2 ->
          Expr.Mat {
                mat = Rows (List.map2 (fun (r1) (r2)-> sub_two_rows r1 r2) rows_list1 rows_list2)
                num_row = a.num_row
                num_col = b_row.num_col
                col_given = false
            }
        |_ -> failwith "Unhandled error" 
    | true, false  -> 
      let a_row = col_to_row (Mat a)
      let rowCount1 = a_row.num_row
      let colCount1 = a_row.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a_row.mat, b.mat with
        |Rows rows_list1, Rows rows_list2 ->
          Expr.Mat {
                mat = Rows (List.map2 (fun (r1) (r2)-> sub_two_rows r1 r2) rows_list1 rows_list2)
                num_row = a_row.num_row
                num_col = b.num_col
                col_given = false
            }
        |_ -> failwith "Unhandled error"      
    | true, true -> 
      let rowCount1 = a.num_row
      let colCount1 = a.num_col
      let rowCount2 = b.num_row
      let colCount2 = b.num_col
      if not (rowCount1 = rowCount2) || not (colCount1 = colCount2) then 
        failwith "Cannot add matrices with different dimensions"
      else
        match a.mat, b.mat with
        |Cols cols_list1, Cols cols_list2 ->
          Expr.Mat {
                mat = Cols (List.map2 (fun (r1) (r2)-> sub_two_cols r1 r2) cols_list1 cols_list2)
                num_row = a.num_row
                num_col = b.num_col
                col_given = true
            }
        |_ -> failwith "Unhandled error"      
  |_,_-> 
    failwith "Error: can only multiply matrices"

let is_matrix (e: Expr) : bool =
    match e with
    | Mat m ->
        match m.mat with
        | Rows rows ->
            List.length rows = m.num_row &&
            List.forall (fun (Row nums) -> List.length nums = m.num_col) rows
        | Cols cols ->
            List.length cols = m.num_col &&
            List.forall (fun (Col nums) -> List.length nums = m.num_row) cols
    | _ -> false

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
 | Assignment (e1, e2) -> "Assignment(" + (prettyprint e1) + ", " + (prettyprint e2) + ")"
 | Variable v -> "Variable(" + v + ")"
 | Sequence (lhs,rhs) -> "should not get here"

let rec eval (e: Expr)(env: Env) : Expr * Env =
    match e with
    | Mat matrix1 -> 
      if is_matrix e then
        Mat matrix1, env
      else 
        failwith "One of the inputted matrices is not an actual matrix"
    | PlusMinus (lhs,rhs,true) ->
        // eval lhs + eval rhs
        let lres, env1 = eval lhs env
        let rres, env2 = eval rhs env1
        
        matPlus lres rres,env2
    | PlusMinus (lhs,rhs,false) ->
        // eval lhs + eval rhs
        let lres, env1 = eval lhs env
        let rres, env2 = eval rhs env1
        
        matMinus lres rres, env2
    | Mult (lhs,rhs) ->
        // eval lhs + eval rhs
        let lres, env1 = eval lhs env
        let rres, env2 = eval rhs env1

        matMult lres rres, env2
    | Transpose (inside) ->
      let m, env1 = eval inside env
      let transposed = transpose m
      transposed, env1 
    | Variable v -> 
      if env.ContainsKey v then
        let value = env[v]
        value, env
      else
        printfn "error: undefined variable"
        exit 1
    | Assignment (lhs, rhs) -> 
      match lhs with
      | Variable v ->
        let rhsr, env1 = eval rhs env
        let env2 = env1.Add (v, rhsr)
        rhsr, env2
      | _ -> 
        printfn "error: left side must be variable"
        exit 1
    | Sequence (lhs, rhs) ->
        let lres, env1 = eval lhs env
        eval rhs env1