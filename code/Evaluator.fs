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


//just an attempt at REF, don't mind me!


//These three functions are the basic operations for Gausian elimination
//in a matrix, swap the rows i and j.
let rec swap_two_rows m (i: int) (j: int) =
  match m with
  | Mat a ->
    match a.col_given with //might not need to check this as it should be checked in REF
    | true -> failwith "Error: should not happen"
    | false -> //matrix is given in rows
      if i > a.num_row ||  j > a.num_row || i <= 0 || j <= 0 then
        failwith "Error: Can only swap rows within the matrix"
      else
        //actual implementation starts here:
        match a.mat with
        | Cols _ -> failwith "should not happen (issue: swap rows has cols)"
        | Rows rows -> 
          let tempi = List.item (i-1) rows
          let tempj = List.item (j-1) rows
          let newM = rows 
                     |> List.mapi (fun n x -> if n = i-1 then tempj else x) 
                     |> List.mapi (fun n x -> if n = j-1 then tempi else x)
          Expr.Mat {
              mat = Rows newM
              num_row = a.num_row
              num_col = a.num_col
              col_given = false
          }
  | _ -> failwith "Error: can only apply this to matrices" 


//multiply a row by a non-zero integer
let rec multiply_row_by_int m (target_row: int) (i: int) =
  if i = 0 then
    failwith "Error: cannot multiply a row by 0"
  else
    match m with
    | Mat a ->
      if target_row <= 0 || target_row > a.num_row then
        failwith "Error: row must be within the matrix"
      else
        match a.mat with
        | Rows rows ->
          let new_target_row = (List.item (target_row - 1) rows) 
                               |> (fun (Row a) -> a)
                               |> List.map (fun (Num a) -> (int a*i))
                               |> List.map (fun a -> Num a)
                               |> (fun a -> (Row a))
          let newM = rows |> List.mapi (fun n x -> if n = target_row-1 then new_target_row else x)
          Expr.Mat {
              mat = Rows newM
              num_row = a.num_row
              num_col = a.num_col
              col_given = false
          }
        | _ -> failwith "should not happen"
    | _ -> failwith "Error: This function can only be applied to a matrix"

//add/subtract a multiple of a row to a different row
let add_mult_of_row_to_diff_row m (applier: int) (applied: int) (value: int) =
  if value = 0 then
    failwith "Error: can not multiply rows by 0"
  else
    match m with
    | Mat a ->
      match a.mat with
      |Cols _ -> failwith "should not happen" //cols should not appear here
      |Rows rows ->
          let M_multiplied_applier = multiply_row_by_int m applier value
          match M_multiplied_applier with
          | Mat b ->
            match b.mat with
              | Rows rows' ->
                let applier_row = List.item (applier-1) rows'
                let applied_row = List.item (applied-1) rows
                let newM = rows 
                         |> List.mapi (fun n x -> if n = (applied-1) then (add_two_rows applier_row applied_row) else x) 
                Expr.Mat {
                  mat = Rows newM
                  num_row = a.num_row
                  num_col = a.num_col
                  col_given = false
                }
              | _ -> failwith "should not happen"
          | _ -> failwith "should not happen" 
    | _ -> failwith "Error: This function can only be applied to matrices"

//only works for cases where pivot (diagonal values) is never zero, 
//and currently is not recursive, so only gets the matrix one step closer
let rec row_echelon_form m =
  match m with
  | Mat a ->
    match a.col_given with //change all col cases to rows here
    | true -> 
      let row_m = col_to_row m
      row_echelon_form (Expr.Mat row_m)
    | false ->
      //start of actual REF logic implementation
      match a.mat with
      | Cols _ -> failwith "should not happen" 
      | Rows original_rows -> 
        let rows = original_rows |> List.map (fun (Row a) -> a) //we have a Num list list
        let pivot_row = rows.Head //Note, this only works in optimal cases
        let pivot = 
          match pivot_row.Head with
          |Num n -> n //finally, the pivot in int form!
        if pivot = 0 then //make sure we at least know if it's beyond the program's ability
          printfn "Sorry, the program does not support this yet"
          exit 1
        else 
          let prepped_row = pivot_row |> List.map (fun (Num n) -> Num (n/pivot)) //make the first element of pivot row 1
          let new_m = 
            match a.mat with
            | Rows a -> a |> List.mapi (fun n x -> if n <> 0 then (sub_two_rows x (Row (prepped_row))) else Row(prepped_row)) |> (fun a -> (Rows a))
            | Cols _-> failwith "should not happen"
          Expr.Mat{a with mat = new_m}
  | _ -> failwith "REF can only be operated on a matrix"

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
 | REF a -> prettyprint a

let rec eval (e: Expr)(env: Env) : Expr * Env =
    match e with
    | Mat matrix1 -> Mat matrix1, env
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
    | REF (inside) ->
      let m, env1 = eval inside env
      let REFed = row_echelon_form m
      REFed, env1 