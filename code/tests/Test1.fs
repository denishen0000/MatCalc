namespace tests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open Parser
open AST 
open Evaluator
[<TestClass>]
type Test1 () =
    let rec findSlnDirectory (dir: string) : string =
      let slnFiles = System.IO.Directory.GetFiles(dir, "*.sln")
      if slnFiles.Length > 0 then dir
      else
          let parent = System.IO.Directory.GetParent(dir)
          if obj.ReferenceEquals(parent, null) then
              raise (System.Exception(sprintf "Failed to locate .sln file starting from %s" dir))
          else
              findSlnDirectory parent.FullName

    let readTestFile (filename: string) : string =
      let cwd = System.IO.Directory.GetCurrentDirectory()
      let slnDir = findSlnDirectory cwd
      let path = System.IO.Path.Combine(slnDir, "tests", "testdata", filename)
      if System.IO.File.Exists(path) then
          System.IO.File.ReadAllText(path)
      else
          raise (System.IO.FileNotFoundException(sprintf "Test file not found at expected location: %s" path))
    
    [<TestMethod>]
    member this.SimpleParsingRow () =
        let input = "row{1,0}"
        let result = parse input
        match result with 
        | Some actual_ast ->
            let expected_ast = Mat { mat = Rows [Row [Num 1; Num 0]];num_row = 1;num_col = 2;col_given = false }
            let same = actual_ast = expected_ast
            Assert.IsTrue(same)
        | None -> Assert.IsTrue(false);

    [<TestMethod>]
    member this.SimpleParsingMatrix () =
        let input = "row{1,0,0}row{1,1,1}row{1,1,1}"
        let result = parse input
        match result with 
        | Some actual_ast ->
            let expected_ast = Mat { mat = Rows[Row [Num 1; Num 0; Num 0]; Row [Num 1; Num 1; Num 1];Row [Num 1; Num 1; Num 1]];num_row = 3;num_col = 3;col_given = false }
            let same = actual_ast = expected_ast
            Assert.IsTrue(same)
        | None -> Assert.IsTrue(false);

    [<TestMethod>]
    member this.SimplePLusMinusParse() =
        let input = "row{1,0}row{0,1}+row{1,0}row{0,1}"
        let result = parse input
        match result with 
        | Some actual_ast ->
            let expected_ast = PlusMinus(Mat { mat = Rows [Row [Num 1; Num 0]; Row [Num 0; Num 1]];num_row = 2;num_col = 2;col_given = false },Mat { mat = Rows [Row [Num 1; Num 0]; Row [Num 0; Num 1]];num_row = 2;num_col = 2;col_given = false }, true)
            let same = actual_ast = expected_ast
            Assert.IsTrue(same)
        | None -> Assert.IsTrue(false);

    [<TestMethod>]
    member this.ComplexPLusMinusParse() =
        let input = "row{1,0}row{0,1}-row{1,0}row{0,1}+row{2,0}row{2,0}"
        let result = parse input
        match result with 
        | Some actual_ast ->
            let expected_ast = PlusMinus(PlusMinus(Mat { mat = Rows [Row [Num 1; Num 0]; Row [Num 0; Num 1]];num_row = 2;num_col = 2;col_given = false },Mat { mat = Rows [Row [Num 1; Num 0]; Row [Num 0; Num 1]];num_row = 2;num_col = 2;col_given = false }, false),Mat { mat = Rows [Row [Num 2; Num 0]; Row [Num 2; Num 0]];num_row = 2;num_col = 2;col_given = false }, true)
            let same = actual_ast = expected_ast
            Assert.IsTrue(same)
        | None -> Assert.IsTrue(false);
    

    [<TestMethod>]
    member this.Eval01_Plus() =
        let input = readTestFile "01-plus.matcalc"
        let result = parse input
        match result with 
        | Some actual_ast ->
            let expected_res = (Mat { mat = Rows [Row [Num 2; Num 0]; Row [Num 2; Num 0]];num_row = 2;num_col = 2;col_given = false })
            let actual_res = eval actual_ast Map.empty
            let real_res,_= actual_res
            let same = real_res = expected_res
            Assert.IsTrue(same)
        | None -> Assert.IsTrue(false);
    
    [<TestMethod>]
    member this.End_to_End_01_Seq() =
        let input = readTestFile "02-seq.matcalc"
        let result = parse input
        match result with 
        | Some actual_ast ->
            let expected_res = (Mat { mat = Rows [Row [Num 2]]; num_row = 1; num_col = 1; col_given = false })
            let actual_res = eval actual_ast Map.empty
            printfn "%A" expected_res
            let real_res,_= actual_res
            printfn "%A" real_res
            let same = real_res = expected_res
            Assert.IsTrue(same)
        | None -> Assert.IsTrue(false);

    [<TestMethod>]
    member this.End_to_End_02_Var() =
        let input = readTestFile "03-var.matcalc"
        let result = parse input
        match result with 
        | Some actual_ast ->
            let expected_res: Expr = (Mat { mat = Rows [Row [Num 3; Num 0]; Row [Num 0; Num 3]]; num_row = 2; num_col = 2; col_given = false })
            let actual_res = eval actual_ast Map.empty
            let real_res,_= actual_res
            let same = real_res = expected_res
            Assert.IsTrue(same)
        | None -> Assert.IsTrue(false);