open System
open Combinator
open Parser
open AST
open Evaluator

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
  | Some ast -> 
    let res = eval ast Map.empty 
    printfn "%A" res
    let a,b = res
    let pretty = prettyprint a
    printfn "%s" pretty
  | None -> printfn "Invalid matcalc!"
  0
