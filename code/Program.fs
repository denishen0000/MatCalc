
open Parser
open Evaluator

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