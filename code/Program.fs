open Parser
[<EntryPoint>]
let main argv =
  let filename = argv.[0]
  let input = System.IO.File.ReadAllText filename
  let ast_maybe = parse input
  match ast_maybe with
  | Some ast -> printfn "%A" (ast)
  | None -> printfn "Invalid"
  0 // return an integer exit code