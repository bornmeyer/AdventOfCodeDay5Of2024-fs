let (rules, updates) = Shared.prepareInput "large_puzzle.txt" Solver.transformRules
Solver.solve updates rules |> printfn "%A"
