module Shared

open System.IO

let add key value map =
    if Map.containsKey key map then        
        map |> Map.add key ([value] @ (map[key]))
    else 
        map |> Map.add key [value]



let transformUpdates (update:string) = 
    update.Split ","
    |> Array.map(fun x -> x |> int)
    |> List.ofArray

let prepareInput path rulesTransformer =  
    let lines = File.ReadAllLines(path) |> Seq.toList
    (lines 
    |> List.takeWhile(fun x -> x <> "") 
    |> List.filter(fun x -> x <> "") 
    |> rulesTransformer, 
    lines 
    |> List.skipWhile(fun x -> x <> "") 
    |> List.filter(fun x -> x <> "") 
    |> List.map transformUpdates
    )