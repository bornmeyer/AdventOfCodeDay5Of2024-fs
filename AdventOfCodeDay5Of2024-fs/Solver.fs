module Solver

open System.IO
open Shared

let transformRules (rules:string list) =
    let convertedRules = 
        rules 
        |> List.map(fun x -> x.Split("|"))
        |> List.map(fun x -> (x[0] |> int, x[1] |> int))
    (Map.empty, convertedRules) ||> List.fold(fun acc (key, value) -> acc |> add key value)

let tranformRulesInvert (rules:string list) =
    let convertedRules = 
        rules 
        |> List.map(fun x -> x.Split("|"))
        |> List.map(fun x -> (x[1] |> int, x[0] |> int))
    (Map.empty, convertedRules) ||> List.fold(fun acc (key, value) -> acc |> add key value)

type Page = 
    | Valid of int * int list
    | Invalid of int * int list
    with
        member x.Value =
            match x with
            | Valid (p, _) -> p
            | Invalid (p, _) -> p

        member x.Rules = 
            match x with
            | Valid (_, p) -> p
            | Invalid (_, p) -> p

let wrapPageResult (page:int) (isValid:bool) rules : Page = 
    let r = 
        match rules with
        | Some x -> x
        | None -> []
    if isValid then Valid (page, r) else Invalid (page, r)

let checkSingleUpdate (preceding: int list) (rules:int list) =
    preceding |> List.forall(fun x -> rules |> List.contains(x) = false)

[<TailCall>]
let rec checkUpdate (update: int list) (rules: Map<int, int list>) index acc =
    let head = update |> List.item index
    let isValid =
        if (rules |> Map.containsKey head) then
            checkSingleUpdate update[0 .. index] rules[head] 
        else
            index = ((update |> List.length) - 1)
    
    let next = 
        if (index + 1) < (update |> List.length) then
            checkUpdate update rules (index + 1) 
        else 
            fun x -> x |> List.map(fun (k, h) -> wrapPageResult h k (rules |> Map.tryFind(h))), x |> List.forall(fun (c, _) -> c)
    next (acc @ [(isValid, head)])
    
let findMiddle ((update:Page list), _) =
    let middleIndex = truncate(((update |> List.length) |> float) / 2.0) |> int
    match update |> List.item middleIndex with
    | Valid (p, _) -> p
    | Invalid (p, _) -> p
    
let findInvalid (pages:Page list) index rules =  
    seq {0..index} |> List.ofSeq |> List.tryFind(fun j -> rules |> List.contains pages[j].Value)  

let innerSort (pages:Page list) rules index =
    match findInvalid pages index rules with
    | None -> None
    | Some x -> Some( pages[0 .. x-1] @ [pages[index]] @ pages[x .. index-1] @ pages[(index + 1) ..])

[<TailCall>]
let rec sort' index (alreadySorted:Page list) (pages:Page list)  =    
    let reordered : Page list option =
        seq{0 .. ((pages |> List.length) - 1)} 
        |> List.ofSeq
        |> List.tryPick(fun i -> innerSort pages ((pages |> List.item(i)).Rules) i)

    let (callback, orderedPages) = 
        match reordered with
        | None -> (fun x -> x), alreadySorted
        | Some x -> (sort' (index + 1) x), x
    callback orderedPages 

let sort pages = sort' 0 [] pages

let solve updates rules = 
    let allCheckedUpdates = 
        updates
        |> List.map(fun x -> checkUpdate x rules 0 [])

    let sumValidUpdates = 
        allCheckedUpdates
        |> List.filter(fun (_, x) -> x)
        |> List.map(findMiddle)
        |> List.sum

    let sumInvalidUpdates = 
        allCheckedUpdates
        |> List.filter(fun (_, x) -> false = x)
        |> List.map(fun (x, _) -> x)
        |> List.map(sort)
        |> List.map(fun x -> findMiddle ((x), false))
        |> List.sum


    sumValidUpdates, sumInvalidUpdates
   