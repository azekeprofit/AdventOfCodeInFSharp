module Day6Year2026
open Common
open FSharpPlus

let parseLinks data=
    seq{
    for line in splitLines data do
    match line|>splitBy [|"-"|]|>Seq.toList with
    | [ Number first; CommaSeparatedNumbers seconds ] ->
        for second in seconds do
            first,second
    | _ -> failwith " Wrong input data!" }

let mapAddToSet map key item=
    let newSet=
        match map|>Map.tryFind key with
            | Some set -> set
            | None -> Set.empty
        |>Set.add item
    map|>Map.add key newSet

let connectBoth map (a,b)=mapAddToSet (mapAddToSet map a b) b a

let rec insides layering depth links=
    let deeper=
        links
        |>Seq.fold connectBoth Map.empty
        |>Map.filter(fun k v-> Set.count v=4)

    if deeper|>Map.count=1 then Map.keys deeper|>Seq.head
    else seq{
            for KeyValue(first,connections) in deeper do
                layering depth first
                for second in connections do
                    if deeper|>Map.containsKey second then
                        first,second }
        |>insides layering (depth+1)

let part1 data=
    let links=parseLinks data
    links|>insides (fun _->ignore) 0

let Puzzle()=
    part1 Day6Year2026Inputs.data
