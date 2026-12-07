module Day6Year2026
open Common
open FSharpPlus

let parseLinks data=
    seq{
    for line in splitLines data do
        match line|>splitBy [|"-"|]|>Seq.toList with
        | [ Number first; CommaSeparatedNumbers(seconds,_) ] ->
        for second in seconds do
            first,second
        | _ -> failwith " Wrong input data!" }

let connect map a b=
    let added=
        match map|>Map.tryFind a with
        | Some set -> set
        | None -> Set.empty
        |>Set.add b
    map|>Map.add a added

let connectBoth map (a,b)=connect (connect map a b) b a

let rec insides links=
    let deeper=
        links
        |>Seq.fold connectBoth Map.empty
        |>Map.filter(fun k v-> Set.count v=4)

    if deeper|>Map.count=1 then Map.keys deeper|>Seq.head
    else seq{
            for KeyValue(first,connections) in deeper do
                for second in connections do
                    if deeper|>Map.containsKey second then
                        first,second }
        |>insides

let part1 data=
    let links=parseLinks data
    insides links

let Puzzle()=
    part1 Day6Year2026Inputs.data
