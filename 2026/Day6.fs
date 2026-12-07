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
    |> Seq.toArray

let part1 data=
    let r=parseLinks data
    printfn "%A" r


let Puzzle()=
    part1 Day6Year2026Inputs.example
