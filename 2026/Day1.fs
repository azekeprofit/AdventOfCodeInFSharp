module Day1Year2026
open Common
open FSharpPlus

let lines data= seq {
    for line in splitLines data do
    match line|> tryParse<int> with
        | Some n -> n
        | _ -> failwith "Wrong input number format" }

let countNumbers totals n=
    let newCount=match totals|>Map.tryFind n with None -> 1 | Some count->count+1
    totals|>Map.add n newCount




let most3Totals sortDirection data=
    let totals=lines data|>Seq.fold countNumbers Map.empty
    totals
    |>Map.toSeq
    |>sortDirection snd
    |>Seq.map fst
    |>Seq.take 3
    |>Seq.reduce (*)

let part1=most3Totals Seq.sortByDescending

let part2=most3Totals Seq.sortBy

let Puzzle()=
    part2 Day1Year2026Inputs.data
