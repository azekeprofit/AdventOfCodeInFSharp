module Day4Year2026
let sequence="roygbv"

let (|ColourOfSequence|_|) (char:char)=
    if sequence.IndexOf char <> -1
    then Some char
    else None

type pattern=Dot | Colour of char | Unreconsilable
let reconsileChunks reconcileWith chunk=
    seq{
        for i in 0..Array.length reconcileWith-1 do
            let reconciled=reconcileWith|>Array.item i
            let char=match chunk|>Array.tryItem i with Some char->char | None -> '?'

            match char,reconciled with
            | '?', Dot  -> Dot
            | '?', Colour c -> Colour c
            | ColourOfSequence c, Dot -> Colour c
            | ColourOfSequence c1, Colour c2 -> if c1=c2 then Colour c1 else Unreconsilable
            | _, Unreconsilable -> Unreconsilable
            | _  -> failwith "Incorrect input!"  }
    |>Seq.toArray


let solve line=
    seq{
    for patternLen in 1..line|>String.length do
        seq{
        let mutable state=Array.create patternLen Dot
        for chunk in line|>Seq.chunkBySize patternLen do
            state<-reconsileChunks state chunk
            if state|>Array.exists _.IsUnreconsilable then None
        Some state.Length }
        |>Seq.item 0 }
    |>Seq.pick id

let part1 data=
     Common.splitLines data
     |>Seq.map solve
     |>Seq.sum

let part2 data=
     Common.splitLines data
     |>Seq.reduce (+)
     |>solve


let Puzzle()=
    part2 Day4Year2026Inputs.data
