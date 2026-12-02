module Day2Year2026

let sequence="roygbv"
let len=sequence.Length

let parse (data:string)=
    seq{
    for char in data do
    match sequence.IndexOf char with
    | -1 -> failwith "Incorrect input data"
    |  _ as op -> op }

let move (distance,current) op=
    match op-current with
    | diff when diff>0 -> distance+diff,op
    | diff when diff<0 -> distance+len+diff,op
    | _ -> distance+len,op
let part1 data=
    parse data
    |>Seq.fold move (0,0)
    |>fst

let Puzzle()=
    part1 Day2Year2026Inputs.data
