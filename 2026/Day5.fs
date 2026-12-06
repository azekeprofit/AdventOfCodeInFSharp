module Day5Year2026
open Common
open FSharpPlus
open Microsoft.FSharp.Core.Operators.Checked

let (|Number|_|)=tryParse

type button=Append of int | Multi of int | Div of int | ReplaceDigit of char*char | Octal | Backspace | NoOp

let (|Operation|_|) (s:string)=
    match s[0],s.Substring 1 with
    | '*', Number n -> Multi n |>Some
    | '/', Number n -> Div n |>Some
    | _ -> None

let (|Arrow|_|) (s:string)=
    match s.Split "->" with
    | [|Number a; Number b|] when a<10 && b<10 -> ReplaceDigit(char(int '0'+a),char(int '0'+b)) |>Some
    | _ -> None

let parse=function
        | "oct" -> Octal
        | "bksp" -> Backspace
        | Number n -> Append n
        | Operation b -> b
        | Arrow r-> r
        | _ -> failwith "Wrong input!"

let parseOps data=
    let ops=
        splitBySpaces data
        |>Seq.map(wrap '[' ']' parse)
        |>Seq.choose (function Some Backspace -> None | other -> other)
        |>Seq.append [NoOp] // we need NoOp as ops[0], so sequence of operations ops[1], ops[1], .... doesn't collapse into ops[1]=0
        |>Seq.toArray
    ops,ops|>Array.length

let calc n=function
    | Append a -> n*10UL+uint64 a |>Some
    | Multi a -> n*uint64 a |>Some
    | Div a -> if a<>0 then n/uint64 a |>Some else None
    | Octal ->
        let s=sprintf "%o" n
        tryParse s
    | ReplaceDigit(a,b)->
        let s=sprintf "%i" n
        s.Replace(a,b)|>tryParse
    | Backspace     // pass over backspaces because backspace can only occur as the last operation
    | NoOp -> None

let rec sequence value bank ops len=
    let op= ops|>Array.item(bank%len)
    let remainder=bank/len
    match calc value op with
    | None -> None
    | Some nextValue ->
        if remainder=0 then
            Some nextValue
        else sequence nextValue remainder ops len

let part1 data=
    let ops,len=parseOps data
    let max=pown len 3-1
    let max2=pown len 2
    seq{
    for bank in 0..max do
        match sequence 0UL bank ops len with
        | None -> ()
        | Some n when bank<max2 -> // if sequence of operations has less than 2 digits
            n
            n/10UL  // manually add extra backspaced result
        | Some n -> n }
    |>Set.ofSeq
    |>Seq.sum
     // |>Seq.toArray
     // |>printfn "%A"

let part2 data=
    let ops,len=parseOps data
    let max=pown len 10-1
    printfn "%i" max
    seq{
    for bank in 0..max do
        match sequence 0UL bank ops len with
        | Some n when n<10000UL ->
            n
            n/10UL
        | Some n when n<100000UL -> n/10UL
        | _ -> () }
    |>Set.ofSeq
    |>Seq.length


let Puzzle()=
    part2 Day5Year2026Inputs.example
