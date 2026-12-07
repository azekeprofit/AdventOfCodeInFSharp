module Day5Year2026
open Common
open FSharpPlus
open Microsoft.FSharp.Core.Operators.Checked

let (|Number|_|)=tryParse

type button=Append of int | Multi of int | Div of int | ReplaceDigit of char*char | Octal | Backspace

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
        |>Seq.choose id
        |>Seq.toArray
    ops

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
    | Backspace -> n/10UL |>Some

let rec next value step ops maxDepth=
    seq{
    if step<=maxDepth then
        for op in 0..Array.length ops-1 do
            match calc value (ops|>Array.item op) with
            | None -> ()
            | Some nextValue->
                yield nextValue
                yield! next nextValue (step+1) ops maxDepth }

let part1 data=
    let ops=parseOps data

    next 0UL 1 ops 3
    |>Set.ofSeq
    |>Seq.sum

let rec nextWithLimit (value,set) step ops maxDepth maxN=
    if value>maxN || step>maxDepth then set else
        let mutable accumulator=set
        for op in 0..Array.length ops-1 do
            accumulator<-
            match calc value (ops|>Array.item op) with
            | Some nextValue when nextValue<maxN && set|>Set.contains nextValue|>not ->
                    nextWithLimit (nextValue,accumulator.Add nextValue) (step+1) ops maxDepth maxN
            | _ -> accumulator
        accumulator

let part2 data=
    let ops=parseOps data
    nextWithLimit (0UL,Set.empty) 1 ops 10000 10_000UL
    |>Seq.sum


let Puzzle()=
    part2 Day5Year2026Inputs.data
