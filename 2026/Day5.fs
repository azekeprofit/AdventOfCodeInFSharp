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
        |>Seq.choose (function Some Backspace -> None | other -> other) // remove Backspace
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
    | Backspace -> None     // pass over backspaces because backspace can only occur as the last operation

let rec next value step ops maxDepth calc=
    seq{
    if step<=maxDepth then
        for op in 0..Array.length ops-1 do
            match calc value (ops|>Array.item op) with
            | None -> ()
            | Some nextValue->
                yield nextValue
                if step<maxDepth then    // if space allows
                    yield nextValue/10UL // add extra entry for final Backspace
                yield! next nextValue (step+1) ops maxDepth calc }

let part1 data=
    let ops=parseOps data

    next 0UL 1 ops 3 calc
    |>Set.ofSeq
    |>Seq.sum

let calcWithLimit max n op=
    match calc n op with
    | Some n when n<max -> Some n
    | _ -> None

let part2 data=
    let ops=parseOps data

    next 0UL 1 ops 11 (calcWithLimit 100_000UL)
    |>Seq.map(function n when n<10_000UL -> n | _ -> 0UL)
    |>Set.ofSeq
    |>Seq.sum


let Puzzle()=
    part2 Day5Year2026Inputs.example
