module Day5Year2026
open Common
open FSharpPlus

let (|Number|_|)=tryParse

type button=Append of int | Multi of int | Div of int | ReplaceDigit of char*char | Octal | Backspace | NoOp

let (|Operation|_|) (s:string)=
    match s[0],s.Substring 1 with
    | '*', Number n -> Some(Multi n)
    | '/', Number n -> Some(Div n)
    | _ -> None

let (|ReplaceArrow|_|) (s:string)=
    match s.Split "->" with
    | [|Number a; Number b|] when a<10 && b<10 -> Some(ReplaceDigit(char(int '0'+a),char(int '0'+b)))
    | _ -> None

let parse=function
        | "oct" -> Octal
        | "bksp" -> Backspace
        | Number n -> Append n
        | Operation b -> b
        | ReplaceArrow r-> r
        | _ -> failwith "Wrong input!"

let calc n=function
    | NoOp -> None
    | Append a -> Some(n*10+a)
    | Multi a -> Some(n*a)
    | Div a -> if a<>0 then Some(n/a) else None
    | Octal ->
        let s=sprintf "%o" n
        tryParse<int> s
    | ReplaceDigit(a,b)->
        let s=sprintf "%i" n
        tryParse<int>(s.Replace(a,b))
    | Backspace ->
        let s=sprintf "%i" n
        tryParse<int>(s.Substring(0,s.Length-1))

let rec sequence value bank ops len=
    let op=ops|>Array.item(bank%len)
    let remainder=bank/len
    match calc value op with
    | None -> None
    | Some nextValue ->
        if remainder=0 then
            Some nextValue
        else sequence nextValue remainder ops len

let part1 data=
    let ops=
        splitBySpaces data
        |>Seq.map(wrap '[' ']' parse)
        |>Seq.choose id
        |>Seq.append [NoOp]
        |>Seq.toArray

    let len=ops|>Array.length

    let max=(pown len 3)-1
    seq{
    for bank in 0..max do
        match sequence 0 bank ops len with
        | Some result -> result
        | None -> () }
    |>Set.ofSeq
    |>Seq.sum
     // |>Seq.toArray
     // |>printfn "%A"


let Puzzle()=
    part1 Day5Year2026Inputs.data
