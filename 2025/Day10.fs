module Day10Year2025
open Common
open FSharpPlus

let wrap openBracket closeBracket inside token=
    let len=String.length token
    if token[0]<>openBracket then None
    elif token[len-1]<>closeBracket then None
    else Some(inside(token.Substring(1,len-2)))

let (|ParseIndicators|)=
    wrap '[' ']' (Seq.map(function
            | '#' -> true
            | '.' -> false
            | _ -> failwith "Incorrect indicator value"))

let parseNumbers list=
    let items=list|>String.split [|","|]
    let len=Seq.length items
    let result=
        items
        |>Seq.choose tryParse<int>
        |>Seq.toArray
    if result.Length<>len then failwith "Wrong number format inside list"
    else result, len

let Button=wrap '(' ')' parseNumbers
let Joltage=wrap '{' '}' parseNumbers

let (|ButtonsAndJoltage|) rest=
    let last=Seq.length(rest)-1
    let items=rest|>Seq.choosei(fun i-> if i=last then Joltage else Button)
    let buttons=
        items
        |>Seq.take last
        |>Seq.map fst
        |>Seq.toArray
    buttons,Seq.last items


let parseLines data=seq{
    for line in splitLines data do
        let tokens=splitBySpaces line|>Seq.toList
        match tokens with
        | ParseIndicators(Some display) :: ButtonsAndJoltage(buttons,(joltage,joltLen)) ->
            if Seq.length display<>joltLen then failwith "Number of joltage values doesn't correspond to number of indicators"
            let target,_=
                display
                |>Seq.fold (fun (sum,positional) digit->
                (if digit then sum+positional else sum), positional*2) (0,1)
            target,buttons,joltage
        | _ -> failwith "Wrong input data" }


let rec increment bank step maxDigit maxDepth=
    if step>=maxDepth then false else
        let digit=bank|>Array.item step
        if digit<maxDigit then
            bank[step]<-digit+1
            true
        else
            bank[step]<-0
            increment bank (step+1) maxDigit maxDepth


let checkDisplay bank binary target=
    seq{
    let result,bits,_=
        bank
        |>Seq.fold(fun (acc,bits,pos) i->
        if i%2=1 then (binary|>Array.item pos)^^^acc,bits+1,pos+1
        else acc,bits,pos+1) (0,0,0)
    if result=target then bits }

let part1 data=
    seq{
    for target,buttons,_ in parseLines data do
        let binary=
            buttons
            |>Seq.map(
                Seq.map(pown 2)
                >>Seq.sum)
            |>Seq.toArray

        let bank=Array.zeroCreate binary.Length
        seq{
        while increment bank 0 1 binary.Length do
            yield! checkDisplay bank binary target }
        |>Seq.min
    }|>Seq.sum

type joltageCheckResult=TooManyPresses | Overjoltage | JustRight | Underjoltage

let calcJoltage bank joltage buttons currentMin=
    match currentMin with
    | Some min when Array.sum bank>min -> None
    | _ ->
    seq{
        let sums=joltage|>Array.length|>Array.zeroCreate
        for i in 0..Array.length bank-1 do
            let digit=bank|>Array.item i
            if digit<>0 then
                let button=buttons|>Array.item i
                for pos in 0..Array.length button-1 do
                    let bPos=button[pos]
                    let newDigit=sums[bPos]+digit
                    if joltage[bPos]<newDigit then None
                    sums[bPos]<-newDigit
        Some sums
    }|>Seq.head

let rec incrementWithJoltage (bank:int array,currentMin:int option) step maximums joltage buttons=
    if step>=(buttons|>Array.length) then None else
        bank[step]<-bank[step]+1
        match calcJoltage bank maximums buttons currentMin with
            | Some sums ->

                if sums=joltage then
                    let result=Array.sum bank

                    // printfn "%A" bank
                    // printfn "%i" result
                    match currentMin with None -> Some result | Some oldMin -> min oldMin result |>Some
                else
                    incrementWithJoltage (bank,currentMin) 0 maximums joltage buttons
            | None ->
                bank[step]<-0
                incrementWithJoltage (bank,currentMin) (step+1) maximums joltage buttons

let part2 data=
    seq{
    for _,buttons,joltage in parseLines data do

        let indicators=
            seq{
            for i, button in buttons|>Seq.indexed do
                for indicator in button do
                    indicator, i
            }|>Seq.groupBy fst
            |> Seq.map (fun (key, group) ->
                  key, group|>Seq.map snd|>Array.ofSeq)
            |> Map.ofSeq


        printfn "%A" indicators
        let result=
            seq{
            let bank=Array.zeroCreate buttons.Length
            let mutable currentMin=None
            while true do
                currentMin<-incrementWithJoltage (bank,currentMin) 0 joltage joltage buttons
                currentMin }
            |>Seq.takeWhile _.IsSome
            |>Seq.min
        match result with None -> failwith "No solution" | Some r->r
    } |>Seq.sum


let Puzzle()=
    part2 Day10Year2025Inputs.example
