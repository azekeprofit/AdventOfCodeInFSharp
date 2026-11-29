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

type joltageCheckResult=Overjoltage | JustRight | Underjoltage

let checkJoltage bank joltage buttons=
    let sums=joltage|>Array.length|>Array.zeroCreate

    seq{
        for i in 0..Array.length bank-1 do
            let digit=bank|>Array.item i
            if digit<>0 then
                let button=buttons|>Array.item i
                for pos in 0..Array.length button-1 do
                    let bPos=button[pos]
                    let newDigit=sums[bPos]+digit
                    sums[bPos]<-newDigit
                    if newDigit>joltage[bPos] then
                        printfn "%A" bank
                        printfn "%A" sums
                        printfn "--"
                        Overjoltage
        if sums=joltage then JustRight else Underjoltage
    } |>Seq.item 0

let rec incrementWithJoltage bank step joltage buttons=
    // printfn "%A" bank
    let digit=bank|>Array.item step
    match checkJoltage bank joltage buttons with
        | Underjoltage ->
            bank[step]<-digit+1
            incrementWithJoltage bank 0 joltage buttons
        | Overjoltage ->
            bank[step]<-0
            let nextStep=step+1
            if nextStep>=(buttons|>Array.length) then None else
                bank[nextStep]<-bank[nextStep]+1
                incrementWithJoltage bank nextStep joltage buttons
        | JustRight ->
            Some(bank|>Array.sum)

let part2 data=
        seq{
        for _,buttons,joltage in parseLines data do
            let bank=Array.zeroCreate buttons.Length
            match incrementWithJoltage bank 0 joltage buttons with
                | None -> failwith "Solution not found"
                | Some min -> min
        } |>Seq.sum


let Puzzle()=
    part2 Day10Year2025Inputs.example
