module Day6Year2026
open Common
open FSharpPlus
open System.Collections.Generic

type point=Point of int
let parseLinks data=
    seq{
    for line in splitLines data do
    match line|>splitBy [|"-"|]|>Seq.toList with
    | [ Number first; CommaSeparatedNumbers seconds ] ->
        for second in seconds do
            Point first,Point second
    | _ -> failwith " Wrong input data!" }

let mapAddToSet map key item=
    let newSet=
        match map|>Map.tryFind key with
            | Some set -> set
            | None -> Set.empty
        |>Set.add item
    map|>Map.add key newSet

let connectBoth map (a,b)=mapAddToSet (mapAddToSet map a b) b a

let dig deeper=
    seq{
    for KeyValue(first,connections) in deeper do
    for second in connections do
    if deeper|>Map.containsKey second then
        first,second }

let rec insides links=
    let deeper=
        links
        |>Seq.fold connectBoth Map.empty
        |>Map.filter(fun k v-> v.Count=4)

    if deeper|>Map.count=1 then Map.keys deeper|>Seq.head
    else dig deeper|>insides

let part1 data=
    let links=parseLinks data
    let Point(id)=insides links
    id

let fillCoords data=
    let links=parseLinks data
    let all=
        links
        |>Seq.fold connectBoth Map.empty

    let corners=all|>Map.filter(fun k v->v.Count=2)|>Map.keys
    let corner=Seq.head corners
    let otherCorners=Seq.tail corners|>Set.ofSeq
    let walls=all|>Map.filter(fun k v->v.Count=3)|>Map.keys|>Set.ofSeq
    let coords=Dictionary<point,int*int>()

    let rec fillFirstRow x start=
        seq{
            yield start
            coords[start]<-x,0
            match all|>Map.tryFind start with
            | Some pointsSet ->
                match Set.intersect pointsSet walls|>Seq.filter(coords.ContainsKey>>not)|>Seq.tryHead with
                | Some nextPoint ->
                    yield! fillFirstRow (x+1) nextPoint
                | None ->
                    match Set.intersect pointsSet otherCorners|>Seq.tryHead with
                    | Some lastCorner ->
                        coords[lastCorner]<-x+1,0
                        yield lastCorner
                    | None -> ()
            | None -> () }

    let firstRow=corner|>fillFirstRow 0|>List.ofSeq

    let rec fill y row=
        if row|>List.isEmpty|>not then
            [ let mutable x=0
              for point in row do
                match all[point]|>Set.filter(coords.ContainsKey>>not)|>Seq.tryHead with
                | Some lowerCell ->
                    lowerCell
                    coords[lowerCell]<-x,y
                    x<-x+1
                | None -> () ]
            |>fill (y+1)

    fill 1 firstRow
    coords
let div a b=if b=0 then float 0 else float a/float b



let part2 data points targetId=
    let coords=fillCoords data
    let getTargetPointCoord (aX,aY) (bX,bY) x y=
        let step=(aX-bX)/(x coords[Point 1]-x coords[Point 2])
        let first=coords[Point 1]
        let second=coords[Point 2]
        let third=coords[Point 3]
        let target=coords[Point targetId]
        printfn "%A %A %A %A" first second third target
        for i in 0..2 do
            printf "(%i %i) " (points|>List.item i|>x) (points|>List.item i|>y)
        printfn ""
        aX+(x target-x first)*step,aY+(y target-y first)*step

    let x,y=getTargetPointCoord (points|>List.item 0)  (points|>List.item 1) fst snd
    ()



let Puzzle()=
    part2 Day6Year2026Inputs.example Day6Year2026Inputs.pointsPosExample 7
    part2 Day6Year2026Inputs.data Day6Year2026Inputs.pointPos 2026
