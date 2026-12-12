module Day7Year2026
open Common
open FSharpPlus

type point=Point of int*int
type command=At of point | From of point*string | Between of string*string

let parse lines=
    seq{
    for line in Common.splitLines lines do
        match splitBySpaces line|>Seq.toList with
        | name :: "is" :: "at" :: CommaSeparatedNumbers c :: [] when c.Length=2 -> name,At(Point(c[0],c[1]))
        | name :: "is" :: CommaSeparatedNumbers c :: "from" :: from :: [] when c.Length=2 ->
            name,From(Point(c[0],c[1]),from)
            from,From(Point(-c[0],-c[1]),name)
        | name :: "is" :: "between" :: this :: "and" :: that :: [] -> name,Between(this,that)
        | _ -> failwith "Wrong input format" }
    |>groupSeqIntoMap

let rec find name callstack lines=
    let newstack=name :: callstack
    match lines|>Map.tryFind name with
    | None -> None
    | Some commands ->
        seq{
        for c in commands do
        match c with
            | At point -> Some point
            | From(point,this)  ->
                if callstack|>List.contains name
                then
                    // printfn "%A" newstack
                    None
                else
                    monad{
                    let! Point(x,y)=find this newstack lines
                    let (Point(dx,dy))=point
                    return Point(x+dx,y+dy) }
            | Between(this,that)->
                monad{
                let! Point(ax,ay)=find this newstack lines
                let! Point(bx,by)=find that newstack lines
                let dx,dy=abs(ax-bx)/2,abs(ay-by)/2
                return Point(dx+min ax bx,dy+min ay by) }
        }|>Seq.tryPick id


let export=function Some(Point(x,y))->x,y | None -> failwith "No solution"

let part1 data=
    parse data
    |>find "SHOVEL" []
    |>export

let part2 data=
    parse data
    |>find "X" []
    |>export



let Puzzle()=
     part2 Day7Year2026Inputs.data
