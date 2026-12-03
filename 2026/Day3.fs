module Day3Year2026


type square=Square of (int*int) * (int*int) * (int*int) * (int*int)

let part1 data=
    let grid=
        Common.splitLines data
        |>Seq.toArray

    let candidates x y=
        if grid[y][x]='#' then
            seq{
            for j in y+1..grid.Length-1 do
                if grid[j][x]='#' then j }
            |>Set.ofSeq
        else Set.empty

    let lens=grid|>Seq.map String.length
    let cols=lens|>Seq.min
    if Seq.max lens<>cols then failwith "Inconsistent row lengths!"
    seq{
    for y in 0..grid.Length-1 do
        for x in 0..cols-1 do
            let leftCandidates=candidates x y
            if not leftCandidates.IsEmpty then
                for i in x+1..cols-1 do
                    let dist=i-x
                    let squareBottom=y+dist
                    if grid[y][i]='#'
                        && squareBottom<grid.Length && grid[squareBottom][i]='#'
                        && leftCandidates|>Set.contains squareBottom then
                        // printfn "%i %i %i %i" y x i|>ignore
                        1y }
    |>Seq.length

let part2 data=
    let points=
        let mutable y=0
        seq{
        for row in Common.splitLines data do
            let mutable x=0
            for char in row do
                match char with
                | '.' -> ()
                | '#' -> x,y
                | _ -> failwith "Wrong input data"
                x<-x+1
            y<-y+1 }|>Set.ofSeq

    // printfn "%A" points


    let mutable checkedSquares=Set.empty<square>
    seq{
    for a in points do
    for b in points do
    if a>b then
        for rotation in seq{1;-1} do
        let ax,ay=a
        let bx,by=b
        let cx=ax+rotation*(by-ay)
        let cy=ay+rotation*(ax-bx)
        let c=cx,cy
        let d=cx+(bx-ax),cy+(by-ay)
        let square=[a; b; c; d]|>List.sort
        let sqTuple=Square(square[0],square[1],square[2],square[3])
        if points.Contains c
        && points.Contains d
        && checkedSquares.Contains sqTuple|>not then
            1y
        checkedSquares<-checkedSquares.Add sqTuple
        }
    |>Seq.length


let Puzzle()=
    part2 Day3Year2026Inputs.data
