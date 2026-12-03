module Day3Year2026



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
                    if grid[y][i]='#' && squareBottom<grid.Length && grid[squareBottom][i]='#' && leftCandidates|>Set.contains squareBottom then
                        // printfn "%i %i %i %i" y x i|>ignore
                        1 }
    |>Seq.sum
let Puzzle()=
    part1 Day3Year2026Inputs.data
