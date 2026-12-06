module Common
open FSharpPlus

let splitBy delims text=
    String.split delims text
            |>Seq.filter(fun s -> String.length s>0)

let splitLines=splitBy [| "\r\n"; "\n"; "\r" |]
let splitBySpaces=splitBy [| " " |]

let wrap openBracket closeBracket inside token=
    let len=String.length token
    if token[0]<>openBracket then None
    elif token[len-1]<>closeBracket then None
    else inside(token.Substring(1,len-2)) |>Some
