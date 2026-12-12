module Common
open FSharpPlus

let splitBy delims text=
    String.split delims text
            |>Seq.filter(fun s -> String.length s>0)

let splitLines=splitBy [| "\r\n"; "\n"; "\r" |]
let splitBySpaces=splitBy [| " " |]

let wrap openBracket closeBracket token=
    let len=String.length token
    if token[0]<>openBracket then None
    elif token[len-1]<>closeBracket then None
    else token.Substring(1,len-2) |>Some

let (|Wrap|_|)=wrap
let (|Number|_|)=tryParse<int>

let (|CommaSeparatedNumbers|_|) s=
    let items=s|>String.split [|","|]
    let len=Seq.length items
    if len=0 then None else
    let result=
        items
        |>Seq.choose tryParse<int>
        |>Seq.toArray
    if result.Length<>len then None
    else Some result

let groupSeqIntoMap seq=
    seq
    |>Seq.groupBy fst
    |> Seq.map (fun (key, group) ->
          key, group|>Seq.map snd|>Array.ofSeq)
    |> Map.ofSeq
