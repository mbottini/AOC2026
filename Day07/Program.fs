open Prelude
open FParsec

type Instruction =
    | Absolute of string * int * int
    | Relative of string * string * int * int
    | Between of string * string * string

let add (x1, y1) (x2, y2) = x1 + x2, y1 + y2

let diff (x1, y1) (x2, y2) = x2 - x1, y2 - y1

let neg (x, y) = -x, -y

let divideVec (x, y) n = x / n, y / n

let halfway c1 c2 = add c1 (divideVec (diff c1 c2) 2)

let pDigits: Parser<int, unit> = many1 digit |>> (System.String.Concat >> int)
let pLetters = many1 letter |>> System.String.Concat

let parseAbsolutePair = pDigits .>>. (pchar ',' >>. pDigits)

let parseSignedInt =
    let aux (c, n) =
        match c with
        | '-' -> -n
        | '+' -> n
        | _ -> failwith "this should never happen"

    pchar '+' <|> pchar '-' .>>. pDigits |>> aux

let parseRelativePair = parseSignedInt .>>. (pchar ',' >>. parseSignedInt)

let parseAbsolute =
    pLetters .>>. (pstring " is at " >>. parseAbsolutePair)
    |>> fun (s, (x, y)) -> Absolute(s, x, y)

let parseRelative =
    pLetters
    .>>. (pstring " is " >>. parseRelativePair)
    .>>. (pstring " from " >>. pLetters)
    |>> fun ((s1, (x, y)), s2) -> Relative(s1, string s2, x, y)

let parseBetween =
    pLetters
    .>>. (pstring " is between " >>. pLetters)
    .>>. (pstring " and " >>. pLetters)
    |>> fun ((s1, s2), s3) -> Between(s1, s2, s3)

let parseInstruction =
    [ parseAbsolute; parseRelative; parseBetween ] |> List.map attempt |> choice

let runParser p s =
    match run p s with
    | Success(r, _, _) -> r
    | _ -> failwith "parse error"

let parseLine s = runParser parseInstruction s

let getLabel instr =
    match instr with
    | Absolute(s, _, _) -> s
    | Relative(s, _, _, _) -> s
    | Between(s, _, _) -> s

let parseFile sq =
    Seq.map parseLine sq |> Seq.map (fun i -> getLabel i, i) |> Map.ofSeq

let getDependencies instr =
    match instr with
    | Absolute _ -> []
    | Relative(_, s, _, _) -> [ s ]
    | Between(_, s1, s2) -> [ s1; s2 ]

let dfs mp visited instr =
    let rec explore st visited instr =
        let label = (getLabel instr)

        if Set.contains label st then
            failwith "cycle detected"
        else if List.contains instr visited then
            visited
        else
            let st' = Set.add label st
            let deps = getDependencies instr |> List.map (fun i -> Map.find i mp)
            let visited' = List.fold (explore st') visited deps
            instr :: visited'

    explore Set.empty visited instr |> List.rev

let topoSort mp =
    let aux mp visited instr =
        try
            dfs mp visited instr
        with :? System.Collections.Generic.KeyNotFoundException ->
            visited

    Map.values mp |> foldl (aux mp) []


let buildAbsolute instrs =
    let aux mp instr =
        try
            match instr with
            | Absolute(s, x, y) -> Map.add s (x, y) mp
            | Relative(s1, s2, x, y) ->
                let c = Map.find s2 mp
                Map.add s1 (add c (x, y)) mp
            | Between(s1, s2, s3) ->
                let (c1, c2) = (Map.find s2 mp, Map.find s3 mp)
                Map.add s1 (halfway c1 c2) mp
        with :? System.Collections.Generic.KeyNotFoundException ->
            mp

    List.fold aux Map.empty instrs


let part1 mp =
    let shovelInstr = Map.find "SHOVEL" mp

    dfs mp [] shovelInstr
    |> buildAbsolute
    |> Map.find "SHOVEL"
    |> uncurry (sprintf "%d,%d")

let part2 mp =
    let xInstr = Map.find "DWPWBJ" mp

    dfs mp [] xInstr
    |> buildAbsolute
    |> Map.find "DWPWBJ"
    |> uncurry (sprintf "%d,%d")

[<EntryPoint>]
let main args =
    runner (parseFile >> part1) (parseFile >> part2) args
