open Prelude

type Color =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
    | Any

let parseColor c =
    match c with
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
    | '?' -> Any
    | _ -> failwith "parse error"

let parseLine: string -> list<Color> = Seq.map parseColor >> Seq.toList
let parseFile: seq<string> -> seq<list<Color>> = Seq.map parseLine

let isEqual c1 c2 = c1 = c2 || c1 = Any || c2 = Any

let allColors = [ Red; Orange; Yellow; Green; Blue; Violet ]

let chunk n xs =
    let rec aux acc curr xs =
        match xs with
        | [] -> List.rev (List.rev curr :: acc)
        | x :: xs' when List.length curr >= n -> aux (List.rev curr :: acc) [ x ] xs'
        | x :: xs' -> aux acc (x :: curr) xs'

    aux [] [] xs

let slice n xs = chunk n xs |> List.map List.head

let rec drop n xs =
    if n = 0 then
        xs
    else
        match xs with
        | [] -> []
        | _ :: xs' -> drop (n - 1) xs'

let rec validSlice cs =
    match cs with
    | [] -> true
    | Any :: cs' -> validSlice cs'
    | c :: cs' -> List.forall (isEqual c) cs'

let hasPrefixN cs n =
    let length = List.length cs
    seq { 0 .. n - 1 } |> Seq.forall (fun i -> slice n (drop i cs) |> validSlice)

let minPrefixSize cs =
    seq { 1 .. List.length cs } |> Seq.find (hasPrefixN cs)

let part1 css = Seq.sumBy minPrefixSize css |> string

let part2 css =
    Seq.concat css |> Seq.toList |> minPrefixSize |> string

[<EntryPoint>]
let main args =
    runner (parseFile >> part1) (parseFile >> part2) args
