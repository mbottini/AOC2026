open Prelude

type Color =
    | Red = 0
    | Orange = 1
    | Yellow = 2
    | Green = 3
    | Blue = 4
    | Violet = 5

let parse c =
    match c with
    | 'r' -> Color.Red
    | 'o' -> Color.Orange
    | 'y' -> Color.Yellow
    | 'g' -> Color.Green
    | 'b' -> Color.Blue
    | 'v' -> Color.Violet
    | _ -> failwith "invalid char"

let parseFileSeq: seq<string> -> seq<Color> = Seq.head >> Seq.map parse

let distance c1 c2 =
    match int c2 - int c1 with
    | 0 -> 6
    | n -> (n + 6) % 6

let part1: seq<Color> -> string =
    cons Color.Red
    >> pairwise
    >> Seq.map (uncurry distance)
    >> Seq.fold (+) 0
    >> string

let step (c, mp) =
    let changer c mp =
        Map.change c (Option.map dec) mp |> Map.filter (fun _ x -> x > 0)

    Seq.sortByDescending (fst >> distance c) (Map.toSeq mp)
    |> Seq.tryHead
    |> Option.map fst
    |> Option.map (fun best_color -> (best_color, (best_color, changer best_color mp)))


let part2 sq =
    Seq.unfold step (Color.Red, frequencies sq) |> part1

[<EntryPoint>]
let main args =
    runner (parseFileSeq >> part1) (parseFileSeq >> part2) args
