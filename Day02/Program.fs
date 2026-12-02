open Prelude

let offset c =
    match c with
    | 'r' -> 0
    | 'o' -> 1
    | 'y' -> 2
    | 'g' -> 3
    | 'b' -> 4
    | 'v' -> 5
    | _ -> failwith "invalid char"

let distance c1 c2 =
    match (offset c2) - (offset c1) with
    | 0 -> 6
    | n -> (n + 6) % 6

let part1: seq<string> -> string =
    Seq.head
    >> cons 'r'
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
    let s = Seq.head sq
    let path = Seq.unfold step ('r', frequencies s) |> System.String.Concat
    part1 (Seq.singleton path)

[<EntryPoint>]
let main args = runner part1 part2 args
