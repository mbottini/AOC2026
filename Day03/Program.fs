open Prelude

type coord = { x: int; y: int }

let addCoords { x = x1; y = y1 } { x = x2; y = y2 } = { x = x1 + x2; y = y1 + y2 }

let diffCoords { x = x1; y = y1 } { x = x2; y = y2 } = { x = x2 - x1; y = y2 - y1 }

type segment = { c1: coord; c2: coord }

let makeSegment c1 c2 = { c1 = c1; c2 = c2 }

let reverseSegment { c1 = c1; c2 = c2 } = { c1 = c2; c2 = c1 }

let diffSegment { c1 = c1; c2 = c2 } = diffCoords c1 c2

let manhattanDistance { c1 = c1; c2 = c2 } = abs (c2.x - c1.x) + abs (c2.y - c1.y)

let parseLine y s =
    enumerate 0 s
    |> Seq.filter (snd >> ((=) '#'))
    |> Seq.map (fun (x, _) -> { x = x; y = y })

let parseFile sq =
    enumerate 0 sq |> Seq.collect (uncurry parseLine) |> Seq.sort |> Seq.toList

let rotate90 { x = x; y = y } = { x = y; y = (-x) }

let nextSegment { c1 = c1; c2 = c2 } =
    {
        c1 = c2
        c2 = addCoords c2 (diffCoords c1 c2 |> rotate90)
    }

let makeSquare seg =
    let aux =
        iterate nextSegment >> Seq.take 4 >> Seq.map (fun seg -> seg.c1) >> Set.ofSeq

    let filterer st =
        Set.toSeq st |> Seq.forall (fun c -> c.x >= seg.c1.x)

    [ seg; reverseSegment seg ] |> List.map aux |> List.filter filterer |> List.head

let partN filterer cs =
    let st = Set.ofList cs

    combinations 2 cs
    |> Seq.map tuple2
    |> Seq.filter filterer
    |> Seq.map (uncurry makeSegment >> makeSquare)
    |> Seq.filter (Set.isSuperset st)
    |> Set.ofSeq
    |> Seq.length
    |> string

let part1 = partN (fun (c1, c2) -> c1.y = c2.y)
let part2 = partN (fun _ -> true)

[<EntryPoint>]
let main args =
    runner (parseFile >> part1) (parseFile >> part2) args
