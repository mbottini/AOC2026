open Prelude

type Component =
    | O
    | D
    | V
    | H
    | DR
    | DL
    | UR
    | UL

type Direction =
    | N
    | S
    | E
    | W

let oppositeDir d =
    match d with
    | N -> S
    | S -> N
    | E -> W
    | W -> E

let parse c =
    match c with
    | '#' -> O
    | '.' -> D
    | '|' -> V
    | '-' -> H
    | 'F' -> DR
    | '7' -> DL
    | 'L' -> UR
    | 'J' -> UL
    | _ -> failwith "parse failure"

let toChar c =
    match c with
    | O -> '#'
    | D -> '.'
    | V -> '|'
    | H -> '-'
    | DR -> 'F'
    | DL -> '7'
    | UR -> 'L'
    | UL -> 'J'

let parseLine: string -> list<Component> = Seq.map parse >> Seq.toList

let parseFile: seq<string> -> list<list<Component>> =
    Seq.map parseLine >> Seq.toList

let prependAndAppend x xs =
    seq {
        yield x
        yield! xs
        yield x
    }

let optionify (xss: #seq<#seq<'a>>) =
    Seq.map (Seq.map Some >> prependAndAppend None) xss
    |> prependAndAppend (repeat None)

let neighbors xss =
    let aux antes currs posts =
        Seq.zip3 (Seq.skip 1 antes) currs (Seq.skip 1 posts)
        |> Seq.map (fun (a, (x, y, z), p) ->
            Option.get y,
            [ a; x; z; p ]
            |> List.zip [ N; W; E; S ]
            |> List.filter (snd >> Option.isSome)
            |> List.map (fun (d, x) -> d, Option.get x))

    optionify xss
    |> triplewise
    |> Seq.map (fun (antes, currs, posts) -> aux antes (triplewise currs) posts)

let validConnections =
    [
        (N, V)
        (N, DL)
        (N, DR)
        (N, D)
        (W, H)
        (W, DR)
        (W, UR)
        (W, D)
        (E, H)
        (E, DL)
        (E, UL)
        (E, D)
        (S, V)
        (S, UL)
        (S, UR)
        (S, D)
    ]
    |> Set.ofSeq

let validComponentConnections = Set.filter (snd >> ((<>) D)) validConnections

let deriveValid tups =
    match List.map fst tups with
    | [ N; S ] -> V
    | [ W; E ] -> H
    | [ N; W ] -> UL
    | [ N; E ] -> UR
    | [ W; S ] -> DL
    | [ E; S ] -> DR
    | _ -> failwith (sprintf "deriveValid: Invalid combination %A" tups)

let deriveComponent (x, tups) =
    match x, List.filter (flip Set.contains validConnections) tups with
    | D, tups ->
        if List.length tups = 2 then
            deriveValid tups
        else
            let connectedComponents =
                List.filter (flip Set.contains validComponentConnections) tups

            if List.length connectedComponents = 2 then
                deriveValid connectedComponents
            else
                x
    | _ -> x

let step: list<list<Component>> -> list<list<Component>> =
    neighbors >> Seq.map (Seq.map deriveComponent >> Seq.toList) >> Seq.toList

let deriveGrid grid =
    iterate step grid |> pairwise |> Seq.skipWhile (uncurry (<>)) |> Seq.head |> fst

let printGrid grid =
    Seq.map (Seq.map toChar >> System.String.Concat) grid
    |> fun sq -> System.String.Join("\n", sq) |> printfn "%s"

let compCost c =
    match c with
    | V -> 2L
    | H -> 3L
    | DR -> 5L
    | DL -> 7L
    | UR -> 11L
    | UL -> 13L
    | _ -> 0L

let rowCost rowNum cs =
    enumerate 0 cs
    |> Seq.map (fun (idx, c) -> compCost c * (int64 rowNum + 1000L * (int64 idx)))
    |> Seq.sum

let gridCost grid =
    enumerate 1 grid |> Seq.map (uncurry rowCost) |> Seq.sum

let accessGrid (x, y) grid =
    Array.tryItem y grid |> Option.bind (Array.tryItem x)


let part1 grid = deriveGrid grid |> gridCost |> string
let part2 = placeholderFail

[<EntryPoint>]
let main args = runner (parseFile >> part1) part2 args
