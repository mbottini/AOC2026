open Prelude

type Vertex = { id: int; edges: list<int> ref }

let rec addEdge id1 id2 (mp: Map<int, Vertex>) =
    match Map.tryFind id1 mp with
    | Some v ->
        v.edges.Value <- id2 :: v.edges.Value
        mp
    | None -> addEdge id1 id2 (Map.add id1 { id = id1; edges = ref [] } mp)

let addEdgeBidirectional mp id1 id2 = addEdge id1 id2 mp |> addEdge id2 id1

let parseLine (s: string) =
    match s.Split("-") with
    | [| id1; vals |] -> vals.Split(",") |> Array.map (fun id2 -> (int id1, int id2))
    | _ -> failwith "parse error"

let parseFile sq =
    let aux mp (id1, id2) = addEdgeBidirectional mp id1 id2
    Seq.collect parseLine sq |> foldl aux Map.empty

let bfs mp id =
    let rec aux (acc, curr) =
        let curr' =
            Seq.map (fun c -> (Map.find c mp).edges.Value |> Set.ofList) curr
            |> Set.unionMany
            |> flip Set.difference acc

        if Set.isEmpty curr' then
            None
        else
            Some(curr', (Set.union curr' acc, curr'))

    Seq.unfold aux (Set.empty, Set.singleton id)

let part1 mp =
    Map.keys mp |> Seq.minBy (bfs mp >> Seq.length) |> string

let findDistance mp id1 id2 =
    bfs mp id1 |> enumerate 1 |> Seq.find (snd >> Set.contains id2) |> fst

let part2 = placeholderFail

[<EntryPoint>]
let main args = runner (parseFile >> part1) part2 args
