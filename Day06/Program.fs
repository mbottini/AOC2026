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

let drawEdgeLine mp corner n =
    let nextStep (curr, visited) =
        let nextNeighbor =
            curr.edges.Value
            |> if n then List.rev else id
            |> List.map (fun k -> Map.find k mp)
            |> List.filter (fun v -> List.length v.edges.Value <= 3 && not (Set.contains v.id visited))
            |> List.head

        (nextNeighbor, Set.add nextNeighbor.id visited)

    iterate nextStep (corner, Set.empty)
    |> Seq.map fst
    |> Seq.skip 1
    |> takeUntil (fun v -> List.length v.edges.Value = 2)
    |> cons corner
    |> Seq.toList

let getLineIds vs = List.map (_.id) vs |> Set.ofList

let notIn v visited = Set.contains v.id visited |> not

let isEdge v = List.length v.edges.Value <= 3

let prevLineConnected v prevLine visited =
    if notIn v (Set.union visited prevLine) then
        Set.ofList v.edges.Value |> Set.intersect prevLine |> Set.isEmpty |> not
    else
        false

let nextStep mp prevLine (curr, visited) =
    let visited' = Set.add curr.id visited

    let nextNeighbor =
        curr.edges.Value
        |> List.map (fun k -> Map.find k mp)
        |> List.filter (fun v -> prevLineConnected v (getLineIds prevLine) visited')
        |> List.head

    nextNeighbor, visited'

let drawLine mp prevLine visited =

    let newCorner =
        prevLine
        |> List.head
        |> _.edges.Value
        |> List.map (fun x -> Map.find x mp)
        |> List.filter (fun v -> isEdge v && notIn v visited)
        |> List.head

    iterate (nextStep mp prevLine) (newCorner, Set.empty)
    |> Seq.map fst
    |> Seq.skip 1
    |> takeUntil (fun v -> List.length v.edges.Value <= 3)
    |> cons newCorner
    |> Seq.toList

let mp =
    fileOrStdin "/home/mike/fsharp/AOC2026/Day06/input.txt" |> lines |> parseFile

let nextStep2 mp (prevLine, visited) =
    let newLine = drawLine mp prevLine visited
    newLine, Set.union (getLineIds newLine) visited

let drawLines mp cornerVertex n =
    let firstLine = drawEdgeLine mp cornerVertex n

    iterate (nextStep2 mp) (firstLine, getLineIds firstLine)
    |> Seq.map fst
    |> Seq.skip 1
    |> takeUntil (fun vs -> List.head vs |> _.edges.Value |> List.length |> (=) 2)
    |> cons firstLine
    |> Seq.map (List.map _.id >> Set.ofList)
    |> Seq.toList

let rowsAndCols mp =
    let corner =
        Seq.filter (fun v -> List.length v.edges.Value = 2) (Map.values mp) |> Seq.head

    [ true; false ] |> List.map (drawLines mp corner) |> tuple2

let getCoordinate sts id =
    enumerate 0 sts |> Seq.find (snd >> Set.contains id) |> fst

let getCoordinates rows cols id =
    getCoordinate rows id, getCoordinate cols id

let getAllCoords mp =
    let rows, cols = rowsAndCols mp
    [ 1; 2; 3; 2026 ] |> List.map (fun x -> x, getCoordinates rows cols x)

let middle xs =
    let rec aux xs ys =
        match xs, ys with
        | _ :: xs', _ :: _ :: ys' -> aux xs' ys'
        | x :: _, _ -> x
        | _ -> failwith "empty list"

    aux xs xs

let part1 mp =
    let rows, cols = rowsAndCols mp
    Set.intersect (middle rows) (middle cols) |> Seq.head |> string

let diff (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)
let add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

let mul (x, y) (s1, s2) = (x * s1, y * s2)

let swap (x, y) = (y, x)
let negX (x, y) = (-x, y)
let negY (x, y) = (x, -y)

let getRotation c1 c2 =
    let funcs =
        cartesianArbitrary [ [ swap; id ]; [ negX; id ]; [ negY; id ] ]
        |> List.map (foldl (>>) id)

    List.find (fun f -> f c1 = c2) funcs

let normalize rotationFunc offset coords = rotationFunc coords |> add offset

let part2 mp =
    let actualCoords = [ (47, 30); (29, 59) ]
    let gridCoords = getAllCoords mp
    let fstCoords = List.map snd gridCoords |> List.take 2
    let diffActual = uncurry diff (tuple2 actualCoords)
    let diffGrid = uncurry diff (tuple2 fstCoords)
    let rotationFunc = getRotation diffActual diffGrid
    let offset = diff (rotationFunc (List.head fstCoords)) (List.head actualCoords)

    normalize rotationFunc offset (List.last gridCoords |> snd)
    |> uncurry (sprintf "%d,%d")

[<EntryPoint>]
let main args =
    runner (parseFile >> part1) (parseFile >> part2) args
