open Prelude

type Terrain =
    | Robot
    | Floor
    | Wall
    | Shelter
    | Path

let parse c =
    match c with
    | '@' -> Robot
    | '.' -> Floor
    | '#' -> Wall
    | 'S' -> Shelter
    | _ -> failwith "parse error"

let toChar t =
    match t with
    | Robot -> '@'
    | Floor -> '.'
    | Wall -> '#'
    | Shelter -> 'S'
    | Path -> '*'

let parseLine: string -> array<Terrain> = Seq.map parse >> Seq.toArray

let parseBlock: list<string> -> array<array<Terrain>> =
    List.map parseLine >> List.toArray

let parseFile: seq<string> -> list<array<array<Terrain>>> =
    groupby (String.length >> ((<>) 0))
    >> Seq.filter fst
    >> Seq.map snd
    >> Seq.map parseBlock
    >> Seq.toList

let printGrid: array<array<Terrain>> -> unit =
    Array.map (Seq.map toChar >> System.String.Concat)
    >> (fun xs -> System.String.Join("\n", xs))
    >> printfn "%s"

let add (x1, y1) (x2, y2) = x1 + x2, y1 + y2

let fourDirs = [ (-1, 0); (1, 0); (0, -1); (0, 1) ]

let accessGrid (grid: array<array<Terrain>>) (x, y) = grid[y][x]

let mergeMaps m1 m2 =
    Seq.append (Map.toSeq m1) (Map.toSeq m2) |> Map.ofSeq

let enumerateGrid xss =
    enumerate 0 xss
    |> Seq.collect (fun (y, row) -> Seq.map (fun (x, z) -> ((x, y), z)) (enumerate 0 row))

let findRobots: array<array<Terrain>> -> seq<int * int> =
    enumerateGrid >> Seq.filter (fun (_, t) -> t = Robot) >> Seq.map fst

let bfs grid startCoord =
    let rec aux
        (visited: Map<(int * int), (int * int) list>)
        (actives: Map<(int * int), (int * int) list>)
        : Option<list<int * int>> =
        let validActives =
            Map.filter
                (fun k v ->
                    List.isEmpty v
                    || List.contains (accessGrid grid k) [ Floor; Shelter ]
                       && not (Map.containsKey k visited))
                actives

        if Map.isEmpty validActives then
            None
        else
            let possibleShelter =
                Map.filter (fun k _ -> accessGrid grid k = Shelter) validActives

            if not (Map.isEmpty possibleShelter) then
                Map.toSeq possibleShelter
                |> Seq.map (fun (k, v) -> k :: v |> List.rev)
                |> Seq.tryHead
            else
                let actives' =
                    Map.toSeq validActives
                    |> Seq.collect (fun (k, v) -> List.map (fun d -> (add d k, k :: v)) fourDirs)
                    |> Map.ofSeq

                aux (mergeMaps visited validActives) actives'

    aux Map.empty (Map.ofList [ (startCoord, []) ])

let gridCost grid =
    findRobots grid
    |> Seq.map (bfs grid >> Option.get >> List.length >> flip (-) 1)
    |> Seq.sum


let part1 grids =
    List.map gridCost grids
    |> Seq.map int64
    |> Seq.fold (fun x y -> x * y) 1L
    |> string

let part2 = placeholderFail

[<EntryPoint>]
let main args = runner (parseFile >> part1) part2 args
