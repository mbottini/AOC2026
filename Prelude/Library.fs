module Prelude

let curry f = fun x y -> f (x, y)
let curry3 f = fun x y z -> f (x, y, z)

let uncurry f = fun (x, y) -> f x y

let uncurry3 f = fun (x, y, z) -> f x y z

let flip f = fun x y -> f y x
let ignore2 _ _ = ()

let inc x = x + 1
let dec x = x - 1

let split (delim: char) (s: string) =
    s.Split(
        delim,
        System.StringSplitOptions.RemoveEmptyEntries
        ||| System.StringSplitOptions.TrimEntries
    )

let reMatch regex matcher s =
    (System.Text.RegularExpressions.Regex regex).Match s |> matcher

let allMatches regex matcher s =
    (System.Text.RegularExpressions.Regex regex).Matches s |> Seq.map matcher

let rec zip xs ys =
    match xs, ys with
    | x :: xs', y :: ys' ->
        seq {
            yield (x, y)
            yield! zip xs' ys'
        }
    | _ -> Seq.empty

let rec zipLongest v xs ys =
    match xs, ys with
    | x :: xs', y :: ys' ->
        seq {
            yield (x, y)
            yield! zipLongest v xs' ys'
        }
    | [], y :: ys' ->
        seq {
            yield (v, y)
            yield! zipLongest v [] ys'
        }
    | x :: xs', [] ->
        seq {
            yield (x, v)
            yield! zipLongest v xs' []
        }
    | _ -> Seq.empty

let pickOne xs =
    let rec helper acc xs =
        match xs with
        | [] -> Seq.empty
        | x :: xs' ->
            seq {
                yield (x, List.rev acc @ xs')
                yield! helper (x :: acc) xs'
            }

    helper [] xs

let rec iterate f x =
    seq {
        yield x
        yield! iterate f (f x)
    }

let rec repeatedly f =
    seq {
        yield f ()
        yield! repeatedly f
    }

let takeUntil predicate (sq: seq<'a>) =
    seq {
        use e = sq.GetEnumerator()
        let mutable go = true

        while go && e.MoveNext() do
            yield e.Current

            if predicate e.Current then
                go <- false
    }

let product xs = Seq.fold (*) 1 xs

let intersperse x xs =
    let helper ys =
        Seq.collect
            (fun y ->
                seq {
                    yield x
                    yield y
                })
            ys

    if Seq.isEmpty xs then
        Seq.empty
    else
        seq {
            yield Seq.head xs
            yield! helper (Seq.tail xs)
        }

let intercalate xs xss = intersperse xs xss |> Seq.concat

let force xs = Seq.fold ignore2 () xs

let count n = iterate ((+) 1) n

let enumerate n xs = Seq.zip (count n) xs

let repeat x = repeatedly (fun () -> x)

let cycle xs = repeat xs |> Seq.concat

let lines (stream: System.IO.Stream) =
    let sr = new System.IO.StreamReader(stream)
    repeatedly sr.ReadLine |> Seq.takeWhile ((<>) null)

let fileOrStdin path =
    match path with
    | "-" -> System.Console.OpenStandardInput 4096
    | _ -> System.IO.File.OpenRead path

let takeWhile = Seq.takeWhile

let dropWhile pred xs =
    let mutable flag = false

    seq {
        for x in xs do
            if not (pred x) then
                flag <- true

            if flag then
                yield x
    }

let groupby f xs =
    let mutable curr = []
    let mutable v = None
    let returnF = f >> Some

    seq {
        for x in xs do
            let v' = returnF x

            if v' = v then
                curr <- x :: curr
            else
                if not (List.isEmpty curr) then
                    yield (v.Value, List.rev curr)

                curr <- [ x ]
                v <- v'

        if not (List.isEmpty curr) then
            yield (v.Value, List.rev curr)
    }

let take n xs =
    enumerate 0 xs |> takeWhile (fun (idx, _) -> idx < n) |> Seq.map snd

let foldl = Seq.fold

let concat = Seq.concat

let length = Seq.length

let cons x xs =
    seq {
        yield x
        yield! xs
    }

let peek f xs =
    seq {
        for x in xs do
            f x
            yield x
    }

let frequencies xs =
    let increment x =
        Option.orElse (Some 0) x |> Option.map ((+) 1)

    Seq.fold (fun m x -> Map.change x increment m) Map.empty xs

let pairwise xs =
    let helper arr =
        match arr with
        | [| x; y |] -> (x, y)
        | _ -> failwith "this should never happen"

    Seq.windowed 2 xs |> Seq.map helper

let triplewise xs : seq<'a * 'a * 'a> =
    let helper arr =
        match arr with
        | [| x; y; z |] -> (x, y, z)
        | _ -> failwith "this should never happen"

    Seq.windowed 3 xs |> Seq.map helper

let join (c: char) (sq: seq<string>) = System.String.Join(c, sq)

let rec combinations n xs =
    match (n, xs) with
    | 0, _ -> Seq.singleton []
    | n, [] -> Seq.empty
    | n, x :: xs ->
        let picked = Seq.map (fun ys -> x :: ys) (combinations (n - 1) xs)
        let skipped = combinations n xs
        Seq.append picked skipped

let tuple2 xs =
    match Seq.toList xs with
    | [ x; y ] -> (x, y)
    | _ -> failwith "not a 2-element sequence"

let tuple3 xs =
    match Seq.toList xs with
    | [ x; y; z ] -> (x, y, z)
    | _ -> failwith "not a 3-element sequence"

let tuple4 xs =
    match Seq.toList xs with
    | [ w; x; y; z ] -> (w, x, y, z)
    | _ -> failwith "not a 4-element sequence"

let merge (m1: Map<'a, 'b>) (m2: Map<'a, 'b>) =
    Seq.fold (fun acc (k, v) -> Map.add k v acc) m1 (Map.toSeq m2)

let cartesianProduct xs ys =
    seq {
        for x in xs do
            for y in ys do
                yield (x, y)
    }

let rec cartesianArbitrary (xss: list<list<'a>>) : list<list<'a>> =
    match xss with
    | [] -> [ [] ]
    | xs :: rest ->
        let restProduct = cartesianArbitrary rest

        [
            for x in xs do
                for tail in restProduct do
                    yield x :: tail
        ]

let rec transpose xss =
    let tryTail xs =
        match xs with
        | [] -> []
        | _ :: xs' -> xs'

    if List.forall List.isEmpty xss then
        Seq.empty
    else
        seq {
            yield List.collect (List.tryHead >> Option.toList) xss
            yield! List.map tryTail xss |> transpose
        }

let runner part1 part2 args =
    try
        let (flag, filename) =
            match args with
            | [| flag; filename |] -> (flag, filename)
            | [| flag |] -> (flag, "-")
            | _ -> failwith "invalid arguments" in

        let f =
            match flag with
            | "-p1" -> part1
            | "-p2" -> part2
            | _ -> failwith "invalid flag" in

        use fh = fileOrStdin filename
        lines fh |> f |> printfn "%s"
        0
    with _ as e ->
        printfn "%s" e.Message
        1

let placeholderFail _ = failwith "placeholder"
