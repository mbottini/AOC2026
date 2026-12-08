open Prelude

type ProblemStatement =
    {
        seed: string
        start: int
        length: int
    }

let parseSeed (line: string) =
    match line.Split(' ') with
    | [| _; seed |] -> seed
    | _ -> failwith "parse error"

let parseIntLine (line: string) =
    match line.Split(' ') with
    | [| _; _; start |] -> int start
    | _ -> failwith "parse error"

let parseFile sq =
    match Seq.toList sq with
    | [ s1; s2; s3 ] ->
        {
            seed = parseSeed s1
            start = parseIntLine s2
            length = parseIntLine s3
        }
    | _ -> failwith "parse error"

#nowarn "40"
let generateSeq seed =
    let rec sq =
        Seq.cache (
            seq {
                yield! seed

                yield!
                    Seq.initInfinite id
                    |> Seq.collect (fun n -> Seq.skip n sq |> Seq.take (n + 1) |> Seq.rev)
            }
        )

    sq

let part1
    {
        seed = seed
        start = start
        length = length
    }
    =
    generateSeq seed
    |> Seq.skip (start - 1)
    |> Seq.take length
    |> System.String.Concat

(*
q(q+1) / 2 = n
q(q+1) = 2n
q^2 + q - 2n = 0
q = (-1 + sqrt(1 + 8n)) / 2
*)
let getStep (n: int64) =
    let estimate = (-1.0 + sqrt (1L + 8L * n |> double)) / 2.0 |> int64

    [ estimate + 1L; estimate; estimate - 1L ]
    |> List.skipWhile (fun x -> x * (x + 1L) / 2L > n)
    |> List.head

let getChar (seed: string) n =
    let l = seed.Length |> int64

    let rec aux p =
        if p < l then
            seed[int p]
        else
            let q = p - l
            let step = getStep q
            let stepOffset = q - step * (step + 1L) / 2L
            aux (2L * step - stepOffset)

    aux n

let part2
    {
        seed = seed
        start = start
        length = length
    }
    =
    Seq.initInfinite (fun n -> 100000000000000L + (int64 (start + n - 1)))
    |> Seq.take length
    |> Seq.map (getChar seed)
    |> System.String.Concat

[<EntryPoint>]
let main args =
    runner (parseFile >> part1) (parseFile >> part2) args
