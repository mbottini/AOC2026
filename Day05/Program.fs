open Prelude
open FParsec

type Command =
    | Append of int
    | Multiply of int
    | Divide of int
    | Replace of int * int
    | Octal
    | Backspace

let evalAppend x y = if x = 0 then y else 10 * x + y

let evalReplace x y z =
    (string x).Replace(string y, string z) |> int

let evalOctal x = sprintf "%o" x |> int

let eval x cmd =
    match cmd with
    | Append y -> evalAppend x y
    | Multiply y -> x * y
    | Divide y -> x / y
    | Replace(y, z) -> evalReplace x y z
    | Octal -> evalOctal x
    | Backspace -> x / 10

let evalCmds: seq<Command> -> int = foldl eval 0

let parseAppend: Parser<Command, unit> =
    between (pchar '[') (pchar ']') digit |>> (string >> int >> Append)

let parseMultiply: Parser<Command, unit> =
    between (pstring "[*") (pchar ']') digit |>> (string >> int >> Multiply)

let parseDivide: Parser<Command, unit> =
    between (pstring "[/") (pchar ']') digit |>> (string >> int >> Divide)

let parseArrow: Parser<Command, unit> =
    digit .>>. (pstring "->" >>. digit)
    |>> ((fun (c1, c2) -> (int (string c1), int (string c2))) >> Replace)

let parseReplace: Parser<Command, unit> = between (pchar '[') (pchar ']') parseArrow

let parseOctal: Parser<Command, unit> = pstring "[oct]" >>% Octal

let parseBackspace: Parser<Command, unit> = pstring "[bksp]" >>% Backspace

let parseButton =
    List.map
        attempt
        [
            parseAppend
            parseMultiply
            parseDivide
            parseReplace
            parseOctal
            parseBackspace
        ]
    |> choice

let getResult result =
    match result with
    | Success(x, _, _) -> x
    | _ -> failwith "parser failure"

let parseFile: seq<string> -> list<Command> =
    Seq.head >> run (sepBy1 parseButton spaces1) >> getResult

let nextNums cmds x = List.map (eval x) cmds |> Set.ofList

let numBfs cmds =
    let aux acc curr =
        let res =
            Seq.collect (nextNums cmds) curr
            |> Seq.filter (fun x -> x < 10000)
            |> Set.ofSeq
            |> flip Set.difference acc

        if Set.isEmpty res then
            None
        else
            Some(res, (Set.union acc res, res))

    Seq.unfold (uncurry aux) (Set.empty, Set.singleton 0)

let part1 cmds =
    numBfs cmds |> Seq.take 3 |> Set.unionMany |> Seq.sum |> string

let part2 cmds =
    numBfs cmds |> Set.unionMany |> Seq.sum |> string

[<EntryPoint>]
let main args =
    runner (parseFile >> part1) (parseFile >> part2) args
