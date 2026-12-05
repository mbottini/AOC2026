open Prelude
open FParsec

type Command =
    | Append of int
    | Multiply of int
    | Divide of int
    | Replace of int * int
    | Octal
    | Backspace

let evalAppend x cmd =
    match x, cmd with
    | 0, Append y -> y
    | n, Append y -> 10 * n + y
    | _ -> failwith "evalAppend error"

let evalMultiply x cmd =
    match cmd with
    | Multiply y -> x * y
    | _ -> failwith "evalMultiply error"

let evalDivide x cmd =
    match cmd with
    | Divide y -> x / y
    | _ -> failwith "evalDivide error"

let evalReplace x cmd =
    match cmd with
    | Replace(y, z) -> (string x).Replace(string y, string z) |> int
    | _ -> failwith "evalReplace error"

let evalOctal x cmd =
    match cmd with
    | Octal -> sprintf "%o" x |> int
    | _ -> failwith "evalOctal error"

let evalBackspace x cmd =
    match cmd with
    | Backspace -> x / 10
    | _ -> failwith "evalBackspace error"

let eval x cmd =
    match cmd with
    | Append _ -> evalAppend x cmd
    | Multiply _ -> evalMultiply x cmd
    | Divide _ -> evalDivide x cmd
    | Replace _ -> evalReplace x cmd
    | Octal -> evalOctal x cmd
    | Backspace -> evalBackspace x cmd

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

let buttonPermutations n cmds =
    let rec aux acc n =
        match n with
        | 0 -> acc
        | _ -> aux (List.collect (fun c -> List.map (fun xs -> c :: xs) acc) cmds) (n - 1)

    aux [ [] ] n


let part1 cmds =
    buttonPermutations 3 cmds
    |> List.map evalCmds
    |> Set.ofList
    |> Seq.sum
    |> string

let nextNums cmds x = List.map (eval x) cmds |> Set.ofList

let part2 cmds =
    let rec aux acc curr =
        let nextBfs =
            Seq.collect (nextNums cmds) curr |> Seq.filter (fun x -> x < 10000) |> Set.ofSeq

        let acc' = Set.union acc nextBfs

        if Set.count acc = Set.count acc' then
            acc
        else
            aux acc' (Set.difference nextBfs acc)

    aux Set.empty (Set.singleton 0) |> Seq.sum |> string


[<EntryPoint>]
let main args =
    runner (parseFile >> part1) (parseFile >> part2) args
