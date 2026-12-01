open Prelude

let (getInts: seq<string> -> seq<int>) = Seq.map int

let partN sorter =
    getInts
    >> frequencies
    >> Map.toSeq
    >> sorter snd
    >> Seq.take 3
    >> Seq.map fst
    >> Seq.fold (*) 1
    >> string

let (part1: seq<string> -> string) = partN Seq.sortByDescending
let (part2: seq<string> -> string) = partN Seq.sortBy

[<EntryPoint>]
let main args = runner part1 part2 args
