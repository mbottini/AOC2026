# Day 5

Simple BFS problem.

I used `FParsec` to parse the button strings despite this being a little bit
overkill.  I hate regexes, (regices?) and parser combinators offer the ability
to write individual parsers for each case and then combine them. It's easier to
organize and works better with F#'s type theory stuff than regexes.

BFS in F# is a simple unfold operation. I keep two arguments: an accumulator to
remove numbers that have already been encountered, and a set of active numbers.
Generate a new set of numbers and remove the ones that have already been seen.
If the result is empty, we're done. Otherwise, the active numbers are the result,
and the accumulator is now the union of the accumulator and the result.

Part 1 is just `Seq.take 3` on this, followed by a `unionMany`.
Part 2 omits the `Seq.take 3` and lets `unfold` run out of active numbers.