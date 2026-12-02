# Day 2

Part 1 is effectively a pairwise fold operation. Get each pair of adjacent
elements, find the distance between the colors, and then sum them up.

Part 2 is an *unfold* operation. We maintain a frequency dictionary of colors.
Each step finds the most distant color in the dictionary and chooses it. Then
we decrement the respective color's frequency in the dictionary. Also we filter
out key-value pairs that have been exhausted by decrementing. Most of the
weirdness of this function comes from F#'s `Seq.unfold` function being kind of
annoying. After generating the altered sequence of colors, we can then call
`part1` on it.

I was annoyed by the fact that I had to `String.Concat` the resulting altered
sequence of colors back into a string to call `part1`. This is because I
made the `part1` and `part2` types invariant. They take a `seq<string>`, not
`seq<seq<char>>`. I might mess with that, although I don't think it's necessary.
The involved strings are very small and Part 2 takes about a tenth of a second
to run on my machine.