# Day 4

The performance on this was garbage, (20 seconds to solve Part 2) and I'm pretty
sure that it was due to me using lists instead of arrays for everything. Oh well.

I am doing the following, attempting for each `n` from 1 to the length of the barcode: 

* Chunk into `n`-sized chunks.
* Take the transpose of the chunks.
* See if all of the resulting lists are "valid," where a valid list either
  recursively starts with `Any`, or is entirely comprised of repeats of a color
  and `Any`.

As always, I am very irritated by F#'s stdlib with regard to stuff like `take`
and `drop`. It is an exception to `take n xs` when `n` is greater than the length
of `xs`, and in most cases it is preferable to return the empty list or sequence
when that is the case. Don Syme, you betrayed me!