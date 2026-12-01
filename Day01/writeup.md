# Day 1

As with all AoC introductions, this is pretty straightforward.

I've been doing this for a while and have built up a Prelude of various useful
functions, generally accumulated from Haskell and Clojure. `frequencies` is one
of them.

Similarly, I have a `runner` scaffold that I've used for a while.

In this case we're building a frequency dictionary and finding either the three
most common or three least common elements. F#'s `Seq` library contains both
`sortByDescending` and `sortBy`, respectively, so we can just parameterize that.