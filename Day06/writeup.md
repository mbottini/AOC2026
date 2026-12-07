# Day 6

Oh god that was awful. I really cannot do graph problems to save my life.

I refrained from my previous "Tying the recursive knot in ML" nonsense to
produce this graph with lazy evaluation and opted instead for references. It's
imperative, which makes me Sad, but it's just too annoying to do on a short
timeframe.

I started by grabbing a corner based on the fact that it only had two edges.
Next, we can draw an "edge" line because every vertex on the edge has 3 or fewer
edges.

To produce subsequent lines, we start with the first element of the line and grab
the only non-visited edge. Then we traverse onto vertices that are connected to
elements in the previous line. You have to be very careful with adding elements
to the `visited` set, and I screwed up in basically every way that you can screw
up. F#'s types, they do nothing!

Part 1 involves generating the lines based on starting with the two different edges
of the corner. One produces the rows, the other produces the columns. Find the middle
lines of both lists, and then take the intersection.

Part 2 required me to find the coordinates of each coordinate. I then diffed
Vertex 1 and Vertex 2 on my grid vs the prompt's coordinates, which produced a
"swap" function that I got from 8 possibilities (the Cartesian product of
swapping, negating the X, and negating the Y with their respective identity
functions). One more diff got me the offset between "grid" and "prompt," which I
could then add to my grid's coordinates for Vertex 2026. Whew!