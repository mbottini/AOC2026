# Day 3

Well that was unpleasant.

I tend to make little coordinate / segment / vector types when dealing with
these problems. This ended up being a vector rotation problem.

In two dimensions, you can rotate a vector by angle θ by multiplying it by the matrix

|       |        |
|-------|--------|
| cos θ | -sin θ |
| sin θ |  cos θ |

For 90 degrees, this ends up being

|       |        |
|-------|--------|
| 0     | -1     |
| 1     |  0     |

and multiplying this by our coordinate gets us

```fs
rotate90 {x=x; y=y} = {x=y; y=-x}
```

We can use this to find the four coordinates of a square from a segment of
two coordinates. Find the vector that connects the two coordinates, rotate it
by 90 degrees, and produce a new segment. Do that 3 times, and you've produced
the four segments of the square candidate.

Note that there are two possible squares from a segment depending on its
"direction." There is probably a more sophisticated way to figure out which way
the square should go, but I unilaterally decided that because I sorted the
coordinates by X, whichever square had a coordinate with an X value less than
that of my segment's first coordinate was invalid.

We generate all possible segments with `combinations 2`, generate the squares,
and check to see if the set of coordinates in the square is a subset of the
entire set of coordinates.

Part 1 is a simple subset of Part 2; we simply filter the segments to only be
horizontal lines (or vertical lines, same thing).