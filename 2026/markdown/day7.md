Part 1 was a very comfy solve for me, my first time using both regex and
recursion this year, in this neat little problem to parse and execute a tree of
instructions.

Part 2 was completely then uncomfortable with find a magic `'X'` which doesn't
have an instruction to generate it. I knew that R is able `solve()` a
system of equations, so my main task was finding out how that works. That is,
what I needed to supply to get the results. I could define the three types of
instructions in the form of equations:

$$
\begin{array}{lrl}
\text{at:}      & A &= (x,y) \\
\text{from:}    & A &= B + (x,y) \\
\text{between:} & A &= B + (C - B) / 2
\end{array}
$$

It took me some time to understand how I needed to separate out coefficients
from constants. Where `solve()` solves for `x` in `a %*% x = b`, `a` must be a
matrix of coefficients, and `b` must be a `matrix()` of well, the rest, I guess.
So changing form to coefficients = constants:

$$
\begin{array}{lrl}
\text{at:}      & A &= (x,y) \\
\text{from:}    & A - B &= (x,y) \\
\text{between:} & A - 0.5 \times B - 0.5 \times C &= (0,0)
\end{array}
$$

I don't really work with matrices, so I went about it a bit of a clunky way, but
got there in the end. The coefficients matrix for $n$ equations is $n$ rows with
a column for each variable in the entire system. Then coefficients matrix is
columns $(x, y)$ with again a row for each equation. Finally, all I had to do
was pass the matrices to `solve()` which takes a square matrix `a` and... uhhh,
wait a minute... a square matrix? Oops, there are more instructions than
equations so we do not have a square!  Thankfully, `qr.solve()` instead came to
the rescue. The part 2 solution also happily solves part 1, it fully solves
the system, after all.
