I'm never quite sure when to bother with heuristic search path pruning in R.
Sometimes vectorised operations work so much better it's worthwhile to
pre-compute things across the whole vector to reduce the individual cases being
dealt with, despited the increased number of operations. It probably wasn't
worth it here, though. With Python it's clearer to just use a larger search in
Python as simply stepping through every element works more efficiently. It also
helps that you can access elements of a string like an array of characters,
unlike R's character vectors.
