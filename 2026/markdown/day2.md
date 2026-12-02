Part 2 can be made very simple by understanding the properties of the sorted
sequence of instructions, optimised for the maximum difference, such that you
don't need to explore any other sequences or even really do the sorting. All
colours are grouped together to ensure the full step distance of 6 as much as
possible, then you only really need to account for the distance switching
between the groups of colors.

I hard-coded the order as the reverse of the light sequence (still starting from
'r'), then intersect with the unique colours found in the instruction set to
get the colours to use for switching.

In R I used `table()` to count occurrences of each colour, except for one
occurrence dealt with separately as the colour was switched to. I improved on
this as I created my Python solution, where I more fully exploited the
output structure, using the part 1 solver to calculate the distance for all of
the switching of colours together, and just using the rest of the length of the
instructions as the number of times the full 6 steps were taken.
