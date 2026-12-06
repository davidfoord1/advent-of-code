For this one I hard-coded the inputs since there were just a handful, I think
I've done enough AoC parsing that I can be forgiven... I particulary enjoyed
giving each button an S3 `class` in R, though a list of lambda functions
worked just as well in Python. The main thing was making sure that I tracked
states correctly. After some trial and work I ended up with a `logical`
visited vector in R, and passing vectors of values through the button press
functions. With Python I couldn't work with vectors as easily (maybe with
NumPy), but using a `set()` for states made some of the operations
cleaner in only keeping unique values.
