# Plots drawn by the tests go to a null device, so no Rplots.pdf is written
# into the test directory.
options(device = function(...) grDevices::pdf(file = NULL))
