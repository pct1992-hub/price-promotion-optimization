# Export the orangeJuice data from the bayesm package to CSV.
# Author: Peter Thompson
# Source: bayesm R package; Montgomery (1997), Marketing Science 16(4), 315-337;
#         Dominick's data provided by the Kilts Center, Chicago Booth.
# Run from the project folder: Rscript r/01_export_data.R
# The CSV files are not committed to the repository. Run this script to recreate them.

library(bayesm)
data(orangeJuice)

out_dir <- file.path("data", "raw")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# write.csv keeps 15 significant digits. R and Python then read identical values.
write.csv(orangeJuice$yx, file.path(out_dir, "yx.csv"), row.names = FALSE)
write.csv(orangeJuice$storedemo, file.path(out_dir, "storedemo.csv"), row.names = FALSE)

# Read the files back and confirm nothing changed.
yx <- read.csv(file.path(out_dir, "yx.csv"))
sd <- read.csv(file.path(out_dir, "storedemo.csv"))
stopifnot(
  identical(dim(yx), dim(orangeJuice$yx)),
  identical(dim(sd), dim(orangeJuice$storedemo)),
  max(abs(as.matrix(yx) - as.matrix(orangeJuice$yx))) < 1e-12,
  max(abs(as.matrix(sd) - as.matrix(orangeJuice$storedemo))) < 1e-12
)

cat("bayesm version:", as.character(packageVersion("bayesm")), "\n")
cat("yx:", nrow(yx), "rows,", ncol(yx), "columns\n")
cat("storedemo:", nrow(sd), "rows,", ncol(sd), "columns\n")
