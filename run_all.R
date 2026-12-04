# Runs the full analysis. Requires the data described in README.md. Run from the repository root.
# To resume, give the first script to run, e.g.  Rscript run_all.R 3
steps <- c("R/01_build_data.R", "R/02_describe.R", "R/03_fit_models.R", "R/04_classes.R", "R/05_stability.R", "R/06_figures.R")
from <- as.integer(c(commandArgs(TRUE), 1)[1])
if (from == 1) unlink(file.path("output", "numbers.csv"))
for (f in steps[from:length(steps)]) {
  cat(format(Sys.time(), "%H:%M:%S"), f, "\n")
  if (system2("Rscript", f) != 0) stop(f, " failed")
}
cat(format(Sys.time(), "%H:%M:%S"), "done\n")
