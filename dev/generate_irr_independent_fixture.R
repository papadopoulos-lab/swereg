# Writes the fixture of tests/testthat/test-irr-independent.R: every output of
# the plan of helper-irr_independent.R, as the package at commit a7d26aa7
# (27.3.49) gives it. That is the last commit before the code that other
# results use left the rate ratio code.
#
#   git worktree add /tmp/swereg-a7d26aa7 a7d26aa7
#   Rscript dev/generate_irr_independent_fixture.R \
#     --package=/tmp/swereg-a7d26aa7 --out=<file.rds>
#
# `--package` is the tree whose code runs. The helpers come from the tree of
# this script. `--compare=<file.rds>` compares the outputs with a stored
# fixture and stops when one differs by more than 1e-12. `--keep=<directory>`
# keeps the files of the run.
# Run time on bench (20 cores): about 3 minutes with 8 workers.

arg <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "="), commandArgs(TRUE), value = TRUE)
  if (length(hit) == 0L) {
    return(default)
  }
  return(sub("^[^=]*=", "", hit[1L]))
}
file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
here <- normalizePath(file.path(dirname(sub("^--file=", "", file_arg)), ".."))
package <- normalizePath(arg("package"))
out <- arg("out")
root <- arg("keep", tempfile("iri_"))
if (dir.exists(root)) {
  stop("the directory of the run exists already: ", root, call. = FALSE)
}

suppressMessages(pkgload::load_all(package, quiet = TRUE))
library(data.table)
library(testthat)
helpers <- list.files(
  file.path(here, "tests", "testthat"),
  "^helper.*[.]R$",
  full.names = TRUE
)
for (f in helpers) {
  source(f, chdir = TRUE)
}

started <- Sys.time()
run <- iri_build_plan(root, n_workers = as.integer(arg("workers", "8")))
qs2::qs_save(run, file.path(root, "run.qs2"))
outputs <- c(
  list(
    weights = iri_weights(run$plan),
    feasibility_stage = run$feasibility,
    s3_lines = run$s3_lines
  ),
  iri_outputs(run$plan, file.path(root, "out"))
)
fixture <- list(
  commit = arg("commit", "a7d26aa7"),
  version = as.character(utils::packageVersion("swereg")),
  r_version = R.version.string,
  outputs = iri_mask(outputs, root)
)
minutes <- as.numeric(difftime(Sys.time(), started, units = "mins"))
cat(sprintf("run: %.1f minutes\n", minutes))

if (!is.null(out)) {
  saveRDS(fixture, out, compress = "xz", version = 3L)
  cat(out, ": ", file.size(out), " bytes\n", sep = "")
}
if (!is.null(arg("compare"))) {
  want <- readRDS(arg("compare"))
  differ <- iri_diff(fixture$outputs, want$outputs, tol = 1e-12)
  cat("places that differ by more than 1e-12:", length(differ), "\n")
  if (length(differ) > 0L) {
    writeLines(utils::head(differ, 40L))
    quit(status = 1L)
  }
}
