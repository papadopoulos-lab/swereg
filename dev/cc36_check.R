# Usage: Rscript dev/cc36_check.R <ceiling> [<target-key> ...]
# Compares the cyclomatic complexity offenders in R/ against the baseline
# commit 168b9a45. A key is "<file>::<Class>$set:<visibility>:<method>" for a
# Class$set() expression, and "<file>::<first 40 characters of the
# expression's first line, trimmed>" for every other expression. Give each
# removed offender's key once. Passes only when every offender is a baseline
# offender not yet removed, every remaining baseline offender keeps its
# baseline complexity, no key is duplicated, the maximum equals <ceiling>,
# and the workflow gate reads <ceiling>.
a <- commandArgs(TRUE)
ceil <- as.integer(a[1])
targets <- a[-1]
off <- function(dir) {
  d <- as.data.frame(lintr::lint_dir(dir, linters = lintr::cyclocomp_linter(15)))
  if (!nrow(d)) return(data.frame(key = character(), cc = integer()))
  key <- vapply(seq_len(nrow(d)), function(i) {
    src <- readLines(file.path(dir, basename(d$filename[i])), warn = FALSE)
    first <- trimws(src[d$line_number[i]])
    m <- regmatches(first, regexec("^([A-Za-z0-9_.]+)\\$set\\($", first))[[1]]
    if (length(m) == 2L) {
      nxt <- paste(src[d$line_number[i] + 1:3], collapse = " ")
      v <- regmatches(nxt, regexec("\"(public|private|active)\",\\s*\"([^\"]+)\"", nxt))[[1]]
      return(sprintf("%s$set:%s:%s", m[2], v[2], v[3]))
    }
    substr(first, 1, 40)
  }, "")
  data.frame(
    key = paste0(basename(d$filename), "::", trimws(key)),
    cc = as.integer(sub(".* from ([0-9]+) to .*", "\\1", d$message))
  )
}
tmp <- tempfile()
dir.create(tmp)
system2("sh", c("-c", shQuote(sprintf("git archive 168b9a45 R | tar -x -C %s", tmp))))
base <- off(file.path(tmp, "R"))
now <- off("R")
stopifnot(!anyDuplicated(base$key), !anyDuplicated(now$key))
extra <- setdiff(now$key, setdiff(base$key, targets))
kept <- intersect(now$key, base$key)
changed <- kept[base$cc[match(kept, base$key)] != now$cc[match(kept, now$key)]]
wf <- readLines(".github/workflows/r-package.yml")
gate <- as.integer(sub(".*max-cyclocomp: *([0-9]+).*", "\\1", grep("max-cyclocomp:", wf, value = TRUE)))
cat("BASELINE_OFFENDERS", nrow(base), "NOW_OFFENDERS", nrow(now), "NOW_MAX", max(now$cc), "GATE", gate, "\n")
if (length(extra)) cat("NOT_REMOVED_OR_NEW:", extra, sep = "\n  ")
if (length(changed)) cat("COMPLEXITY_CHANGED:", changed, sep = "\n  ")
stopifnot(all(targets %in% base$key), length(extra) == 0L, length(changed) == 0L, max(now$cc) == ceil, gate == ceil)
cat("CC36_PASS\n")
