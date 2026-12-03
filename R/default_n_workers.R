#' Resolve the default number of parallel workers for a pipeline stage
#'
#' Used as the default for `n_workers` across the heavy pipeline steps. Each
#' step passes its own `stage` tag so worker counts can be tuned independently
#' --- a memory-heavy stage never inherits a box-wide setting meant for a light
#' one. Resolution, in order:
#' \enumerate{
#'   \item `getOption("swereg.n_workers.<stage>")`
#'   \item the `SWEREG_N_WORKERS_<STAGE>` environment variable (stage upper-cased)
#'   \item fallback `1L` (serial)
#' }
#' The default is **1 worker everywhere**; parallelism is opt-in, per stage. For
#' example, to run the enrollment/IPW loop with 3 workers but keep the analysis
#' loop serial, set `SWEREG_N_WORKERS_S1=3` and leave `SWEREG_N_WORKERS_S3`
#' unset. Pass `n_workers` explicitly at the call site to override for a single
#' run.
#'
#' Stage tags currently used by the pipeline:
#' \describe{
#'   \item{`"rawbatch"`}{[RegistryStudy]'s `save_rawbatch()`}
#'   \item{`"skeleton"`}{[RegistryStudy]'s `process_skeletons()`}
#'   \item{`"s1"`}{[TTEPlan]'s `s1_generate_enrollments_and_ipw()` (~6 GB/worker)}
#'   \item{`"s3"`}{[TTEPlan]'s `s3_analyze()` --- peaks ~20 GB/worker on large
#'     "vs none" panels, so keep at 1 unless you have the RAM headroom}
#'   \item{`"feasibility"`}{[TTEPlan]'s `s3_feasibility()`}
#' }
#'
#' Note: `s2_generate_analysis_files_and_ipcw_pp()` does not call this
#' function. Its `n_workers` argument defaults to `1L`. It accepts a larger
#' whole number, and s2 then runs that many concurrent subprocesses.
#'
#' swereg reads no box-wide worker count. A single global knob could silently
#' leak a high worker count into a heavy stage (3 x ~20 GB s3 workers -> OOM).
#' When the deprecated `SWEREG_N_WORKERS` is set, the function warns once per
#' R session and ignores it. It reads no `getOption("swereg.n_workers")`.
#'
#' @param stage Optional character stage tag (e.g. `"s1"`, `"s3"`,
#'   `"skeleton"`, `"rawbatch"`). When `NULL`, no per-stage override is
#'   consulted and the function returns `1L`.
#' @return Integer worker count (>= 1).
#' @export
default_n_workers <- function(stage = NULL) {
  return(.default_n_workers_impl(stage))
}

#' Usable core count, never `NA`
#'
#' [parallel::detectCores()] is documented to return `NA` when it cannot
#' determine the core count. Every unguarded use of it fed that `NA` either into
#' a division -- `floor(NA / n_workers)` gives `NA` threads, which only surfaces
#' much later inside a worker's `setDTthreads()`, a long way from the cause --
#' or straight into qs2's `nthreads`. One helper, so there is one place to be
#' wrong.
#'
#' @param fallback Value to use when the core count cannot be determined.
#' @return A positive integer.
#' @noRd
.safe_n_cores <- function(fallback = 1L) {
  n <- suppressWarnings(parallel::detectCores())
  if (length(n) != 1L || is.na(n) || !is.finite(n) || n < 1L) {
    return(as.integer(fallback))
  }
  return(as.integer(n))
}

#' Threads per worker: never `NA`, never zero
#'
#' @param n_workers Positive worker count.
#' @return A positive integer.
#' @noRd
.threads_per_worker <- function(n_workers) {
  return(max(1L, .safe_n_cores() %/% max(1L, as.integer(n_workers))))
}

#' Validate a worker count, loudly
#'
#' The function checks the value before it converts it. A conversion first,
#' `as.integer(n_workers)`, silently turns `2.5` into `2`, so no later
#' validation sees the bad value.
#'
#' @param n_workers Candidate worker count.
#' @param what Caller name, for the error message.
#' @return `n_workers` as a positive integer.
#' @noRd
.validate_n_workers <- function(n_workers, what = "n_workers") {
  # The upper bound is not cosmetic. A whole double above .Machine$integer.max
  # passes every other test here, but `as.integer()` turns it into NA (with a
  # warning) -- and that NA then flows PAST this function into callers that
  # mutate state or clear the manifest before their own `n_workers <= 1L` check
  # trips on it. So it must be rejected BEFORE coercion, like every other bad
  # value, to keep the "a rejected count changes nothing" invariant true.
  if (.n_workers_not_number(n_workers) || .n_workers_out_of_range(n_workers)) {
    stop(
      what,
      ": n_workers must be a single whole number in [1, ",
      .Machine$integer.max,
      "], got: ",
      paste(utils::capture.output(utils::str(n_workers)), collapse = " "),
      call. = FALSE
    )
  }
  return(as.integer(n_workers))
}

# TRUE when `n_workers` is not one finite number. The checks run in order and
# stop at the first TRUE, so a later check never sees a vector or an NA.
.n_workers_not_number <- function(n_workers) {
  return(
    !is.numeric(n_workers) ||
      length(n_workers) != 1L ||
      is.na(n_workers) ||
      !is.finite(n_workers)
  )
}

# TRUE when the finite number `n_workers` is below 1, is not whole, or is above
# `.Machine$integer.max`.
.n_workers_out_of_range <- function(n_workers) {
  return(
    n_workers < 1L ||
      !isTRUE(n_workers == floor(n_workers)) ||
      n_workers > .Machine$integer.max
  )
}

.default_n_workers_impl <- function(stage = NULL) {
  # Deprecated box-wide global: warn once per session if it is still set so
  # stale env files (which now do nothing) get noticed.
  if (
    nzchar(Sys.getenv("SWEREG_N_WORKERS", unset = "")) &&
      !isTRUE(getOption("swereg.n_workers_global_warned"))
  ) {
    warning(
      "SWEREG_N_WORKERS is deprecated and ignored. Worker counts default to 1 ",
      "and are opt-in per stage via SWEREG_N_WORKERS_<STAGE> (e.g. ",
      "SWEREG_N_WORKERS_S1, SWEREG_N_WORKERS_SKELETON) or the equivalent ",
      "options(swereg.n_workers.<stage> = ).",
      call. = FALSE
    )
    options(swereg.n_workers_global_warned = TRUE)
  }

  # Configured values are VALIDATED, not repaired. This used to be
  # `max(1L, as.integer(opt))`, which silently turned 2.5 into 2, 0 and -1 into
  # 1, and "abc" into NA -- so a misconfigured box quietly ran a different
  # worker count than its operator had asked for, and no downstream validation
  # could recover the original value to complain about it. These names are baked
  # into a production Docker image's Renviron; a typo there deserves a sentence,
  # not a shrug.
  if (!is.null(stage)) {
    opt_name <- paste0("swereg.n_workers.", stage)
    opt <- getOption(opt_name, default = NULL)
    if (!is.null(opt) && !(length(opt) == 1L && is.na(opt))) {
      return(.validate_n_workers(opt, sprintf("options(%s)", opt_name)))
    }

    env_name <- paste0("SWEREG_N_WORKERS_", toupper(stage))
    env <- Sys.getenv(env_name, unset = "")
    if (nzchar(env)) {
      num <- suppressWarnings(as.numeric(env))
      if (is.na(num)) {
        stop(
          env_name,
          ": n_workers must be a whole number >= 1, got: ",
          encodeString(env, quote = "\""),
          call. = FALSE
        )
      }
      return(.validate_n_workers(num, env_name))
    }
  }

  return(1L)
}
