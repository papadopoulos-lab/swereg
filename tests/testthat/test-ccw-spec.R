# The specification keys of clone-censor-weight: `design` of an enrollment, and
# `treatment$regimes`, the arms with a minimum duration.
#
# The spec is spr_spec_list() of helper-sparse_rule.R, with the study text of
# doc_ready(). Enrollment "02" gets the design, and "01" stays sequential.

skip_if_not_installed("yaml")
skip_if_not_installed("withr")

cs_regimes <- function(minima = c(52L, 260L)) {
  return(lapply(minima, function(m) {
    return(list(
      id = paste0("min", m),
      name = paste("At least", m, "weeks"),
      min_weeks = m
    ))
  }))
}

cs_base <- function() return(doc_ready(spr_spec_list()))

cs_spec <- function(regimes = cs_regimes(), design = "clone_censor_weight") {
  spec <- cs_base()
  spec$enrollments[[2L]]$design <- design
  spec$enrollments[[2L]]$treatment$regimes <- regimes
  return(spec)
}

cs_write <- function(spec, envir = parent.frame()) {
  return(spr_write_spec(spec, withr::local_tempdir(.local_envir = envir)))
}

cs_message <- function(path) {
  return(tryCatch(
    {
      tteplan_read_spec(path)
      "read"
    },
    error = function(e) conditionMessage(e)
  ))
}

cs_plan <- function(spec, root) {
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (d in dirs) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  spr_write_spec(spec, dirs[1])
  return(suppressMessages(tteplan_from_spec_and_registrystudy(
    study = list(
      skeleton_files = file.path(dirs[2], "absent.qs2"),
      data_meta_dir = dirs[4]
    ),
    candidate_dir_spec = dirs[1],
    candidate_dir_tteplan = dirs[2],
    candidate_dir_results = dirs[3],
    spec_version = "v001",
    check_skeletons = FALSE
  )))
}

# The reader stops with `pattern`, and the checker gives the same text once, as
# one row of the kind `clone_censor_weight` on `path`.
cs_expect_refused <- function(spec, pattern, path) {
  file <- cs_write(spec)
  msg <- cs_message(file)
  expect_match(msg, pattern, fixed = TRUE)
  rows <- tteplan_check_spec(file)
  expect_identical(rows$kind, "clone_censor_weight")
  expect_identical(rows$path, path)
  expect_identical(rows$message, msg)
  return(invisible(msg))
}

CS_REGIMES_PATH <- "$/enrollments[]/treatment/regimes"


# ---------------------------------------------------------------------------
# What the reader accepts
# ---------------------------------------------------------------------------

test_that("a clone-censor-weight enrollment reads, with its arms by minimum", {
  file <- cs_write(cs_spec(cs_regimes(c(260, 52))))
  spec <- tteplan_read_spec(file)
  expect_identical(spec$enrollments[[2L]]$design, "clone_censor_weight")
  expect_identical(
    spec$enrollments[[2L]]$treatment$regimes,
    cs_regimes(c(52L, 260L))
  )
  expect_identical(nrow(tteplan_check_spec(file)), 0L)
})

test_that("minima at or below the enrollment period, and above every horizon, read", {
  # The contract removed both restrictions. The period of this spec is 4 weeks
  # or less, and its longest follow-up is below 2,000 weeks.
  file <- cs_write(cs_spec(cs_regimes(c(1L, 2L, 4L, 2000L))))
  expect_identical(cs_message(file), "read")
  expect_identical(nrow(tteplan_check_spec(file)), 0L)
})

test_that("a specification without the keys reads unchanged and gives the same plan", {
  old <- cs_base()
  spec <- tteplan_read_spec(cs_write(old))
  for (enr in spec$enrollments) {
    expect_false("design" %in% names(enr))
    expect_false("regimes" %in% names(enr$treatment))
  }
  stated <- old
  stated$enrollments[[1L]]$design <- "sequential"
  stated$enrollments[[2L]]$design <- "sequential"
  a <- cs_plan(old, withr::local_tempdir())
  b <- cs_plan(stated, withr::local_tempdir())
  expect_gt(nrow(a$ett), 0L)
  expect_equal(a$ett, b$ett)
  expect_identical(a$enrollment_spec(2L), b$enrollment_spec(2L))
  expect_length(unlist(.diff_specs(a$spec, b$spec)), 0L)
})


# ---------------------------------------------------------------------------
# What the reader refuses
# ---------------------------------------------------------------------------

test_that("an unknown design stops and lists the two designs", {
  for (value in list("ccw", TRUE, c("sequential", "clone_censor_weight"))) {
    cs_expect_refused(
      cs_spec(design = value),
      "Write design: sequential or design: clone_censor_weight.",
      "$/enrollments[]/design"
    )
  }
})

test_that("missing minima stop and show the lines to add", {
  no_minimum <- cs_regimes()
  no_minimum[[2L]]$min_weeks <- NULL
  cases <- list(NULL, list(), c(52L, 260L), no_minimum)
  for (regimes in cases) {
    msg <- cs_expect_refused(cs_spec(regimes), "min_weeks: 52", CS_REGIMES_PATH)
    expect_match(msg, "enrollments[2] '02'", fixed = TRUE)
  }
})

test_that("a minimum that is not a whole number of weeks stops", {
  for (value in list(0L, -4L, 52.5, "52", TRUE, c(52L, 104L), 3e9)) {
    regimes <- cs_regimes()
    regimes[[1L]]$min_weeks <- value
    cs_expect_refused(
      cs_spec(regimes),
      "one positive whole number of weeks",
      CS_REGIMES_PATH
    )
  }
})

test_that("a repeated minimum stops and names it", {
  regimes <- cs_regimes(c(52L, 260L, 52L))
  regimes[[3L]]$id <- "again"
  cs_expect_refused(
    cs_spec(regimes),
    "repeats the minimum 52. Give each regime its own min_weeks",
    CS_REGIMES_PATH
  )
})

test_that("a tolerance above 0 stops, and only for clone-censor-weight", {
  for (key in c("intervention_tolerance_weeks", "comparator_tolerance_weeks")) {
    spec <- cs_spec()
    spec$enrollments[[2L]][[key]] <- 1L
    msg <- cs_expect_refused(
      spec,
      paste0("Set ", key, ": 0"),
      paste0("$/enrollments[]/", key)
    )
    expect_match(msg, "exposure column", fixed = TRUE)
    # The other enrollment is sequential, so its tolerance stays legal.
    spec <- cs_spec()
    spec$enrollments[[1L]][[key]] <- 1L
    expect_identical(cs_message(cs_write(spec)), "read")
  }
})

test_that("intention-to-treat stops as the primary result of clone-censor-weight", {
  spec <- cs_spec()
  # doc_ready() takes the first enrollment as the primary comparison.
  spec$study$primary_result$enrollment <- "02"
  spec$study$reporting$comparisons <- list("01" = "main", "02" = "main")
  expect_identical(cs_message(cs_write(spec)), "read")
  spec$study$primary_result$estimand <- "itt"
  file <- cs_write(spec)
  msg <- cs_message(file)
  expect_match(msg, "Set study.primary_result.estimand: pp", fixed = TRUE)
  rows <- tteplan_check_spec(file)
  expect_identical(rows$kind, "read_error")
  expect_identical(rows$message, msg)
  spec$study$primary_result$enrollment <- "01"
  expect_identical(cs_message(cs_write(spec)), "read")
})

test_that("a confounder with a reserved name stops, and only for clone-censor-weight", {
  for (name in .TTE_CCW_WEEK_COLS) {
    spec <- cs_spec()
    n <- length(spec$confounders) + 1L
    spec$confounders[[n]] <- list(
      name = "Reserved",
      implementation = list(variable = name)
    )
    cs_expect_refused(
      spec,
      paste0("Rename the skeleton column `", name, "`"),
      "$/confounders[]/implementation/variable"
    )
    spec$enrollments[[2L]]$design <- NULL
    spec$enrollments[[2L]]$treatment$regimes <- NULL
    expect_identical(cs_message(cs_write(spec)), "read")
  }
})

test_that("the checker gives every problem its own row", {
  spec <- cs_spec(cs_regimes(c(52L, 52L)))
  spec$enrollments[[2L]]$comparator_tolerance_weeks <- 2L
  rows <- tteplan_check_spec(cs_write(spec))
  expect_identical(rows$kind, rep("clone_censor_weight", 2L))
  expect_setequal(
    rows$path,
    c(CS_REGIMES_PATH, "$/enrollments[]/comparator_tolerance_weeks")
  )
})

test_that("regimes in a sequential enrollment stop", {
  for (design in list(NULL, "sequential")) {
    cs_expect_refused(
      cs_spec(design = design),
      "Add design: clone_censor_weight, or delete treatment$regimes",
      CS_REGIMES_PATH
    )
  }
})

test_that("a repeated id or name of an arm stops, also one that is filled in", {
  change <- function(field, value) {
    regimes <- cs_regimes()
    regimes[[2L]][[field]] <- value
    return(regimes)
  }
  no_id <- change("id", "52")
  no_id[[1L]]$id <- NULL
  no_name <- change("name", "At least 52 weeks")
  no_name[[1L]]$name <- NULL
  cases <- list(
    list(change("id", "min52"), "repeats the id 'min52'"),
    # The comparator arm has the id `never` in the results.
    list(change("id", "never"), "repeats the id 'never'"),
    list(change("name", "At least 52 weeks"), "repeats the name"),
    # spr_enrollment() calls the comparator arm Control.
    list(change("name", "Control"), "repeats the name 'Control'"),
    list(no_id, "repeats the id '52'"),
    list(no_name, "repeats the name 'At least 52 weeks'")
  )
  for (case in cases) {
    cs_expect_refused(cs_spec(case[[1L]]), case[[2L]], CS_REGIMES_PATH)
  }
})


# ---------------------------------------------------------------------------
# The reload
# ---------------------------------------------------------------------------

test_that("a reload refuses a changed minimum, so the study needs a new s1", {
  plan <- cs_plan(cs_spec(), withr::local_tempdir())
  # Only the minimum differs. The id and the name stay.
  changed <- cs_regimes()
  changed[[2L]]$min_weeks <- 104L
  expect_warning(
    plan$reload_spec(cs_write(cs_spec(changed)), quiet = TRUE),
    "enrollments[02]$treatment$regimes",
    fixed = TRUE
  )
  expect_identical(plan$spec$enrollments[[2L]]$treatment$regimes, cs_regimes())
  # A plan from the changed specification has no completed s1.
  fresh <- cs_plan(cs_spec(changed), withr::local_tempdir())
  expect_error(
    fresh$s2_generate_analysis_files_and_ipcw_pp(),
    "s1 did not complete",
    fixed = TRUE
  )
})

test_that("a reload that changes the design stops, in both directions", {
  specs <- list(cs_base(), cs_spec())
  for (k in 1:2) {
    plan <- cs_plan(specs[[k]], withr::local_tempdir())
    before <- plan$spec
    expect_error(
      suppressWarnings(
        plan$reload_spec(cs_write(specs[[3L - k]]), quiet = TRUE)
      ),
      "changes the design of enrollment(s) 02. Build a new plan",
      fixed = TRUE
    )
    expect_identical(plan$spec, before)
  }
})

test_that("a reload copies no name when the ids or minima of the arms differ", {
  plan <- cs_plan(cs_spec(), withr::local_tempdir())
  # The name of the second arm moves to the first. A copy by minimum would
  # give two arms one name.
  new <- cs_regimes(c(52L, 104L))
  new[[1L]]$name <- "At least 260 weeks"
  suppressWarnings(plan$reload_spec(cs_write(cs_spec(new)), quiet = TRUE))
  expect_identical(plan$spec$enrollments[[2L]]$treatment$regimes, cs_regimes())
})

test_that("a reload cannot give the comparator the name of another arm", {
  # The new spec is valid: its arms have other names. The plan keeps its arms,
  # because a minimum changed, and one has the new name of the comparator.
  plan <- cs_plan(cs_spec(), withr::local_tempdir())
  new <- cs_spec(cs_regimes(c(104L, 260L)))
  new$enrollments[[2L]]$treatment$arms$comparator <- "At least 52 weeks"
  before <- plan$spec
  expect_error(
    suppressWarnings(plan$reload_spec(cs_write(new), quiet = TRUE)),
    "repeats the name 'At least 52 weeks'",
    fixed = TRUE
  )
  expect_identical(plan$spec, before)
})

test_that("a reload sees a change at the end of a long id", {
  long <- strrep("a", 100L)
  one <- two <- cs_regimes()
  one[[1L]]$id <- paste0(long, "1")
  two[[1L]]$id <- paste0(long, "2")
  plan <- cs_plan(cs_spec(one), withr::local_tempdir())
  expect_warning(
    plan$reload_spec(cs_write(cs_spec(two)), quiet = TRUE),
    "enrollments[02]$treatment$regimes",
    fixed = TRUE
  )
})

test_that("a reload copies the name of an arm, in any order of the arms", {
  plan <- cs_plan(cs_spec(), withr::local_tempdir())
  regimes <- cs_regimes()
  regimes[[2L]]$name <- "Five years or more"
  expect_warning(
    plan$reload_spec(cs_write(cs_spec(rev(regimes))), quiet = TRUE),
    NA
  )
  expect_identical(plan$spec$enrollments[[2L]]$treatment$regimes, regimes)
})
