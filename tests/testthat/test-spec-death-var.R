# The top-level spec key `death_var` names the skeleton column that is TRUE in
# the week of death.
#
#   (a) tteplan_read_spec() stops without the key, or on a value that is not
#       one column name, and shows the line to add;
#   (b) tteplan_check_spec() reports the same message as one row;
#   (c) tteplan_validate_spec() stops on a column that is absent, that is not
#       logical, or that holds a missing value outside the annual rows;
#   (d) the s1a worker makes the same check on every skeleton file, and names
#       the file;
#   (e) the key reaches `TTEDesign$death_var` and the s1 projections;
#   (f) a change of the key is structural in $reload_spec();
#   (g) a positional call written before the key existed keeps its result.
#
# The spec is spr_spec_list() of helper-sparse_rule.R.

skip_if_not_installed("yaml")
skip_if_not_installed("withr")
skip_if_not_installed("qs2")

SDV_COL <- "rd_death_any_cause"
SDV_LINE <- "death_var: rd_death_any_cause"

# Write the fixture spec with `value` under `death_var`, and return the path.
# `drop = TRUE` removes the key.
sdv_write <- function(value = SDV_COL, drop = FALSE, env = parent.frame()) {
  spec <- spr_spec_list()
  spec["death_var"] <- list(value)
  if (drop) {
    spec["death_var"] <- NULL
  }
  return(spr_write_spec(spec, withr::local_tempdir(.local_envir = env)))
}

sdv_error <- function(expr) {
  return(tryCatch(
    {
      force(expr)
      NA_character_
    },
    error = function(e) conditionMessage(e)
  ))
}

# A plan of the fixture spec on two skeleton files. `edit` changes the second
# one. The first file always passes the check of `tteplan_validate_spec()`.
sdv_two_file_plan <- function(edit, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (d in dirs) {
    dir.create(d)
  }
  sk <- spr_skeleton(n_persons = 60L)
  parts <- list(sk[id <= 30L], edit(sk[id > 30L]))
  files <- file.path(dirs[2], sprintf("skeleton_%05d.qs2", 1:2))
  for (i in 1:2) {
    qs2::qs_save(parts[[i]], files[i])
  }
  spec <- spr_spec_list()
  spec$admin_censoring_isoyearweek <- max(sk$isoyearweek)
  spr_write_spec(spec, dirs[1])
  return(suppressMessages(swereg::tteplan_from_spec_and_registrystudy(
    study = list(
      skeleton_files = files,
      data_meta_dir = dirs[4],
      load_skeleton = function(b) list(data = swereg::qs2_read(files[b]))
    ),
    candidate_dir_spec = dirs[1],
    candidate_dir_tteplan = dirs[2],
    candidate_dir_results = dirs[3],
    spec_version = "v001",
    check_skeletons = FALSE
  )))
}

sdv_run_s1 <- function(plan) {
  return(sdv_error(suppressWarnings(suppressMessages(utils::capture.output(
    plan$s1_generate_enrollments_and_ipw(
      n_workers = 1L,
      swereg_dev_path = swereg:::.swereg_dev_path(),
      check_skeletons = FALSE
    )
  )))))
}


test_that("a spec without death_var stops and shows the line to add", {
  msg <- sdv_error(swereg::tteplan_read_spec(sdv_write(drop = TRUE)))
  expect_match(msg, "death_var is missing.", fixed = TRUE)
  expect_match(msg, paste0("\n", SDV_LINE, "$"))
})

test_that("a death_var that is not one column name stops", {
  bad <- list(
    "no value" = NULL,
    "\"\"" = "",
    "5" = 5L,
    "a list" = list(column = SDV_COL),
    "\"a\", \"b\"" = c("a", "b")
  )
  for (shown in names(bad)) {
    msg <- sdv_error(swereg::tteplan_read_spec(sdv_write(bad[[shown]])))
    if (shown == "a list") {
      # The key gate refuses a mapping first, and names the path.
      expect_match(msg, "$/death_var/column", fixed = TRUE)
      next
    }
    expect_match(
      msg,
      paste0("death_var MUST be one column name. It holds: ", shown, "."),
      fixed = TRUE
    )
    expect_match(msg, SDV_LINE, fixed = TRUE)
  }
})

test_that("a longer key does not stand in for death_var", {
  spec <- spr_spec_list()
  spec$death_var <- NULL
  spec$death_variable <- SDV_COL
  expect_identical(
    swereg:::.tte_death_var_problem(spec),
    "death_var is missing."
  )
})

test_that("a spec with death_var reads, and the key keeps its value", {
  spec <- swereg::tteplan_read_spec(sdv_write())
  expect_identical(spec[["death_var"]], SDV_COL)
})

test_that("tteplan_check_spec() reports a missing key as one death_var row", {
  rows <- swereg::tteplan_check_spec(sdv_write(drop = TRUE))
  expect_identical(rows$kind, "death_var")
  expect_identical(rows$path, "$/death_var")
  expect_match(rows$message, SDV_LINE, fixed = TRUE)
  expect_identical(nrow(swereg::tteplan_check_spec(sdv_write())), 0L)
})

# The error of tteplan_validate_spec() on the fixture skeleton after `edit`, or
# NA when it passes.
sdv_validate <- function(edit = identity, spec = NULL, env = parent.frame()) {
  withr::local_options(swereg.warn_prevalent_user = FALSE)
  spec <- spec %||% swereg::tteplan_read_spec(sdv_write(env = env))
  skeleton <- edit(spr_skeleton(n_persons = 60L))
  return(sdv_error(suppressMessages(
    swereg::tteplan_validate_spec(spec, skeleton)
  )))
}

test_that("tteplan_validate_spec() passes a death column without a fault", {
  expect_identical(sdv_validate(), NA_character_)
})

test_that("tteplan_validate_spec() stops when the death column is absent", {
  expect_match(
    sdv_validate(function(d) d[, !SDV_COL, with = FALSE]),
    "death_var column 'rd_death_any_cause' not found in skeleton",
    fixed = TRUE
  )
})

test_that("tteplan_validate_spec() stops when the death column is not logical", {
  expect_match(
    sdv_validate(function(d) {
      return(d[, rd_death_any_cause := as.integer(rd_death_any_cause)])
    }),
    "death_var column 'rd_death_any_cause' must be logical, and it is integer",
    fixed = TRUE
  )
})

test_that("tteplan_validate_spec() stops on a missing weekly death value", {
  hole <- function(d) d[3:4, rd_death_any_cause := NA]
  expect_match(
    sdv_validate(hole),
    "death_var column 'rd_death_any_cause' holds a missing value in 2 weekly",
    fixed = TRUE
  )
  # The annual rows hold no week of death, so a missing value there passes.
  annual <- function(d) hole(d)[3:4, is_isoyear := TRUE]
  expect_identical(sdv_validate(annual), NA_character_)
  # A missing `is_isoyear` does not make a row annual.
  expect_match(
    sdv_validate(function(d) annual(d)[4L, is_isoyear := NA]),
    "missing value in 1 weekly",
    fixed = TRUE
  )
  # Without `is_isoyear`, a row with an ISO week is weekly.
  expect_match(
    sdv_validate(function(d) hole(d)[, is_isoyear := NULL]),
    "missing value in 2 weekly",
    fixed = TRUE
  )
})

test_that("tteplan_validate_spec() stops on a spec list without the key", {
  bare <- swereg::tteplan_read_spec(sdv_write())
  bare[["death_var"]] <- NULL
  expect_match(sdv_validate(spec = bare), SDV_LINE, fixed = TRUE)
})

test_that("s1 stops on a later skeleton file with a missing death value", {
  skip_if_not_installed("batchit")
  plan <- sdv_two_file_plan(function(d) d[5L, rd_death_any_cause := NA])
  msg <- sdv_run_s1(plan)
  # The s1a message, and not the later one of `enroll()`.
  expect_match(
    msg,
    paste0(
      "Skeleton file 'skeleton_00002.qs2': death_var column ",
      "'rd_death_any_cause' holds a missing value in 1 weekly"
    ),
    fixed = TRUE
  )
})

test_that("the s1a check reads its own file and passes the annual rows", {
  plan <- sdv_two_file_plan(identity)
  specs <- list(plan$enrollment_spec(1L), plan$enrollment_spec(2L))
  sk <- spr_skeleton(n_persons = 40L)
  check <- function(d) {
    return(sdv_error(swereg:::.s1a_check_death(d, specs, "skeleton_00007.qs2")))
  }
  expect_identical(check(sk), NA_character_)
  annual <- data.table::copy(sk)[
    2L,
    `:=`(
      rd_death_any_cause = NA,
      is_isoyear = TRUE
    )
  ]
  expect_identical(check(annual), NA_character_)
  weekly <- data.table::copy(sk)[2L, rd_death_any_cause := NA]
  expect_match(check(weekly), "^Skeleton file 'skeleton_00007.qs2': death_var")
  expect_match(
    check(sk[, !SDV_COL, with = FALSE]),
    "^Skeleton file 'skeleton_00007.qs2': death_var .* not found"
  )
})

test_that("the key reaches the design and both s1 projections", {
  plan <- sdv_two_file_plan(identity)
  es <- plan$enrollment_spec(1L)
  expect_identical(es$design$death_var, SDV_COL)
  expect_identical(unique(plan$ett$death_var), SDV_COL)
  sk <- spr_skeleton(n_persons = 40L)
  expect_true(
    SDV_COL %in%
      swereg:::.tte_canonical_needed_cols(plan$spec, list(es), names(sk))
  )
  expect_true(
    SDV_COL %in% swereg:::.tte_s1_cache_columns(sk, es, plan$spec)
  )
})

test_that("$reload_spec() refuses a changed death_var as structural", {
  plan <- sdv_two_file_plan(identity)
  spec <- plan$spec
  spec$death_var <- "rd_other_death"
  yaml_spec <- spr_spec_list()
  yaml_spec$admin_censoring_isoyearweek <- spec$admin_censoring_isoyearweek
  yaml_spec$death_var <- "rd_other_death"
  yaml::write_yaml(yaml_spec, plan$spec_path)

  expect_warning(
    suppressMessages(plan$reload_spec()),
    "death_var: rd_death_any_cause -> rd_other_death",
    fixed = TRUE
  )
  expect_identical(plan$spec[["death_var"]], SDV_COL)

  # A plan saved before the key existed.
  old <- plan$spec
  old[["death_var"]] <- NULL
  expect_identical(
    swereg:::.diff_specs(old, plan$spec),
    list(
      cosmetic = character(),
      structural = "death_var: NULL -> rd_death_any_cause"
    )
  )
})

test_that("two ETTs of one enrollment cannot name different death columns", {
  add <- function(plan, death_var, follow_up) {
    return(plan$add_one_ett(
      enrollment_id = "01",
      outcome_var = "osd_a",
      outcome_name = "A",
      follow_up = follow_up,
      confounder_vars = "age",
      time_treatment_var = "rd_intervention",
      eligible_var = "eligible",
      death_var = death_var,
      argset = list(age_group = "40_80", age_min = 40, age_max = 80)
    ))
  }
  start <- function(death_var) {
    plan <- swereg::TTEPlan$new(
      project_prefix = "sdv",
      skeleton_files = "none.qs2",
      global_max_isoyearweek = "2020-52"
    )
    return(add(plan, death_var, 52L))
  }
  mismatch <- "death_var mismatch within enrollment_id 01"
  expect_error(add(start("dead"), "died", 104L), mismatch, fixed = TRUE)
  expect_error(add(start("dead"), NULL, 104L), mismatch, fixed = TRUE)
  expect_error(add(start(NULL), "dead", 104L), mismatch, fixed = TRUE)

  same <- add(start("dead"), "dead", 104L)
  expect_identical(nrow(same$ett), 2L)
  expect_identical(same$enrollment_spec(1L)$design$death_var, "dead")
  expect_null(add(start(NULL), NULL, 104L)$enrollment_spec(1L)$design$death_var)

  # A grid that a plan saved without the column knows no death.
  old <- start(NULL)
  old$ett[, death_var := NULL]
  expect_null(old$enrollment_spec(1L)$design$death_var)
  expect_error(add(old, "dead", 104L), mismatch, fixed = TRUE)
})

test_that("TTEDesign holds death_var, and print() says when no death is known", {
  make <- function(...) {
    return(swereg::TTEDesign$new(
      treatment_var = "tx",
      outcome_vars = "y",
      confounder_vars = "age",
      follow_up_time = 52L,
      ...
    ))
  }
  expect_null(make()$death_var)
  expect_output(
    print(make()),
    "Death: not known (death_var is NULL)",
    fixed = TRUE
  )
  expect_output(
    print(make(death_var = "dead")),
    "Death: column dead",
    fixed = TRUE
  )
  for (bad in list("", NA_character_, c("a", "b"), 1L, TRUE)) {
    expect_error(
      make(death_var = bad),
      "death_var must be one column name or NULL",
      fixed = TRUE
    )
  }
})

test_that("the Study Specification sheet names the death column", {
  skip_if_not_installed("openxlsx")
  out <- withr::local_tempfile(fileext = ".xlsx")
  suppressMessages(swereg::tteplan_excel_spec_summary(sdv_write(), out))
  cells <- openxlsx::read.xlsx(
    out,
    sheet = "Study Specification",
    colNames = FALSE,
    skipEmptyRows = FALSE
  )
  expect_identical(cells[cells[[1]] %in% "Death column:", 2], SDV_COL)
})

# --- calls written before `death_var` existed -------------------------------------
#
# fixtures/death-var-null-0a46d75f.rds holds the result of both calls on the
# code of commit 0a46d75f, under `design_call` and `ett_call`.

# Every argument of TTEDesign$new() before `death_var`, by position. Each value
# differs from the default, except the two that exclude each other.
sdv_old_design_call <- function() {
  design <- swereg::TTEDesign$new(
    "person",
    "trial",
    "tx",
    c("y1", "y2"),
    c("age", "sex"),
    52L,
    "sex",
    "from",
    "to",
    "on_tx",
    "ok",
    list(sentinel = "row_presence"),
    2L,
    3L,
    NULL,
    "2020-10",
    2L
  )
  fields <- setdiff(
    names(swereg::TTEDesign$public_fields),
    "death_var"
  )
  return(mget(fields, envir = design))
}

# Every argument of $add_one_ett() before `death_var`, by position.
sdv_old_ett_call <- function() {
  plan <- swereg::TTEPlan$new(
    project_prefix = "sdv",
    skeleton_files = "none.qs2",
    global_max_isoyearweek = "2020-52"
  )
  plan$add_one_ett(
    "01",
    "osd_a",
    "A",
    52L,
    c("age", "sex"),
    "sex",
    "rd_intervention",
    "eligible",
    list(sentinel = "row_presence"),
    2L,
    3L,
    list(age_group = "40_80", age_min = 40, age_max = 80),
    TRUE
  )
  return(as.list(plan$ett)[setdiff(names(plan$ett), "death_var")])
}

sdv_head_fixture <- function() {
  return(readRDS(
    testthat::test_path("fixtures", "death-var-null-0a46d75f.rds")
  ))
}

test_that("an old positional call of TTEDesign$new() keeps its result", {
  want <- sdv_head_fixture()$design_call
  expect_identical(want$intervention_tolerance_weeks, 2L)
  expect_identical(want$admin_censor_isoyearweek, "2020-10")
  got <- tryCatch(sdv_old_design_call(), error = conditionMessage)
  expect_identical(got, want)
  expect_identical(
    utils::tail(
      names(formals(swereg::TTEDesign$public_methods$initialize)),
      1L
    ),
    "death_var"
  )
})

test_that("an old positional call of $add_one_ett() keeps its result", {
  want <- sdv_head_fixture()$ett_call
  expect_identical(want$comparator_tolerance_weeks, 3L)
  expect_true(want$feasibility_horizon)
  got <- tryCatch(sdv_old_ett_call(), error = conditionMessage)
  expect_identical(got, want)
  expect_identical(
    utils::tail(names(formals(swereg::TTEPlan$public_methods$add_one_ett)), 1L),
    "death_var"
  )
})
