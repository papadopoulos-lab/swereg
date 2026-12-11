# A washout reads the weeks before time zero. The window
# `lifetime_before_and_after_baseline` reads the weeks after time zero too, so
# a washout type on that window cannot hold. `.tte_exclusion_rule()` tests the
# window first and would drop the type without a message. `tteplan_read_spec()`
# refuses the combination, and `tteplan_check_spec()` reports it as one row.
#
# Each spec here is `fixtures/spec_3x2x2.yaml` with one edit.

skip_if_not_installed("yaml")

ww_spec <- function() {
  return(yaml::read_yaml(testthat::test_path("fixtures", "spec_3x2x2.yaml")))
}

ww_write <- function(spec) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- file.path(dir, "spec_3x2x2.yaml")
  yaml::write_yaml(spec, path)
  return(path)
}

ww_window <- "lifetime_before_and_after_baseline"

# The global exclusion "Lifetime exclusion", with a washout type.
ww_global_spec <- function(type = "no_prior_value", window = ww_window) {
  spec <- ww_spec()
  spec$exclusion_criteria[[1]]$implementation$type <- type
  spec$exclusion_criteria[[1]]$implementation$window <- window
  return(spec)
}

# Enrollment 02 gains an additional exclusion with a washout type.
ww_additional_spec <- function() {
  spec <- ww_spec()
  spec$enrollments[[2]]$additional_exclusion <- list(list(
    name = "Prior Y washout",
    implementation = list(
      source_variable = "osd_y",
      window = ww_window,
      type = "only_prior_value"
    )
  ))
  return(spec)
}

ww_read_error <- function(spec) {
  path <- ww_write(spec)
  return(tryCatch(
    {
      tteplan_read_spec(path)
      NA_character_
    },
    error = function(e) conditionMessage(e)
  ))
}


test_that("read_spec refuses a global washout on the all-time window", {
  msg <- ww_read_error(ww_global_spec())
  expect_false(is.na(msg))
  expect_match(msg, "Lifetime exclusion", fixed = TRUE)
  expect_match(msg, "no_prior_value", fixed = TRUE)
  expect_match(msg, "lifetime_before_and_after_baseline", fixed = TRUE)
  expect_match(msg, "lifetime_before_baseline.", fixed = TRUE)
})


test_that("read_spec refuses an additional_exclusion washout on the all-time window", {
  msg <- ww_read_error(ww_additional_spec())
  expect_false(is.na(msg))
  expect_match(msg, "Prior Y washout", fixed = TRUE)
  expect_match(msg, "only_prior_value", fixed = TRUE)
  expect_match(msg, "lifetime_before_and_after_baseline", fixed = TRUE)
  expect_match(msg, "additional_exclusion[1]", fixed = TRUE)
})


test_that("check_spec reports a global washout on the all-time window as one row", {
  r <- NULL
  expect_no_error(r <- tteplan_check_spec(ww_write(ww_global_spec())))
  expect_identical(nrow(r), 1L)
  expect_identical(r$kind, "washout_lifetime_window")
  expect_identical(r$path, "$/exclusion_criteria[]/implementation/window")
  expect_match(r$message, "Lifetime exclusion", fixed = TRUE)
  expect_identical(r$message, ww_read_error(ww_global_spec()))
})


test_that("check_spec reports an additional_exclusion washout on the all-time window as one row", {
  r <- NULL
  expect_no_error(r <- tteplan_check_spec(ww_write(ww_additional_spec())))
  expect_identical(nrow(r), 1L)
  expect_identical(r$kind, "washout_lifetime_window")
  expect_identical(
    r$path,
    "$/enrollments[]/additional_exclusion[]/implementation/window"
  )
  expect_match(r$message, "Prior Y washout", fixed = TRUE)
  expect_identical(r$message, ww_read_error(ww_additional_spec()))
})


test_that("the all-time window without a type, and a washout before baseline, read as before", {
  spec <- ww_spec()
  spec$exclusion_criteria[[1]]$implementation$window <- ww_window
  expect_no_error(tteplan_read_spec(ww_write(spec)))
  expect_identical(nrow(tteplan_check_spec(ww_write(spec))), 0L)

  washout <- ww_global_spec(window = "lifetime_before_baseline")
  expect_no_error(tteplan_read_spec(ww_write(washout)))
  expect_identical(nrow(tteplan_check_spec(ww_write(washout))), 0L)
})
