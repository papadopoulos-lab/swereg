build <- list(
  classifier = "add_x",
  package_version = "1.0.0",
  pre2dup_categories = c("A1", "A2"),
  columns = c("rd_a", "rd_b")
)
skeleton_with <- function(record) {
  d <- data.table::data.table(id = 1L)
  data.table::setattr(d, "exposure_build", record)
  return(d)
}
check <- function(record, plan = build) {
  return(swereg:::.s1a_check_exposure_build(
    skeleton_with(record),
    plan,
    "skeleton_00002.qs2"
  ))
}

test_that("s1a accepts a skeleton with the exposure build of the plan", {
  expect_no_error(check(build))
  expect_no_error(check(NULL, plan = NULL))
})

test_that("s1a stops on a skeleton with another exposure build or none", {
  other <- build
  other$package_version <- "0.9.0"
  expect_error(check(other), "skeleton_00002.qs2.*package_version differs")
  other <- build
  other$pre2dup_categories <- "A1"
  expect_error(check(other), "pre2dup_categories differs")
  expect_error(check(NULL), "carries no record")
})

test_that("s1 reads the record of every skeleton file before it enrolls anybody", {
  run <- spr_run_s1()
  withr::defer(unlink(run$root, recursive = TRUE))
  plan <- run$plan
  path <- file.path(run$root, "tteplan", SPR_SKELETON)
  s1 <- function() {
    return(suppressWarnings(invisible(utils::capture.output(
      plan$s1_generate_enrollments_and_ipw(
        n_workers = 1L,
        swereg_dev_path = swereg:::.swereg_dev_path(),
        check_skeletons = FALSE
      )
    ))))
  }
  plan$document_sources <- list(exposure_build = build)
  expect_error(s1(), "carries no record of its exposure build")
  sk <- run$sk
  other <- build
  other$package_version <- "0.9.0"
  data.table::setattr(sk, "exposure_build", other)
  qs2::qs_save(sk, path)
  expect_error(s1(), "package_version differs")
  data.table::setattr(sk, "exposure_build", build)
  qs2::qs_save(sk, path)
  expect_no_error(s1())
  expect_gt(nrow(plan$get_attrition()), 0L)
})
