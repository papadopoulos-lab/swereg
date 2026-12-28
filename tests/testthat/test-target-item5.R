# TARGET item 5 and two sentences of the SAP and methods templates.
#
# The checklist test reads the GENERATED checklist. The template tests read
# the template files that `tteplan_sap()` and the methods text start from.
# Death is a competing event, so no risk is a net risk. "Cause-specific" names a
# hazard.
# The negative-control trials have their own new-user criterion, so they do
# not share the eligibility criteria of the trials of the intervention.

skip_if_not_installed("qs2")
skip_if_not_installed("withr")

# `.ti5_build()` repeats `.tcp_build()` from `test-target-checklist-prose.R`.
# testthat evaluates each test file in its own environment.
.ti5_build <- function(dir) {
  dir_spec <- file.path(dir, "spec")
  dir_tteplan <- file.path(dir, "tteplan")
  dir_results <- file.path(dir, "results")
  dir_meta <- file.path(dir, "meta")
  for (d in c(dir_spec, dir_tteplan, dir_results, dir_meta)) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  sk <- ttm_skeleton(
    "A",
    n_persons = 20L,
    date_max = "2016-12-31",
    n_init_periods = 4L
  )
  skel <- file.path(dir_tteplan, "skel_a.qs2")
  qs2::qs_save(sk, skel)
  ttm_write_spec(
    file.path(dir_spec, "spec_v001.yaml"),
    "ti5",
    "ri_highrisk",
    admin = max(sk$isoyearweek, na.rm = TRUE)
  )
  return(swereg::tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = skel, data_meta_dir = dir_meta),
    candidate_dir_spec = dir_spec,
    candidate_dir_tteplan = dir_tteplan,
    candidate_dir_results = dir_results,
    spec_version = "v001",
    check_skeletons = FALSE
  ))
}

.ti5_template <- function(name) {
  path <- system.file("templates", name, package = "swereg")
  expect_true(nzchar(path) && file.exists(path))
  return(swereg:::.doc_template(tools::file_path_sans_ext(name))$text)
}

test_that("the checklist prints item 5, Data sources, between item 4 and item 6a", {
  dir <- withr::local_tempdir()
  plan <- .ti5_build(dir)
  # `.target_bold()` and `.target_dim()` wrap text in ANSI escapes.
  lines <- gsub(
    "\033\\[[0-9;]*m",
    "",
    utils::capture.output(plan$print_target_checklist())
  )
  i4 <- grep("Item 4\\. ", lines)
  i5 <- grep("Item 5\\. ", lines)
  i6a <- grep("Item 6a\\. ", lines)
  expect_length(i4, 1L)
  expect_length(i5, 1L)
  expect_length(i6a, 1L)
  expect_true(i4 < i5 && i5 < i6a)
  expect_match(lines[i5], "Item 5. Data sources.", fixed = TRUE)
  guidance <- paste(lines[i5:(i6a - 1L)], collapse = "\n")
  expect_match(
    guidance,
    paste(
      "Cite the data sources used for the analyses and for each one",
      "describe the following: original purpose, type, the geographic",
      "locations, setting and time period. If relevant, describe how the",
      "data were linked or pooled."
    ),
    fixed = TRUE
  )
})

test_that("the SAP and methods templates call death a competing event", {
  sap <- .ti5_template("sap.md")
  methods <- .ti5_template("methods.md")
  expect_match(
    sap,
    "Death without the outcome is a competing event",
    fixed = TRUE
  )
  expect_match(
    methods,
    "Death without the outcome was a competing event",
    fixed = TRUE
  )
  expect_false(grepl("net risk", sap, fixed = TRUE))
  expect_false(grepl("net risk", methods, fixed = TRUE))
  expect_false(grepl("cause-specific", sap, fixed = TRUE))
  expect_false(grepl("cause-specific", methods, fixed = TRUE))
})

test_that("no template or vignette says the negative-control trials share the eligibility criteria", {
  sap <- .ti5_template("sap.md")
  methods <- .ti5_template("methods.md")
  expect_match(
    sap,
    paste(
      "have their own population and eligibility criteria, and the same",
      "weights and analysis as the trials of `[intervention]`"
    ),
    fixed = TRUE
  )
  expect_match(
    methods,
    paste(
      "had their own population and eligibility criteria, and the same",
      "weights and analysis as the trials of `[intervention]`"
    ),
    fixed = TRUE
  )
  expect_false(grepl("same eligibility criteria", sap, fixed = TRUE))
  expect_false(grepl("same eligibility criteria", methods, fixed = TRUE))
  # The vignette source exists in a source tree, not in an installed package.
  vig <- testthat::test_path("..", "..", "vignettes", "tte-methodology.Rmd")
  skip_if_not(file.exists(vig), "vignette source not available")
  txt <- paste(readLines(vig, warn = FALSE), collapse = "\n")
  expect_false(grepl("same eligibility criteria", txt, fixed = TRUE))
  expect_match(
    txt,
    "It has its own eligibility criteria, and the same weights and analysis",
    fixed = TRUE
  )
})
