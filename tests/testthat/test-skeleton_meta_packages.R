# The `packages` field of the skeleton meta: one entry per build step
# (`framework`, then each randvars step) with the package versions loaded
# directly after that step ran, in the process that ran it.
#
# Two kinds of evidence. `stats4` ships with R and swereg does not load it, so
# a step that calls `stats4::` shows when an entry was taken. Where a test asks
# WHICH run took an entry, it mocks `.loaded_package_versions()` with a counter,
# so every entry carries the number of the call that made it.

skip_if_not_installed("data.table")
skip_if_not_installed("withr")

# The functions cross a process boundary in the worker test, so each one is
# self-contained.
.smp_framework <- function(batch_data, config) {
  return(data.table::data.table(
    id = batch_data[["grp1"]]$lopnr,
    isoyear = 2020L,
    isoyearweek = "2020-01",
    is_isoyear = FALSE
  ))
}
# The same base table, and the only call in its tests that loads stats4.
.smp_framework_stats4 <- function(batch_data, config) {
  return(data.table::data.table(
    id = batch_data[["grp1"]]$lopnr,
    isoyear = 2020L,
    isoyearweek = "2020-01",
    is_isoyear = FALSE,
    has_mle = is.function(stats4::mle)
  ))
}
.smp_plain <- function(skeleton, batch_data, config) {
  skeleton[, rv_plain := 1L]
  return(invisible(skeleton))
}
.smp_stats4 <- function(skeleton, batch_data, config) {
  skeleton[, rv_stats4 := is.function(stats4::mle)]
  return(invisible(skeleton))
}
.smp_last <- function(skeleton, batch_data, config) {
  skeleton[, rv_last := 1L]
  return(invisible(skeleton))
}
.smp_last_edited <- function(skeleton, batch_data, config) {
  skeleton[, rv_last := 2L]
  return(invisible(skeleton))
}

# One study with `n_batches` batches of 3 persons and the given steps.
.smp_study <- function(
  steps,
  n_batches = 1L,
  framework = .smp_framework,
  env = parent.frame()
) {
  dir <- withr::local_tempdir(.local_envir = env)
  study <- RegistryStudy$new(
    data_rawbatch_dir = dir,
    group_names = "grp1",
    batch_size = 3L
  )
  ids <- seq_len(3L * n_batches)
  study$set_ids(ids)
  study$save_rawbatch("grp1", data.table::data.table(lopnr = ids))
  study$register_framework(framework)
  .smp_set_steps(study, steps)
  return(study)
}

# Replace the registered steps. A user does this by editing the setup script.
.smp_set_steps <- function(study, steps) {
  study$randvars_fns <- list()
  for (nm in names(steps)) {
    study$register_randvars(nm, steps[[nm]])
  }
  return(invisible(study))
}

# An explicit batch list writes no manifest, as in test-trim-phase.R.
# One worker runs the batches in this process, where a mock applies.
.smp_run <- function(study, n_workers = 1L) {
  invisible(utils::capture.output(suppressMessages(
    study$process_skeletons(
      batches = seq_len(study$n_batches),
      n_workers = n_workers
    )
  )))
  return(study$load_skeleton_meta(1L)$packages)
}

# Every call returns `c(call = "<n>")`, with n counted over the whole test.
.smp_mock_counter <- function(env = parent.frame()) {
  n <- 0L
  testthat::local_mocked_bindings(
    .loaded_package_versions = function() {
      n <<- n + 1L
      return(c(call = as.character(n)))
    },
    .package = "swereg",
    .env = env
  )
  return(invisible(NULL))
}
.smp_calls <- function(packages) {
  return(vapply(packages, function(p) p[["call"]], character(1)))
}

# Turn a saved skeleton into one that a swereg before 27.3.47 wrote.
.smp_strip_packages <- function(study) {
  sk <- study$load_skeleton(1L)
  sk$framework_packages <- NULL
  for (nm in names(sk$randvars_state)) {
    sk$randvars_state[[nm]]$packages <- NULL
  }
  study$save_skeleton(sk)
  return(invisible(sk))
}

test_that("each entry holds the versions loaded directly after its step", {
  if ("stats4" %in% loadedNamespaces()) {
    unloadNamespace("stats4")
  }
  study <- .smp_study(list(plain = .smp_plain, uses_stats4 = .smp_stats4))
  packages <- .smp_run(study)

  expect_identical(names(packages), c("framework", "plain", "uses_stats4"))
  expect_false("stats4" %in% names(packages$framework))
  expect_false("stats4" %in% names(packages$plain))
  expect_identical(
    packages$uses_stats4[["stats4"]],
    as.character(utils::packageVersion("stats4"))
  )
  for (entry in packages) {
    expect_identical(
      entry[["swereg"]],
      as.character(unname(getNamespaceVersion("swereg")))
    )
  }
})

test_that("the framework entry is taken after the framework function", {
  if ("stats4" %in% loadedNamespaces()) {
    unloadNamespace("stats4")
  }
  study <- .smp_study(
    list(plain = .smp_plain),
    framework = .smp_framework_stats4
  )
  expect_false("stats4" %in% loadedNamespaces())
  packages <- .smp_run(study)
  expect_true("stats4" %in% names(packages$framework))
})

test_that("a step that does not run again keeps its entry", {
  .smp_mock_counter()
  study <- .smp_study(list(plain = .smp_plain, last = .smp_last))
  expect_identical(
    .smp_calls(.smp_run(study)),
    c(framework = "1", plain = "2", last = "3")
  )
  .smp_set_steps(study, list(plain = .smp_plain, last = .smp_last_edited))
  expect_identical(
    .smp_calls(.smp_run(study))[c("framework", "plain")],
    c(framework = "1", plain = "2")
  )
})

test_that("a step that runs again gets a new entry", {
  .smp_mock_counter()
  study <- .smp_study(list(plain = .smp_plain, last = .smp_last))
  .smp_run(study)
  .smp_set_steps(study, list(plain = .smp_plain, last = .smp_last_edited))
  expect_identical(.smp_calls(.smp_run(study))[["last"]], "4")
})

test_that("a removed step loses its entry", {
  .smp_mock_counter()
  study <- .smp_study(list(plain = .smp_plain, last = .smp_last))
  .smp_run(study)
  .smp_set_steps(study, list(plain = .smp_plain))
  expect_identical(
    .smp_calls(.smp_run(study)),
    c(framework = "1", plain = "2")
  )
})

test_that("a full rebuild starts with no entries", {
  .smp_mock_counter()
  study <- .smp_study(list(plain = .smp_plain, last = .smp_last))
  .smp_run(study)
  study$register_framework(function(batch_data, config) {
    return(data.table::data.table(
      id = batch_data[["grp1"]]$lopnr,
      isoyear = 2021L,
      isoyearweek = "2021-01",
      is_isoyear = FALSE
    ))
  })
  .smp_set_steps(study, list(last = .smp_last))
  expect_identical(
    .smp_calls(.smp_run(study)),
    c(framework = "4", last = "5")
  )
})

test_that("a refresh of the record alone changes no entry", {
  .smp_mock_counter()
  study <- .smp_study(list(plain = .smp_plain))
  before <- .smp_run(study)
  built_at <- study$load_skeleton_meta(1L)$built_at
  # A population spec that the meta lacks takes the refresh path.
  study$population_by_specs <- list("isoyear")
  after <- .smp_run(study)
  meta <- study$load_skeleton_meta(1L)
  expect_gt(as.numeric(meta$built_at), as.numeric(built_at))
  expect_length(meta$population_aggregations, 1L)
  expect_identical(after, before)
  expect_identical(.smp_calls(after), c(framework = "1", plain = "2"))
})

test_that("a step from before this change has no entry", {
  .smp_mock_counter()
  study <- .smp_study(list(plain = .smp_plain))
  .smp_run(study)
  .smp_strip_packages(study)
  expect_false("packages" %in% names(study$load_skeleton_meta(1L)))

  # Nothing changed, so nothing runs and the field stays absent.
  expect_null(.smp_run(study))

  # A new step runs alone, and only that step gets an entry.
  .smp_set_steps(study, list(plain = .smp_plain, last = .smp_last))
  expect_identical(.smp_calls(.smp_run(study)), c(last = "3"))
})

test_that("a skeleton with an old sync_randvars() body still gets entries", {
  .smp_mock_counter()
  study <- .smp_study(list(plain = .smp_plain))
  .smp_run(study)
  # An older swereg held the replay loop in the method. The file carries that
  # body, and it records no versions.
  sk <- .smp_strip_packages(study)
  unlockBinding("sync_randvars", sk)
  sk$sync_randvars <- function(
    randvars_fns,
    randvars_hashes,
    batch_data_loader,
    config
  ) {
    for (nm in setdiff(names(randvars_fns), names(self$randvars_state))) {
      before <- data.table::copy(names(self$data))
      randvars_fns[[nm]](self$data, batch_data_loader(), config)
      self$randvars_state[[nm]] <- list(
        fn_hash = unname(randvars_hashes[[nm]]),
        added_columns = setdiff(names(self$data), before)
      )
    }
    return(invisible(self))
  }
  environment(sk$sync_randvars) <- sk$.__enclos_env__
  lockBinding("sync_randvars", sk)
  study$save_skeleton(sk)

  .smp_set_steps(study, list(plain = .smp_plain, last = .smp_last))
  expect_identical(names(.smp_run(study)), "last")
  expect_true("rv_last" %in% names(study$load_skeleton(1L)$data))
})

test_that("the entries enter no hash and start no rebuild", {
  study <- .smp_study(list(plain = .smp_plain))
  .smp_run(study)
  with_entries <- study$load_skeleton(1L)$pipeline_identity()
  sk <- .smp_strip_packages(study)
  expect_identical(sk$pipeline_identity(), with_entries)
  expect_identical(with_entries, study$pipeline_identity())

  # The next run takes the fast path, so the record is not written again.
  built_at <- study$load_skeleton_meta(1L)$built_at
  .smp_run(study)
  expect_identical(study$load_skeleton_meta(1L)$built_at, built_at)
})

test_that("the meta holds the versions of a step once", {
  study <- .smp_study(list(plain = .smp_plain))
  .smp_run(study)
  meta <- study$load_skeleton_meta(1L)
  expect_identical(names(meta$packages), c("framework", "plain"))
  expect_identical(
    names(meta$randvars_state$plain),
    c("fn_hash", "added_columns")
  )
})

test_that("a worker records its own packages, and a later run keeps them", {
  skip_on_cran() # spawns subprocesses
  if ("stats4" %in% loadedNamespaces()) {
    unloadNamespace("stats4")
  }
  study <- .smp_study(
    list(uses_stats4 = .smp_stats4, last = .smp_last),
    n_batches = 2L
  )
  first <- .smp_run(study, n_workers = 2L)
  expect_false("stats4" %in% loadedNamespaces())
  expect_identical(names(first), c("framework", "uses_stats4", "last"))
  expect_false("stats4" %in% names(first$framework))
  expect_true("stats4" %in% names(first$uses_stats4))

  # Only `last` runs, in a new worker that never loads stats4.
  .smp_set_steps(
    study,
    list(uses_stats4 = .smp_stats4, last = .smp_last_edited)
  )
  second <- .smp_run(study, n_workers = 2L)
  expect_identical(
    second[c("framework", "uses_stats4")],
    first[c("framework", "uses_stats4")]
  )
  expect_true("stats4" %in% names(first$last))
  expect_false("stats4" %in% names(second$last))
})

test_that("the framework entry is taken in the worker that ran the framework", {
  skip_on_cran() # spawns subprocesses
  if ("stats4" %in% loadedNamespaces()) {
    unloadNamespace("stats4")
  }
  study <- .smp_study(
    list(plain = .smp_plain),
    n_batches = 2L,
    framework = .smp_framework_stats4
  )
  packages <- .smp_run(study, n_workers = 2L)
  # The parent never loads stats4, so only a worker can supply it.
  expect_false("stats4" %in% loadedNamespaces())
  expect_true("stats4" %in% names(packages$framework))
})
