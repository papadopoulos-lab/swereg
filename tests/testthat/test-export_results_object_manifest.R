# =============================================================================
# The manifest of `results.qs2`, and the stamps it comes from (swereg#77)
# =============================================================================
#
# s3 stamps the spec, the files and the package versions on every result it
# stores. `$export_tables()` copies them into the manifest that
# `writeit::write_results()` writes. The first fixture runs s1, s2, s3 and the
# export through the real workers. Its study folder holds `specs/` and
# `results/`, and the data files are in another folder.

skip_if_not_installed("openxlsx")
skip_if_not_installed("withr")

.rm_cache <- new.env()
# The package entries of the skeletons when s1 runs.
.rm_packages_s1 <- list(list(
  batches = 1L,
  packages = list(framework = c(mht = "1.0"), lisa = c(mht = "1.1"))
))

.rm_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("qs2")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("yaml")
  dev_tree <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  skip_if_not(
    file.exists(file.path(dev_tree, "R", "batch_adapter.R")),
    "package source tree not available"
  )
}

# The plan after s3, saved, and the export of it. Built once per file. Each
# test that changes the plan loads its own copy with `.rm_load()`.
.rm_fixture <- function() {
  if (!is.null(.rm_cache$fx)) {
    return(.rm_cache$fx)
  }
  root <- withr::local_tempdir(.local_envir = testthat::teardown_env())
  home <- file.path(root, "study")
  dirs <- list(
    spec = file.path(home, "specs"),
    results = file.path(home, "results"),
    tteplan = file.path(root, "data"),
    meta = file.path(root, "meta")
  )
  for (d in dirs) {
    dir.create(d, recursive = TRUE)
  }
  sk <- ttm_skeleton("A", n_persons = 2500L, seed = 2026L)
  skel_path <- file.path(dirs$tteplan, "skel_a.qs2")
  qs2::qs_save(sk, skel_path)
  spec_file <- file.path(dirs$spec, "spec_v001.yaml")
  ttm_write_spec(
    spec_file,
    "ttmrm",
    "rd_age_continuous",
    admin = sk[, max(isoyearweek, na.rm = TRUE)]
  )
  yaml::write_yaml(doc_ready(yaml::read_yaml(spec_file)), spec_file)
  # s1 freezes the summary of the study. Its columns are not the ones the spec
  # reads, which no test here looks at.
  plan <- swereg::tteplan_from_spec_and_registrystudy(
    study = list(
      skeleton_files = skel_path,
      data_meta_dir = dirs$meta,
      summary = list(
        meta = list(is_complete = TRUE),
        columns = data.table::data.table(
          column_name = "rd_other",
          entry_label = "other",
          entry_fingerprint = "0",
          n_persons_with = 10L,
          n_person_weeks_with = 10L,
          n_person_years_with = 0L
        ),
        packages = .rm_packages_s1
      )
    ),
    candidate_dir_spec = dirs$spec,
    candidate_dir_tteplan = dirs$tteplan,
    candidate_dir_results = dirs$results,
    spec_version = "v001",
    document_sources = doc_sources(),
    check_skeletons = FALSE
  )
  dev <- ttm_dev_path()
  invisible(utils::capture.output(suppressMessages(suppressWarnings({
    plan$s1_generate_enrollments_and_ipw(
      n_workers = 1L,
      swereg_dev_path = dev,
      check_skeletons = FALSE
    )
    plan$s2_generate_analysis_files_and_ipcw_pp(
      n_workers = 1L,
      swereg_dev_path = dev
    )
    plan$s3_analyze(n_workers = 2L, swereg_dev_path = dev)
  }))))
  plan$save()
  .rm_cache$fx <- list(
    home = home,
    dirs = dirs,
    spec_file = spec_file,
    plan = plan,
    results = .rm_export(plan)
  )
  return(.rm_cache$fx)
}

.rm_load <- function(fx) {
  return(suppressMessages(suppressWarnings(
    swereg::tteplan_locate_and_load(fx$dirs$tteplan)
  )))
}

# Export to a new directory and read `results.qs2` back.
.rm_export <- function(plan, ...) {
  dir <- withr::local_tempdir()
  invisible(utils::capture.output(suppressMessages(suppressWarnings(
    plan$export_tables(path = file.path(dir, "tables.xlsx"), ...)
  ))))
  return(qs2_read(file.path(dir, "results.qs2")))
}

# What the operating system says about files of the data folder.
.rm_records <- function(fx, files) {
  files <- sort(unique(files), method = "radix")
  info <- file.info(file.path(fx$dirs$tteplan, files))
  return(data.frame(
    file = files,
    size = as.numeric(info$size),
    mtime = as.numeric(info$mtime)
  ))
}

.rm_md5 <- function(path) {
  return(unname(tools::md5sum(path)))
}

.rm_digest <- function(spec) {
  return(digest::digest(spec, algo = "md5", serializeVersion = 2L))
}

test_that("s3 stamps the spec, its files and its packages on each stored result", {
  .rm_skip()
  fx <- .rm_fixture()
  plan <- fx$plan
  ett <- plan$ett
  expect_gt(length(plan$results_ett), 0L)

  # One ETT reads the per-protocol file and the intention-to-treat file, in
  # different workers. Its result names both.
  for (eid in names(plan$results_ett)) {
    i <- match(eid, ett$ett_id)
    expect_identical(
      plan$results_ett[[eid]][["data_files"]],
      .rm_records(fx, c(ett$file_analysis[i], ett$file_analysis_itt[i])),
      label = eid
    )
  }
  # An enrollment reads its smallest analysis file and its raw file.
  for (eid in names(plan$results_enrollment)) {
    rows <- ett[ett$enrollment_id == eid]
    size <- file.size(file.path(fx$dirs$tteplan, rows$file_analysis))
    expect_identical(
      plan$results_enrollment[[eid]][["data_files"]],
      .rm_records(
        fx,
        c(rows$file_analysis[which.min(size)], rows$file_raw[1L])
      ),
      label = eid
    )
  }
  for (r in c(plan$results_ett, plan$results_enrollment)) {
    expect_identical(r[["spec_md5_s3"]], .rm_md5(fx$spec_file))
    expect_identical(r[["spec_digest_s3"]], .rm_digest(plan$spec))
    for (pkg in c("swereg", "data.table", "qs2")) {
      expect_identical(
        r[["packages_s3"]][[pkg]],
        as.character(utils::packageVersion(pkg))
      )
    }
  }
  # Each worker reads a qs2 file.
  expect_true(all(vapply(
    plan$results_ett,
    function(r) "qs2" %in% names(r[["packages_s3"]]),
    logical(1)
  )))
})

test_that("results.qs2 passes each check of writeit in its study folder", {
  .rm_skip()
  fx <- .rm_fixture()
  found <- writeit::check_results(fx$results, home = fx$home)
  expect_true("results_current" %in% found$rule)
  expect_identical(
    unique(found$status),
    "PASS",
    info = paste(found$rule, found$status, found$detail, collapse = "\n")
  )
})

test_that("an s3 worker takes its package versions after the analysis", {
  # A package that `pkg::` loads during the analysis MUST be in the stamp. The
  # mock of the analysis says when it ran, because the workers of the fixture
  # can load every package before it.
  path <- withr::local_tempfile(fileext = ".qs2")
  qs2::qs_save(list(swereg_version_s2 = "27.3.48"), path)
  analysed <- FALSE
  testthat::local_mocked_bindings(
    .s3_ett_dispatch = function(...) {
      analysed <<- TRUE
      return(list(slot = 1))
    },
    .loaded_package_versions = function() {
      return(c(taken = if (analysed) "after" else "before"))
    },
    .package = "swereg"
  )
  res <- swereg:::.s3_ett_worker(
    analysis_path = path,
    method = "rates",
    weight_col = "ipw",
    ett_id = "ETT00001",
    n_threads = 1L
  )
  expect_identical(res$packages_s3, c(taken = "after"))
})

test_that("the manifest names the spec, each file once and the packages", {
  .rm_skip()
  fx <- .rm_fixture()
  m <- fx$results$manifest
  plan <- fx$plan
  expect_identical(m$writer$package, "writeit")
  expect_identical(m$version, "v001")
  expect_identical(
    m$source_md5,
    c("specs/spec_v001.yaml" = .rm_md5(fx$spec_file))
  )
  expect_identical(
    m$data_files,
    .rm_records(
      fx,
      c(plan$ett$file_analysis, plan$ett$file_analysis_itt, plan$ett$file_raw)
    )
  )
  expect_identical(m$spec_md5_s3, .rm_md5(fx$spec_file))
  expect_identical(m$spec_digest_s3, .rm_digest(plan$spec))
  expect_identical(m$spec_digest, .rm_digest(fx$results$spec))
  expect_identical(anyDuplicated(names(m$packages_s3)), 0L)
  expect_identical(
    m$packages_s3[["swereg"]],
    as.character(utils::packageVersion("swereg"))
  )
  expect_true("qs2" %in% names(m$packages_s3))
  expect_identical(m$packages_skeleton, .rm_packages_s1)
  # A plan whose s1 froze no skeleton summary has none to name.
  m <- .rm_export(.xp_plan("new"))$manifest
  expect_true("packages_skeleton" %in% names(m))
  expect_null(m$packages_skeleton)
})

test_that("a skeleton summary of a later build does not reach the manifest", {
  .rm_skip()
  fx <- .rm_fixture()
  plan <- .rm_load(fx)
  # The same plan object that ran s1, s2 and s3, with a rebuilt study.
  plan$registrystudy$summary$packages <- list(list(
    batches = 1L,
    packages = list(framework = c(mht = "2.0"))
  ))
  expect_identical(.rm_export(plan)$manifest$packages_skeleton, .rm_packages_s1)
})

test_that("each field from before is the one the plan gives", {
  .rm_skip()
  fx <- .rm_fixture()
  x <- fx$results
  plan <- fx$plan
  old <- list(
    estimates = plan$get_estimates(),
    curves = plan$get_curves(),
    subgroups = plan$get_subgroups(),
    baselines = plan$get_baselines(),
    attrition = plan$get_attrition(),
    adherence = plan$get_adherence(),
    horizons = plan$get_horizon_windows(),
    spec_version = "v001",
    swereg_version = as.character(utils::packageVersion("swereg")),
    s1_run_id = plan$s1_run_id,
    s2_run_id = sort(unique(plan$ett$s2_run_id)),
    matching = plan$get_matching(),
    spec = plan$spec,
    protocol_table = plan$get_protocol_table()
  )
  expect_gt(nrow(old$estimates), 0L)
  # The curves also hold the status of the rule.
  x$curves <- x$curves[, -"horizon_status"]
  expect_equal(x[names(old)], old)
})

test_that("the manifest keeps each spec digest apart after a reload and an edit", {
  .rm_skip()
  fx <- .rm_fixture()
  plan <- .rm_load(fx)
  md5_s3 <- .rm_md5(fx$spec_file)
  digest_s3 <- .rm_digest(plan$spec)

  # A new label and a structural change in the file. The reload applies the
  # label and skips the change of the follow-up.
  before <- readBin(fx$spec_file, "raw", n = file.size(fx$spec_file))
  withr::defer(writeBin(before, fx$spec_file))
  new <- yaml::read_yaml(fx$spec_file)
  new$study$title <- "A new title"
  new$exclusion_criteria[[1L]]$name <- "Another name"
  yaml::write_yaml(
    new,
    fx$spec_file,
    handlers = list(logical = yaml::verbatim_logical)
  )
  expect_warning(
    suppressMessages(plan$reload_spec()),
    "structural changes that were NOT applied"
  )
  expect_identical(plan$spec$study$title, "A new title")
  digest_reloaded <- .rm_digest(plan$spec)
  # An edit of a label in the loaded spec, as study 002 does.
  plan$spec$enrollments[[1L]]$name <- "An edited label"

  m <- .rm_export(plan)$manifest
  expect_identical(
    m$source_md5,
    c("specs/spec_v001.yaml" = .rm_md5(fx$spec_file))
  )
  expect_identical(m$spec_md5_s3, md5_s3)
  expect_identical(m$spec_digest_s3, digest_s3)
  expect_identical(m$spec_digest, .rm_digest(plan$spec))
  # Four sources, four values.
  expect_identical(
    anyDuplicated(c(
      unname(m$source_md5),
      m$spec_md5_s3,
      m$spec_digest_s3,
      m$spec_digest,
      digest_reloaded
    )),
    0L
  )
})

test_that("the manifest adds each file that the baseline refresh reads", {
  .rm_skip()
  fx <- .rm_fixture()
  plan <- .rm_load(fx)
  raw <- plan$ett$file_raw[1L]
  # A stored result without `adherence` is refreshed. Its record of the raw
  # file is dropped here, so only the refresh can supply it.
  for (eid in names(plan$results_enrollment)) {
    r <- plan$results_enrollment[[eid]]
    r$adherence <- NULL
    r$data_files <- r$data_files[!r$data_files$file %in% plan$ett$file_raw, ]
    r$packages_s3 <- c(anothertestpackage = "1.2.3")
    plan$results_enrollment[[eid]] <- r
  }
  m <- .rm_export(plan, output_dir = fx$dirs$tteplan)$manifest
  expect_true(raw %in% m$data_files$file)
  expect_identical(m$data_files, fx$results$manifest$data_files)
  # The stamps of the earlier result stay beside those of the refresh.
  expect_identical(m$packages_s3[["anothertestpackage"]], "1.2.3")
})

test_that("a file that changed between s3 and the refresh stops the export", {
  .rm_skip()
  fx <- .rm_fixture()
  plan <- .rm_load(fx)
  raw <- plan$ett$file_raw[1L]
  for (eid in names(plan$results_enrollment)) {
    r <- plan$results_enrollment[[eid]]
    r$adherence <- NULL
    hit <- r$data_files$file == raw
    r$data_files$mtime[hit] <- r$data_files$mtime[hit] - 60
    plan$results_enrollment[[eid]] <- r
  }
  dir <- withr::local_tempdir()
  expect_error(
    suppressMessages(suppressWarnings(plan$export_tables(
      path = file.path(dir, "tables.xlsx"),
      output_dir = fx$dirs$tteplan
    ))),
    paste0("two different states .*", raw, ".*Run \\$s3_analyze\\(\\) again")
  )
  expect_false(file.exists(file.path(dir, "results.qs2")))
  expect_false(file.exists(file.path(dir, "tables.xlsx")))
})

test_that("s3 stops before it drops a result when the spec file is not there", {
  .rm_skip()
  fx <- .rm_fixture()
  plan <- .rm_load(fx)
  plan$spec_version <- "v099"
  n <- length(plan$results_ett)
  testthat::local_mocked_bindings(
    .batch_run = function(...) stop("__RM_DISPATCHED__"),
    .package = "swereg"
  )
  expect_error(
    suppressMessages(plan$s3_analyze(n_workers = 1L)),
    "spec file of the plan is not there: .*spec_v099.yaml"
  )
  expect_length(plan$results_ett, n)
})


# ---- hand-built plans --------------------------------------------------------

test_that("a plan built in code names its spec object as the source", {
  plan <- .xp_plan("new")
  x <- .rm_export(plan)
  expect_identical(
    x$manifest$source_md5,
    c("spec (in memory)" = .rm_digest(plan$spec))
  )
  expect_identical(x$manifest$spec_digest, .rm_digest(x$spec))
  # The digest does not depend on a save and a load.
  expect_identical(.rm_digest(x$spec), .rm_digest(plan$spec))
})

test_that("arms has one row per arm of each enrollment, with one reference", {
  x <- .rm_export(.xp_plan("new"))
  expect_identical(
    as.data.frame(x$arms),
    data.frame(
      enrollment_id = c("01", "01", "02", "02"),
      arm = factor(
        c("comparator", "intervention", "comparator", "intervention"),
        levels = c("comparator", "intervention")
      ),
      arm_name = c("Untreated", "Treated", "Untreated", "Treated"),
      reference = c(TRUE, FALSE, TRUE, FALSE)
    )
  )
  # A spec that names no arms gives no name.
  plan <- .xp_plan("new")
  plan$spec$enrollments[[2L]]$treatment$arms <- NULL
  expect_identical(
    swereg:::.plan_results_arms(plan, c("01", "02"))$arm_name,
    c("Untreated", "Treated", NA, NA)
  )
})

test_that("an export of a plan without one of the stamps stops", {
  dir <- withr::local_tempdir()
  for (slot in c("results_enrollment", "results_ett")) {
    for (k in c("spec_md5_s3", "spec_digest_s3", "data_files", "packages_s3")) {
      plan <- .xp_plan("new")
      # `[[` on a TTEPlan gives an enrollment spec, so the slot is read with
      # `get()`.
      results <- get(slot, envir = plan)
      id <- names(results)[2L]
      results[[id]][[k]] <- NULL
      assign(slot, results, envir = plan)
      expect_error(
        plan$export_tables(path = file.path(dir, "tables.xlsx")),
        paste0("came from: ", id, "\\. Run \\$s3_analyze\\(\\) again"),
        info = paste(slot, k)
      )
    }
  }
  expect_identical(list.files(dir), character(0))
})

test_that("two states of one file in two results stop the export", {
  dir <- withr::local_tempdir()
  for (k in c("size", "mtime")) {
    plan <- .xp_plan("new")
    rec <- data.frame(file = "shared.qs2", size = 10, mtime = 100)
    plan$results_ett$ETT00001$data_files <- rec
    plan$results_ett$ETT00002$data_files <- rec
    # The same state twice is one row.
    m <- .rm_export(plan)$manifest
    expect_identical(sum(m$data_files$file == "shared.qs2"), 1L)
    rec[[k]] <- rec[[k]] + 1
    plan$results_ett$ETT00002$data_files <- rec
    expect_error(
      plan$export_tables(path = file.path(dir, "tables.xlsx")),
      "two different states .*shared.qs2",
      info = k
    )
  }
  expect_identical(list.files(dir), character(0))
})

test_that("the manifest keeps both versions of a package that s3 loaded in two", {
  plan <- .xp_plan("new")
  plan$results_ett$ETT00001$packages_s3 <- c(qs2 = "4.5", swereg = "27.3.48")
  plan$results_ett$ETT00002$packages_s3 <- c(qs2 = "4.4")
  plan$results_ett$ETT00003$spec_md5_s3 <- strrep("a", 32L)
  m <- .rm_export(plan)$manifest
  expect_identical(
    m$packages_s3,
    c(qs2 = "4.4", qs2 = "4.5", swereg = "27.3.48")
  )
  # A scoped s3 can leave results of two specs in one plan.
  expect_setequal(m$spec_md5_s3, c(.rm_digest(plan$spec), strrep("a", 32L)))
})

test_that("a results object that fails the check of writeit writes no workbook", {
  plan <- .xp_plan("new")
  plan$spec$study$reader <- function(x) x
  plan <- tte_stamp_provenance(plan)
  dir <- withr::local_tempdir()
  expect_error(
    suppressMessages(suppressWarnings(
      plan$export_tables(path = file.path(dir, "tables.xlsx"))
    )),
    "allowed_objects"
  )
  expect_false(file.exists(file.path(dir, "tables.xlsx")))
  expect_false(file.exists(file.path(dir, "results.qs2")))
})

test_that("the source name is relative to the parent of the spec folder", {
  home <- withr::local_tempdir()
  other <- withr::local_tempdir()
  specs <- file.path(home, "specs")
  results <- file.path(home, "results")
  dir.create(specs)
  dir.create(results)
  file.create(file.path(specs, "spec_v002.yaml"))
  plan <- .xp_plan("new")
  plan$spec_version <- "v002"
  plan$dir_spec_cp <- swereg::CandidatePath$new(specs, "dir_spec")
  # The results directory has no part in the name.
  expect_null(plan$dir_results_cp)
  source_name <- function() names(swereg:::.plan_spec_source(plan))
  expect_identical(source_name(), "specs/spec_v002.yaml")
  for (d in c(results, other)) {
    plan$dir_results_cp <- swereg::CandidatePath$new(d, "dir_results")
    expect_identical(source_name(), "specs/spec_v002.yaml")
  }
})


# ---- the packages of the skeletons -------------------------------------------

# Give the meta of one batch the package entries `packages`.
.rm_set_packages <- function(study, batch, packages) {
  path <- study$skeleton_meta_path(batch)
  m <- qs2_read(path)
  m$packages <- packages
  qs2_write_atomic(m, path)
  return(invisible(NULL))
}

.rm_study <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  study <- RegistryStudy$new(
    data_rawbatch_dir = dir,
    group_names = "grp1",
    batch_size = 3L
  )
  study$set_ids(1:9)
  study$save_rawbatch("grp1", data.table::data.table(lopnr = 1:9))
  study$register_framework(function(batch_data, config) {
    return(data.table::data.table(
      id = batch_data[["grp1"]]$lopnr,
      isoyear = 2020L,
      isoyearweek = "2020-01",
      is_isoyear = FALSE
    ))
  })
  invisible(utils::capture.output(suppressMessages(
    study$process_skeletons(batches = 1:3, n_workers = 1L)
  )))
  return(study)
}

.rm_summarise <- function(study) {
  invisible(utils::capture.output(
    study$.__enclos_env__$private$.compute_summary()
  ))
  return(study$summary)
}

test_that("the skeleton summary holds the package entries of each batch", {
  study <- .rm_study()
  real <- study$load_skeleton_meta(1L)$packages
  expect_named(real, "framework")
  expect_identical(
    study$summary$packages,
    list(list(batches = 1:3, packages = real))
  )

  # Batch 2 was built with another version, and batch 1 is not there.
  other <- list(framework = c(mht = "1.0"), step = c(mht = "1.1"))
  .rm_set_packages(study, 2L, other)
  file.remove(study$skeleton_meta_path(1L))
  expect_identical(
    .rm_summarise(study)$packages,
    list(
      list(batches = 2L, packages = other),
      list(batches = 3L, packages = real)
    )
  )
  # A meta from before swereg 27.3.47 has no entries.
  .rm_set_packages(study, 3L, NULL)
  expect_identical(
    .rm_summarise(study)$packages[[2L]],
    list(batches = 3L, packages = list())
  )
})

test_that("a skeleton that is replaced after s1 does not change the manifest", {
  study <- .rm_study()
  at_s1 <- list(framework = c(mht = "1.0"))
  for (b in 1:3) {
    .rm_set_packages(study, b, at_s1)
  }
  .rm_summarise(study)
  plan <- .xp_plan("new")
  plan$registrystudy <- study
  # The statement that s1 runs before it reads a skeleton.
  plan$skeleton_summary <- swereg:::.tte_freeze_skeleton_summary(plan)

  for (b in 1:3) {
    .rm_set_packages(study, b, list(framework = c(mht = "2.0")))
  }
  live <- .rm_summarise(study)$packages
  expect_identical(live[[1L]]$packages$framework, c(mht = "2.0"))

  expect_identical(
    .rm_export(plan)$manifest$packages_skeleton,
    list(list(batches = 1:3, packages = at_s1))
  )
})
