# =============================================================================
# `$export_tables()` sources every stored result through the accessors, and the
# workbook and the figures do not move
# =============================================================================
#
# Every consumer in the export path now reads one of the six accessors in place
# of a result slot: `$get_estimates()`, `$get_curves()`, `$get_baselines()`,
# `$get_attrition()`, `$get_matching()` or `$get_subgroups()`. The test pins the
# OUTPUT of that path against a stored snapshot.
#
# Four properties are pinned:
#
#   1. every sheet's cell content, compared per sheet;
#   2. every generated image, on inventory, pixel dimensions and the data its
#      renderer received;
#   3. no consumer reads `results_ett`, `results_enrollment` or
#      `enrollment_counts` outside the accessor module;
#   4. the participant flow reads the same rows through the accessors that it
#      read from the stored tables.
#
# THE TEST PINS THE DATA GOING INTO EACH FIGURE, NEVER THE PIXELS. A pixel
# check reports the rasteriser, not the result. See the comment on
# `test_that("images match on inventory, dimensions and renderer input")`.
#
# TWO FIXTURES, because one hides half the export path. `legacy` is a
# pre-risk-difference result with no stored curve.
# `new` is a current one. Three live projects still hold legacy results.
#
# FOUR PROJECT SHAPES, because `protocol_ett_id` changes which trial the
# Specification sheet documents. The `subgroups:` block supplies subgroup names. The four shapes mirror the four projects
# that call `$export_tables()`.
#
# The snapshot is `fixtures/export_tables_snapshot.qs2`, and
# `.xp_regenerate_snapshot()` rewrites it. See `helper-export_parity.R`.

skip_if_not_installed("openxlsx")
skip_if_not_installed("ggplot2")
skip_if_not_installed("patchwork")
skip_if_not_installed("data.table")
skip_if_not_installed("qs2")
skip_if_not_installed("withr")
# The CONSORT sidecars need the optional diagram stack. Without it the export
# writes no CONSORT image and the inventory check would fail for a reason that
# has nothing to do with the accessors.
skip_if_not_installed("DiagrammeR")
skip_if_not_installed("DiagrammeRsvg")
skip_if_not_installed("rsvg")

# One export per case, run once and read by the tests below. Eight exports take
# about 95 seconds.
.xp_expected <- qs2::qs_read(.xp_snapshot_path())
.xp_root <- withr::local_tempdir(.local_envir = teardown_env())
.xp_actual <- .xp_capture_all(.xp_root)


test_that("sheet cell content is unchanged", {
  expect_identical(names(.xp_actual), names(.xp_expected$cases))
  for (case in names(.xp_expected$cases)) {
    want <- .xp_expected$cases[[case]]
    got <- .xp_actual[[case]]
    expect_identical(got$sheet_names, .wb_sheets, info = case)
    .wb_expect_feasibility(got$feasibility, want$sheets)
    .wb_expect_estimates(got$path, got$estimates)
    target <- "Target trial protocol"
    expect_identical(want$sheets[[target]]$C1[8L], "Follow-up period")
    expect_identical(want$sheets[[target]]$C3[3L], "Target trial emulation")
    emulation <- iri_landmark(want$sheets[[target]]$C3, 8L)
    emulation <- iri_protocol_terms(emulation, 10, iri_unknown)
    want$sheets[[target]]$C3 <- iri_protocol(emulation)
    .wb_expect_migration(got$sheets, want$sheets)
    now <- .wb_body(got$sheets$Subgroups, 3L)
    if ("Effect modification" %in% want$sheet_names) {
      # The snapshot levels held retired rate ratios. This fixture stores
      # no subgroup RD records. Every specified variable keeps its whole comparison.
      old <- .wb_body(want$sheets[["Effect modification"]], 3L)
      expect_identical(nrow(got$subgroups), 0L)
      whole <- old[old[, "Level"] == "all", 1:4]
      expect_identical(unname(now[, 1:4]), unname(whole))
      expect_identical(now[, "Scope"], rep("Whole comparison", nrow(whole)))
      expect_identical(nrow(now), 4L)
      for (est in c("PP", "ITT")) {
        tests <- paste(
          est,
          c(
            "RR",
            "RR 95% CI",
            "joint RD statistic",
            "joint RD df",
            "joint RD p",
            "RD difference per 10,000",
            "RD difference 95% CI",
            "ratio of RRs",
            "ratio of RRs 95% CI"
          )
        )
        expect_true(all(is.na(now[, tests])))
        expect_true(all(
          now[, paste(est, "joint RD status")] ==
            "Subgroup estimates not computed"
        ))
      }
      if (startsWith(case, "new/")) {
        expect_identical(
          now[, "PP RD per 10,000"],
          c("-100", "-100", "-100", "40")
        )
        expect_identical(
          now[, "ITT RD per 10,000"],
          c("-60", "-60", "-60", NA_character_)
        )
      } else {
        expect_true(all(is.na(now[, c(
          "PP RD per 10,000",
          "ITT RD per 10,000"
        )])))
      }
    } else {
      expect_match(now[1, 1], "No subgroup analyses")
    }
  }
})


test_that("images match on inventory, dimensions and renderer input", {
  # NOTHING HERE COMPARES PIXELS, and that is deliberate.
  #
  # `ggplot2::ggsave()` picks its rasteriser by probing for `ragg`. `ragg` is in
  # neither Imports nor Suggests, so `R CMD check` hides it and the same figure
  # rasterises through cairo there and through ragg in an ordinary session. A
  # byte digest reports that as a difference. It is not one: 3.62% of pixels
  # move, every glyph doubles, and the numbers are identical.
  #
  # The test pins what the figure IS MADE OF instead. `renderer` holds the data
  # frame each renderer received, and that is the check worth keeping.
  for (case in names(.xp_expected$cases)) {
    want <- .xp_expected$cases[[case]]
    got <- .xp_actual[[case]]

    expect_identical(
      got$image_names,
      want$image_names,
      info = paste0(case, ": image inventory")
    )

    for (img in want$image_names) {
      # DIMENSIONS for every image, whatever its format. A PNG carries its
      # pixel size in the IHDR chunk. A PDF carries its page size in points,
      # inside a compressed object stream that `.xp_pdf_dim()` inflates.
      #
      # This is a WEAK check and it is kept because it costs nothing. The
      # `IHDR` was byte-identical under both rasterisers and both font sets
      # measured, so a dimension is portable where a digest is not.
      expect_identical(
        got$images[[img]]$dim,
        want$images[[img]]$dim,
        info = paste0(case, ": image '", img, "' dimensions")
      )
      # A stored dimension of `NA` would make the line above pass on nothing,
      # so every recorded dimension MUST be a real number.
      expect_false(
        anyNA(want$images[[img]]$dim),
        info = paste0(case, ": image '", img, "' has no recorded dimensions")
      )
      # A file of zero bytes would satisfy the inventory and the dimensions,
      # so every image MUST carry bytes.
      #
      # This reads `got`, the LIVE capture, and it MUST keep reading `got`.
      # The snapshot stores no `size`, because a PDF byte count moves between
      # two runs of one tree. `.xp_strip_image_size()` carries the numbers.
      expect_gt(got$images[[img]]$size, 0)
    }

    # The DATA each renderer received. This is the figure's content, before a
    # rasteriser turns it into pixels, so it holds on every machine.
    for (renderer in c("forest", "love", "consort")) {
      expect_equal(
        got$renderer[[renderer]],
        want$renderer[[renderer]],
        info = paste0(case, ": renderer input '", renderer, "'")
      )
    }
  }
})


# Every function outside the accessor module that MAY still name one of the
# three stored result lists, and why. A function absent from this list MUST NOT
# name any of them: the accessors are the one route from a plan to its results.
#
# `.plan_export_tables()` appears here as a cache inspector, and for that
# reason only. It calls `.baseline_panel_is_stale()` over `results_enrollment`
# to decide whether to refresh, and it reads `results_enrollment` again to
# choose the Table 1 enrollment by the largest `n_baseline`. Every NUMBER it
# reports comes from an accessor.
#
# `$export_tables()` and `$results_summary()` are one-call delegates, so this
# list names the plain functions that hold their bodies.
.XP_SLOT_ALLOWLIST <- c(
  # The accessor module itself.
  ".acc_attrition" = "accessor module",
  ".acc_baselines" = "accessor module",
  ".acc_curves" = "accessor module",
  ".acc_estimate_rows" = "accessor module",
  ".acc_estimates" = "accessor module",
  ".acc_matching" = "accessor module",
  ".acc_ett_labels" = "accessor module",
  ".acc_subgroups" = "accessor module",
  ".acc_subgroup_decisions" = "accessor module",
  ".acc_subgroup_windows" = "accessor module",
  ".acc_subgroup_level_windows" = "accessor module",
  ".acc_horizon_windows" = "accessor module",
  ".acc_horizon_records" = "accessor module",
  ".tteplan_fill_summary" = "accessor module",
  ".acc_adherence" = "accessor module",
  ".acc_coverage" = "accessor module",
  # Producers and the persistence layer. These WRITE the lists.
  "TTEPlan$public_methods$s1_generate_enrollments_and_ipw" = "producer",
  # s2 rewrites every analysis file, so it drops the stored results.
  "TTEPlan$public_methods$s2_generate_analysis_files_and_ipcw_pp" = "producer",
  "TTEPlan$public_methods$s3_analyze" = "producer",
  ".s3_clear_scope" = "producer",
  # It clears the lists of a copy, for the rehearsal of the documents in s0.
  ".doc_stand_in" = "producer",
  ".s3_run_enrollment_loop" = "producer",
  ".s3_run_ett_loop" = "producer",
  ".s3_store_ett_result" = "producer",
  # s3's parent merge: it applies the horizon decisions to the list s3 just
  # stored, and names the withheld estimands on stdout.
  ".s3_apply_horizon_rule" = "producer",
  # The same steps of s3 for the design clone_censor_weight.
  ".s3_run_ccw_loop" = "producer",
  ".s3_apply_ccw_rule" = "producer",
  ".s3_drop_ccw_part_years" = "producer",
  ".acc_ccw_estimate_rows" = "accessor module",
  ".acc_ccw_persons" = "accessor module",
  ".acc_ccw_leaving" = "accessor module",
  # It hands the stored lists on to the sequential checks, and reads no number.
  ".tte_sequential_part" = "plan view",
  ".tte_assert_ccw_rule_current" = "cache inspector",
  ".doc_ccw_periods" = "accessor module",
  ".doc_ccw_records" = "accessor module",
  ".s3_horizon_report" = "producer",
  "TTEPlan$public_methods$recompute_baselines" = "producer",
  ".restore_enrollment_counts" = "persistence loader",
  "tteplan_load" = "persistence loader",
  # Readers of the KEYS. They answer "did this stage run", not "what does it
  # report", and no accessor answers that.
  ".plan_analysed_ett_ids" = "key reader",
  ".plan_analysed_enrollment_ids" = "key reader",
  ".plan_counted_enrollment_ids" = "key reader",
  # A DIAGNOSTIC. `$results_summary()` reports which slots are absent and which
  # were skipped, with the reason. A tool that reports ABSENCE cannot read
  # through an interface that hides absence: the accessors report a missing
  # slot and a skipped slot the same way, and expose no skip envelope. It
  # reports on the CACHE and never on a number.
  ".plan_results_summary" = "diagnostic",
  # A reporter ON THE CACHE. `.plan_export_tables()` calls
  # `.baseline_panel_is_stale()` over `results_enrollment` to decide whether to
  # refresh, and it tests both lists for emptiness. Every NUMBER it reports
  # comes from an accessor, and `.XP_SLOT_LINES` pins that.
  ".plan_export_tables" = "cache inspector",
  # A reporter ON THE CACHE. It reads the swereg versions that s3 stamped
  # beside each result, for the Overview sheet and the export warning. The
  # stamps are provenance, and no accessor returns them.
  ".plan_computing_versions" = "cache inspector",
  # A reporter and a GUARD ON THE CACHE. It reads the spec, file and package
  # stamps that s3 set beside each result, for the manifest of `results.qs2`,
  # and stops when one is absent. No accessor returns them.
  ".plan_s3_stamps" = "cache inspector",
  # A reporter ON THE CACHE. It reads the two s2 censoring-model settings that
  # s3 stored beside each result, for item 6h of the TARGET checklist. They
  # describe how a result was computed, and no accessor returns them.
  ".plan_ipcw_pp_options" = "cache inspector",
  # A filename literal, not a read.
  ".enrollment_counts_path" = "filename literal",
  # A GUARD ON THE CACHE. The writers call it to check that each stored result
  # carries the s1 run id of the plan (#52). The id is provenance, and no
  # accessor returns it.
  ".tte_assert_one_s1_run" = "cache inspector",
  # A GUARD ON THE CACHE. The writers call it to check that each stored result
  # carries the current s2 run id of its ETT. The id is provenance, and no
  # accessor returns it.
  ".tte_assert_one_s2_run" = "cache inspector",
  # A GUARD ON THE CACHE. The writers call it to check that each stored horizon
  # decision was made with the rule the spec holds now.
  ".tte_assert_horizon_rule_current" = "cache inspector",
  # A GUARD ON THE CACHE. The writers and `$get_subgroups()` call it to check
  # that each stored result of an ETT with subgroup variables holds the
  # per-level decisions of the rule.
  ".tte_assert_subgroup_records_present" = "cache inspector",
  # A reporter ON THE CACHE. `.plan_export_tables()` calls it to find the
  # stored results without the name `adherence`, for its lazy refresh. It
  # reports no number.
  ".tte_adherence_refresh_wanted" = "cache inspector"
)

# The participant-flow renderers used to sit on this list. They read
# `plan$enrollment_counts` because `.build_cohort_flow()` needs the matching
# block and the per-trial attrition rows, and `$get_attrition()` returned the
# global rows only. `$get_attrition()` now returns every stored row and
# `$get_matching()` returns the matching block, so `.write_attrition_sheet()`,
# `.format_enrollment_summary()`, `.plan_print_target_checklist()` and
# `.plan_export_figure()` all read an accessor. The class is empty, and the
# second assertion below fails if any of them returns to it.

# The EXACT lines of each allowlisted function that name one of the three
# stored lists. A name-level allowlist exempts a whole function, so a NEW read
# added inside an exempted function is invisible to it. This pins the lines
# themselves, so a `$results_enrollment$n_baseline` read is caught as loudly as
# a `results_enrollment[[eid]]` one.
#
# `deparse(removeSource(f))` is normalised, so `air format` does not move these
# lines. The accessor module is not pinned here: it is the permitted route, and
# its internals MAY grow.
.XP_SLOT_LINES <- list(
  `.enrollment_counts_path` = c(
    "return(file.path(output_dir, paste0(prefix, \"_enrollment_counts_\","
  ),
  `.plan_analysed_enrollment_ids` = c(
    "ids <- names(plan$results_enrollment)"
  ),
  `.plan_analysed_ett_ids` = c(
    "ids <- names(plan$results_ett)"
  ),
  `.plan_counted_enrollment_ids` = c(
    "ids <- names(plan$enrollment_counts)"
  ),
  `.restore_enrollment_counts` = c(
    "if (!is.null(plan$enrollment_counts[[eid]])) {",
    "counts_path <- .enrollment_counts_path(output_dir, plan$project_prefix,",
    "plan$enrollment_counts[[eid]] <- qs2_read(counts_path)"
  ),
  `tteplan_load` = c(
    "fields <- c(\"spec\", \"enrollment_counts\", \"period_width\",",
    "\"output_dir\", \"results_enrollment\", \"results_ett\", \"spec_reloaded_at\",",
    "if (is.null(plan$enrollment_counts)) {",
    "plan$enrollment_counts <- list()",
    ".restore_enrollment_counts(plan, plan$output_dir, unique(plan$ett$enrollment_id))"
  ),
  `TTEPlan$public_methods$s1_generate_enrollments_and_ipw` = c(
    "self$results_enrollment <- NULL",
    "self$results_ett <- NULL",
    "if (is.null(self$enrollment_counts)) {",
    "self$enrollment_counts <- list()",
    ".restore_enrollment_counts(self, output_dir, enrollment_ids)",
    "counts_path <- .enrollment_counts_path(output_dir, self$project_prefix,",
    "eid), counts = .enrollment_counts_path(out_abs, self$project_prefix,",
    "self$enrollment_counts[[eid]] <- qs2_read(counts_path)"
  ),
  `TTEPlan$public_methods$s3_analyze` = c(
    ".s3_horizon_report(self$results_ett, ett_todo$ett_id)"
  ),
  `.s3_clear_scope` = c(
    "if (is.null(self$results_enrollment)) {",
    "self$results_enrollment <- list()",
    "if (is.null(self$results_ett)) {",
    "self$results_ett <- list()",
    "self$results_enrollment <- list()",
    "self$results_ett <- list()",
    "self$results_enrollment[[eid]] <- NULL",
    "self$results_ett[[eid]] <- NULL"
  ),
  `.s3_run_enrollment_loop` = c(
    "self$results_enrollment[[enr_todo[i]]] <- enr_results[[i]]",
    "self$results_enrollment[[enr_todo[i]]][[\"swereg_version_s3\"]] <- s3_version",
    "self$results_enrollment[[enr_todo[i]]][[\"s1_run_id\"]] <- self$s1_run_id",
    "self$results_enrollment[[enr_todo[i]]][[\"s2_run_id\"]] <- enr_s2_run[[enr_todo[i]]]",
    "self$results_enrollment[[enr_todo[i]]][[k]] <- spec_stamps[[k]]"
  ),
  `.s3_store_ett_result` = c(
    "if (is.null(self$results_ett[[eid]])) {",
    "self$results_ett[[eid]] <- list(enrollment_id = ett_todo$enrollment_id[m$ett_i],",
    "s2_prev <- if (\"swereg_version_s2\" %in% names(self$results_ett[[eid]])) {",
    "list(self$results_ett[[eid]][[\"swereg_version_s2\"]])",
    "res <- .s3_merge_stamps(all_results[[j]], self$results_ett[[eid]])",
    "self$results_ett[[eid]][[k]] <- res[[k]]",
    "self$results_ett[[eid]]$swereg_version_s2 <- do.call(.s2_version_union,",
    "self$results_ett[[eid]][[\"swereg_version_s3\"]] <- s3_version",
    "self$results_ett[[eid]][[k]] <- spec_stamps[[k]]",
    "self$results_ett[[eid]][[\"s1_run_id\"]] <- self$s1_run_id",
    "self$results_ett[[eid]][[\"s2_run_id\"]] <- .tte_s2_run_of(ett_todo)[m$ett_i]"
  ),
  `.s3_run_ett_loop` = c(
    "self$results_ett <- .s3_apply_horizon_rule(self$results_ett,"
  ),
  `.s3_apply_horizon_rule` = c(
    "function (results_ett, ett_ids, ett = NULL)",
    "res <- results_ett[[eid]]",
    "else results_ett[[src$ett_id]]",
    "results_ett[[src$ett_id]]$horizon_pp, eid, src,",
    "results_ett[[eid]] <- res",
    "return(results_ett)"
  ),
  `.s3_run_ccw_loop` = c(
    "judged <- self$results_ett"
  ),
  `.s3_apply_ccw_rule` = c(
    "function (results_ett, ett_ids, ett)",
    "res <- results_ett[[eid]]",
    "from <- results_ett[[source$ett_id]]$horizon_ccw[[analysis]]",
    "results_ett[[eid]] <- res",
    "return(results_ett)"
  ),
  `.s3_drop_ccw_part_years` = c(
    "old <- self$results_ett[[eid]]$horizon_ccw",
    "from <- self$results_ett[[sources[[eid]]$ett_id]]$horizon_ccw",
    "self$results_ett[[eid]] <- NULL"
  ),
  `.acc_ccw_estimate_rows` = c(
    "res <- plan$results_ett[[ett_id]]"
  ),
  `.acc_ccw_persons` = c(
    "return(.tte_ccw_persons_of(plan, plan$results_ett))"
  ),
  `.acc_ccw_leaving` = c(
    "x <- plan$results_ett[[ett$ett_id[i]]]$leaving_ccw"
  ),
  `.tte_sequential_part` = c(
    "part$results_ett <- plan$results_ett[!names(plan$results_ett) %in%"
  ),
  `.doc_ccw_periods` = c(
    "plan$results_ett[[e$ett_id]]$persons_ccw"
  ),
  `.doc_ccw_records` = c(
    "plan$results_ett[[ett_id]]$horizon_ccw"
  ),
  `.tte_assert_ccw_rule_current` = c(
    "ids <- intersect(ids, names(plan$results_ett))",
    "own <- plan$results_ett[[id]]$horizon_ccw",
    "plan$results_ett[[source$ett_id]]$horizon_ccw"
  ),
  `.tte_assert_subgroup_records_present` = c(
    "results <- plan$results_ett"
  ),
  `.s3_horizon_report` = c(
    "function (results_ett, ett_ids)",
    "rec <- results_ett[[eid]][[paste0(\"horizon_\", est)]]"
  ),
  `.tte_assert_horizon_rule_current` = c(
    "for (eid in names(plan$results_ett)) {",
    "itt <- plan$results_ett[[eid]][[\"horizon_itt\"]]",
    "rec <- plan$results_ett[[eid]][[paste0(\"horizon_\",",
    "source_bad <- .tte_horizon_source_problems(plan$results_ett,"
  ),
  `TTEPlan$public_methods$s2_generate_analysis_files_and_ipcw_pp` = c(
    "self$results_enrollment <- NULL",
    "self$results_ett <- NULL"
  ),
  `.tte_assert_one_s1_run` = c(
    "has_results <- length(plan$results_enrollment) > 0L || length(plan$results_ett) >",
    "stale <- c(stale_of(plan$results_enrollment), stale_of(plan$results_ett))"
  ),
  `.tte_assert_one_s2_run` = c(
    "stale <- c(ok_of(plan$results_enrollment, function(k) ett$enrollment_id ==",
    "k), ok_of(plan$results_ett, function(k) ett$ett_id =="
  ),
  `.plan_s3_stamps` = c(
    "results <- c(plan$results_enrollment, plan$results_ett)"
  ),
  `.plan_computing_versions` = c(
    "results <- c(plan$results_enrollment, plan$results_ett)",
    "no_s2 <- vapply(names(plan$results_enrollment), .tte_is_ccw_enrollment,"
  ),
  `.plan_ipcw_pp_options` = c(
    "return(lapply(plan$results_ett, function(r) r[[\"ipcw_pp_options\"]]))"
  ),
  `.plan_results_summary` = c(
    "if (is.null(plan$results_ett) || length(plan$results_ett) ==",
    "rows <- lapply(names(plan$results_ett), function(ett_id) {",
    "r <- plan$results_ett[[ett_id]]",
    "if (!is.null(plan$results_enrollment)) {",
    "length(plan$results_enrollment), length(unique(plan$ett$enrollment_id))))"
  ),
  `TTEPlan$public_methods$recompute_baselines` = c(
    "if (is.null(self$results_enrollment) || length(self$results_enrollment) ==",
    "enrollment_ids <- names(self$results_enrollment)",
    "prev <- self$results_enrollment[[eid]]",
    "self$results_enrollment[[eid]] <- new_result"
  ),
  `.plan_export_tables` = c(
    "if (is.null(plan$results_enrollment) || length(plan$results_enrollment) ==",
    "if (is.null(plan$results_ett) || length(plan$results_ett) ==",
    "stale <- vapply(plan$results_enrollment, .baseline_panel_is_stale,"
  )
)

test_that("no consumer reads a result slot directly", {
  pattern <- "results_ett|results_enrollment|enrollment_counts"
  ns <- asNamespace("swereg")

  named_hits <- function() {
    hits <- character(0)
    for (nm in ls(ns, all.names = TRUE)) {
      obj <- tryCatch(get(nm, envir = ns), error = function(e) NULL)
      if (!is.function(obj)) {
        next
      }
      src <- deparse(utils::removeSource(obj))
      if (any(grepl(pattern, src))) {
        hits <- c(hits, nm)
      }
    }
    generator <- get("TTEPlan", envir = ns)
    for (kind in c("public_methods", "private_methods")) {
      methods <- generator[[kind]]
      for (nm in names(methods)) {
        src <- deparse(utils::removeSource(methods[[nm]]))
        if (any(grepl(pattern, src))) {
          hits <- c(hits, paste0("TTEPlan$", kind, "$", nm))
        }
      }
    }
    sort(hits)
  }

  found <- named_hits()
  unlisted <- setdiff(found, names(.XP_SLOT_ALLOWLIST))
  expect_identical(
    unlisted,
    character(0),
    info = paste0(
      "these read a stored result list and are not on the allowlist: ",
      paste(unlisted, collapse = ", ")
    )
  )

  # The allowlist is a record, so a name that stops reading the lists MUST be
  # taken off it. A stale entry would hide the next one.
  stale <- setdiff(names(.XP_SLOT_ALLOWLIST), found)
  expect_identical(
    stale,
    character(0),
    info = paste0(
      "these are on the allowlist and no longer read a stored result list: ",
      paste(stale, collapse = ", ")
    )
  )

  # Every line of an exempted function that names one of the three lists. A
  # new read inside an exempted function fails here, whatever its syntax.
  for (nm in names(.XP_SLOT_LINES)) {
    obj <- if (startsWith(nm, "TTEPlan$")) {
      parts <- strsplit(nm, "$", fixed = TRUE)[[1L]]
      get("TTEPlan", envir = ns)[[parts[2L]]][[parts[3L]]]
    } else {
      get(nm, envir = ns)
    }
    got <- trimws(grep(
      pattern,
      deparse(utils::removeSource(obj)),
      value = TRUE
    ))
    expect_identical(got, .XP_SLOT_LINES[[nm]], info = nm)
  }

  # The writers and builders of the export path read an accessor and nothing
  # else. The last three are the participant-flow renderers, which read
  # `plan$enrollment_counts` until `$get_attrition()` returned every stored row
  # and `$get_matching()` was added.
  #
  # The six `.plan_*` entries are the reporting and export bodies. Each one
  # was a TTEPlan method, and the scan reached it through the generator. Each
  # one is a plain function now, so it MUST be named here as well. A new
  # direct read inside one of them is otherwise invisible to this file.
  for (nm in c(
    ".write_enrollment_overview",
    ".write_ett_overview",
    ".workbook_result_sheet",
    ".write_combined_sensitivity",
    ".write_effect_modification",
    ".write_combined_baseline",
    ".build_forest_df",
    # The helper that `.build_forest_df()` calls for each emulated trial.
    ".forest_df_row",
    ".plan_cohort_counts",
    ".plan_workbook",
    ".workbook_flow_rows",
    ".workbook_estimates",
    ".workbook_checks",
    ".workbook_baseline",
    ".workbook_figures",
    ".enrollment_overview",
    ".ett_overview",
    ".format_enrollment_summary",
    # The helpers that `.format_enrollment_summary()` calls for its sentences.
    ".enrollment_summary_fmt",
    ".enrollment_summary_draw_sentence",
    ".enrollment_summary_step_sentences",
    ".plan_print_spec_summary",
    ".plan_print_target_checklist",
    ".plan_excel_spec_summary",
    ".plan_export",
    ".plan_export_figure",
    ".plan_export_table"
  )) {
    src <- deparse(utils::removeSource(get(nm, envir = ns)))
    expect_false(
      any(grepl(pattern, src)),
      info = paste0(nm, " still names a stored result list")
    )
  }
})


test_that("the cohort flow reads through the accessor", {
  # `.build_cohort_flow()` needs the per-trial attrition rows and the matching
  # block. `.plan_cohort_counts()` reads both through the accessors and renames
  # them to the producer's column names. It selects and renames, and it sums
  # nothing.
  plan <- .xp_plan("new")
  counts <- swereg:::.plan_cohort_counts(plan, "01")
  stored <- plan$enrollment_counts[["01"]]

  expect_identical(nrow(counts$attrition), nrow(stored$attrition))
  expect_identical(
    counts$attrition$enrollment_period_id,
    stored$attrition$enrollment_period_id
  )
  expect_identical(
    counts$attrition$criterion,
    as.character(stored$attrition$criterion)
  )
  expect_identical(
    counts$attrition$n_persons,
    as.numeric(stored$attrition$n_persons)
  )
  expect_identical(nrow(counts$matching), nrow(stored$matching))
  expect_identical(
    counts$matching$n_comparator_enrolled,
    as.numeric(stored$matching$n_comparator_enrolled)
  )

  # Enrollment 02 stores NO matching block, and the accessor invents none.
  counts02 <- swereg:::.plan_cohort_counts(plan, "02")
  expect_null(counts02$matching)
  expect_false(is.null(counts02$attrition))

  # And the flow the renderer builds from accessor output is the flow it built
  # from the raw stored tables. This is what the Flow sheet and the
  # CONSORT diagram both draw.
  for (eid in c("01", "02")) {
    from_accessor <- swereg:::.build_cohort_flow(
      swereg:::.plan_cohort_counts(plan, eid),
      analysis_n = 1000,
      analysis_n_intervention = 300,
      analysis_n_comparator = 700
    )
    from_stored <- swereg:::.build_cohort_flow(
      plan$enrollment_counts[[eid]],
      analysis_n = 1000,
      analysis_n_intervention = 300,
      analysis_n_comparator = 700
    )
    expect_equal(from_accessor, from_stored, info = eid)
  }

  # The two enrollments differ in SHAPE, so the loop above is not NULL against
  # NULL twice. Enrollment 01 carries a global row for every criterion and
  # builds a flow. Enrollment 02 carries a legacy attrition table, one of whose
  # criteria has no global row, so it builds none.
  expect_false(is.null(swereg:::.build_cohort_flow(
    swereg:::.plan_cohort_counts(plan, "01")
  )))
  expect_null(swereg:::.build_cohort_flow(
    swereg:::.plan_cohort_counts(plan, "02")
  ))
})


test_that("the Overview sheet survives an absent timestamp", {
  # `format(NA, "%Y-%m-%d %H:%M:%S")` reads the format string as the `trim`
  # argument of `format.default()` and stops. A TTEPlan built without a
  # RegistryStudy carries three NULL timestamps, so it could not export at all.
  plan <- .xp_plan("new")
  plan$registry_study_created_at <- NULL
  plan$skeleton_created_at <- NULL
  plan$created_at <- NULL

  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  expect_no_error(suppressMessages(suppressWarnings(
    plan$export_tables(path = path)
  )))
  expect_true(file.exists(path))

  prov <- openxlsx::read.xlsx(
    path,
    sheet = "Overview",
    colNames = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE
  )
  # The three rows are present and their value cells are empty.
  for (item in c(
    "RegistryStudy created",
    "Skeletons created",
    "TTEPlan created"
  )) {
    hit <- which(!is.na(prov[[1L]]) & prov[[1L]] == item)
    expect_length(hit, 1L)
    expect_true(is.na(prov[[2L]][hit]), info = item)
  }
})


test_that("supported states keep their content", {
  # Four stored-result states that the eight snapshot cases do not reach. Each
  # is supported, and each lost a cell when the export path first moved onto
  # the accessors. The cells below are the ones that blanked.
  export <- function(mutate) {
    # A stored result that a test replaces carries the stamp s3 would set.
    plan <- tte_stamp_stages(mutate(.xp_plan("new")))
    dir <- withr::local_tempdir(.local_envir = parent.frame(2))
    path <- file.path(dir, "tables.xlsx")
    suppressMessages(suppressWarnings(
      plan$export_tables(path = path)
    ))
    sheets <- .xp_read_sheets(path)
    sheets$sheets
  }
  cell <- function(sheet, row, col) as.character(sheet[[col]][row])
  strip_panels <- function(plan, eid) {
    for (nm in c(
      "table1_raw",
      "table1_unweighted",
      "table1_ipw",
      "table1_ipw_trunc",
      "table1_ipw_trunc_main"
    )) {
      plan$results_enrollment[[eid]][[nm]] <- NULL
    }
    plan
  }

  # 1. Counts stored, NO baseline panel. `.baseline_panel_is_stale()` calls
  # that result CURRENT, so the enrollment reaches the sheets and its stored
  # size MUST reach them with it.
  s <- export(function(plan) strip_panels(plan, "02"))
  expect_identical(
    cell(s$Specification, match("Enrollments", s$Specification$C1) + 3L, "C7"),
    "640"
  )
  # Enrollment 02 lacks overall attrition counts.
  # Its stored attrition table is the legacy shape: `prior_disease` carries no
  # global row, so `.attrition_overall()` returns NULL.
  steps <- .wb_body(s$Flow, 3L)
  part <- steps[steps[, "enrollment_id"] == "02", , drop = FALSE]
  expect_true("unavailable" %in% part[, "step"])
  analysis <- part[part[, "step"] == "analysis_dataset", ]
  expect_identical(analysis[["n_person_trials"]], "640")
  expect_identical(analysis[["n_intervention"]], "210")
  expect_identical(analysis[["n_comparator"]], "430")
  expect_true(is.na(analysis[["n_persons"]]))

  # The CONSORT analysis step is built from the same stored count, so read it
  # on the enrollment that has complete counts. Enrollment 01 stores
  # 1000. Stripping its panel moves the default `Table 1` enrollment to 02,
  # the one enrollment left with a panel, so the sheet stays.
  s <- export(function(plan) strip_panels(plan, "01"))
  expect_match(cell(s$`Table 1`, 1L, "C1"), "Enrollment 02 (", fixed = TRUE)
  expect_identical(
    cell(s$Specification, match("Enrollments", s$Specification$C1) + 2L, "C7"),
    "1000"
  )
  # Find the row by its step name rather than pinning an index. The index
  # moves whenever the fixture gains a criterion, and the claim here is
  # about the analysis_dataset row, not about where it happens to sit.
  analysis_row <- which(
    s$Flow$C1 == "01" & s$Flow$C2 == "analysis_dataset"
  )
  expect_length(analysis_row, 1L)
  expect_identical(cell(s$Flow, analysis_row, "C5"), "1000")

  # 2. The specification names no arms. The panel headers belong to the numbers
  # the panel holds, so they come from the stored panel and not from the
  # specification as it stands today.
  s <- export(function(plan) {
    for (i in seq_along(plan$spec$enrollments)) {
      plan$spec$enrollments[[i]]$treatment$arms <- NULL
    }
    plan
  })
  expect_identical(cell(s[["Table 1"]], 3L, "C4"), "Untreated")
  expect_identical(cell(s[["Table 1"]], 3L, "C5"), "Treated")

  # 3. A missing risk difference leaves the arm totals intact.
  s <- export(function(plan) {
    plan$results_ett[["ETT00003"]]$rd_pp_trunc <- NULL
    plan
  })
  d <- .wb_body(s$Results)
  x <- d[d[, "ETT"] == "ETT00003" & d[, "Estimand"] == "PP", ]
  expect_identical(x[["Enrollment"]], "Enrollment two")
  expect_identical(x[["Weighted events (int)"]], "10.4")
  expect_identical(x[["Weighted PY (int)"]], "62816")
  expect_true(is.na(x[["RD per 10,000"]]))

  # 4. A stored result holding a summary and no estimate slot. The summary is a
  # stored slot, so the event count still reaches the Specification sheet.
  s <- export(function(plan) {
    plan$results_ett[["ETT00003"]] <- list(
      enrollment_id = "02",
      description = "ETT00003",
      summary = list(n_events = 31L)
    )
    plan
  })
  expect_identical(
    cell(s$Specification, match("ett_id", s$Specification$C1) + 3L, "C1"),
    "ETT00003"
  )
  expect_identical(
    cell(s$Specification, match("ett_id", s$Specification$C1) + 3L, "C7"),
    "31"
  )
})


test_that("a stored all-NA shape keeps its row", {
  # The class this closes: a consumer that decides "the plan stored nothing"
  # from a missing VALUE rather than from the stored SHAPE. Every stored table
  # below is well formed, and every value inside it is `NA`. The row belongs on
  # the sheet, with blank cells where the numbers are missing.
  export <- function(mutate) {
    # A stored result that a test replaces carries the stamp s3 would set.
    plan <- tte_stamp_stages(mutate(.xp_plan("new")))
    dir <- withr::local_tempdir(.local_envir = parent.frame(2))
    path <- file.path(dir, "tables.xlsx")
    suppressMessages(suppressWarnings(
      plan$export_tables(path = path)
    ))
    .xp_read_sheets(path)$sheets
  }
  cell <- function(sheet, row, col) as.character(sheet[[col]][row])

  # 1. A rates table of the right shape whose six numbers are all NA, beside a
  # valid risk difference. The emulated trial keeps both identifiers and the difference.
  s <- export(function(plan) {
    na_rates <- .xp_rates(
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_
    )
    for (nm in c("rates_pp_trunc", "rates_pp", "rates_itt")) {
      plan$results_ett[["ETT00003"]][[nm]] <- na_rates
    }
    plan
  })
  d <- .wb_body(s$Results)
  x <- d[d[, "ETT"] == "ETT00003", ]
  expect_identical(x[, "Enrollment"], rep("Enrollment two", 2L))
  expect_identical(x[, "Estimand"], c("PP", "ITT"))
  expect_identical(x[, "Outcome"], rep("Outcome A", 2L))
  expect_identical(unname(x[1, "RD per 10,000"]), "-20")
  expect_true(all(is.na(x[, "Weighted events (int)"])))

  # 2. One stored subgroup level whose per-protocol estimates are all NA. The
  # level stays, so the intention-to-treat result beside it survives. A real
  # finding MUST NOT disappear because a different estimand failed.
  s <- export(function(plan) {
    x <- qs2::qs_read(test_path("fixtures", "forest-input.qs2"))[[
      1L
    ]]$rdsub_rd_sex_pp
    data.table::set(x, j = "level", value = c("younger", "older"))
    data.table::set(x, j = "rr", value = c(0.7, 0.59))
    plan$results_ett[["ETT00001"]]$rdsub_rd_age_band_itt <- data.table::copy(x)
    for (nm in c("rd", "rd_lo", "rd_hi", "rr", "rr_lo", "rr_hi")) {
      data.table::set(x, i = 2L, j = nm, value = NA_real_)
    }
    plan$results_ett[["ETT00001"]]$rdsub_rd_age_band_pp <- x
    plan
  })
  d <- .wb_body(s$Subgroups, 3L)
  x <- d[d[, "Level"] == "older", ]
  expect_identical(x[["Level"]], "older")
  expect_true(is.na(x[["PP RD per 10,000"]]))
  expect_identical(x[["ITT RR"]], "0.59")

  # 3. A Table 1 panel that carries an SMD column whose every value is NA. The
  # column is part of the stored panel, so the sheet keeps it.
  s <- export(function(plan) {
    blank <- function(t1) {
      if (is.null(t1)) {
        return(NULL)
      }
      out <- data.table::copy(t1)
      data.table::set(out, j = "smd_numeric", value = NA_real_)
      data.table::set(out, j = "SMD", value = "")
      out
    }
    for (eid in c("01", "02")) {
      for (nm in c(
        "table1_raw",
        "table1_unweighted",
        "table1_ipw",
        "table1_ipw_trunc",
        "table1_ipw_trunc_main"
      )) {
        plan$results_enrollment[[eid]][[nm]] <- blank(
          plan$results_enrollment[[eid]][[nm]]
        )
      }
    }
    plan
  })
  expect_identical(cell(s[["Table 1"]], 3L, "C6"), "SMD")
})


test_that("an all-NA risk difference survives to its consumer", {
  # `.build_forest_df()` feeds the risk-difference columns of a `$export()`
  # forest figure. It decides which emulated trials have a stored risk
  # difference, and it MUST decide that from the stored shape.
  plan <- .xp_plan("new")
  rd <- data.table::copy(plan$results_ett[["ETT00001"]]$rd_pp_trunc)
  for (nm in c(
    "rd",
    "rd_lo",
    "rd_hi",
    "nnt",
    "n_persons_with_event_intervention",
    "n_persons_with_event_comparator"
  )) {
    data.table::set(rd, j = nm, value = NA_real_)
  }
  data.table::set(rd, j = "nnt_direction", value = NA_character_)
  # `conf_level` is stored metadata, not an estimate, so it stays.
  plan$results_ett[["ETT00001"]]$rd_pp_trunc <- rd

  lookup <- swereg:::.build_forest_df(plan, keep_ett_ids = "ETT00001")
  expect_false(is.null(lookup))
  expect_identical(nrow(lookup), 1L)
  expect_identical(lookup$ett_id, "ETT00001")
  expect_true(is.na(lookup$rd))
  expect_identical(lookup$conf_level, 0.95)

  # And the same row reaches `$export()`. The row carries `conf_level = 0.95`,
  # and the study now declares 0.90, so `.forest_rd_conf_level()` MUST refuse
  # to head the column with a level the numbers do not have. A consumer that
  # dropped the row would disable that guard in silence.
  # The refused figure draws no PNG, so `$export()` then stops (#35).
  plan$spec$study$implementation$conf_level <- 0.90
  dir <- withr::local_tempdir()
  expect_error(
    expect_warning(
      suppressMessages(plan$export(
        list(list(
          type = "forest",
          label = "forest",
          exposures = list(`Group one` = "ETT00001"),
          estimands = "pp",
          risk_difference = TRUE
        )),
        dir = dir
      )),
      "disagrees with the level the intervals were computed at"
    ),
    "forest figure in exhibit spec 1 wrote no image"
  )
})
