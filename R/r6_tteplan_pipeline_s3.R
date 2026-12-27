# =============================================================================
# The helpers of TTEPlan$s3_analyze()
# =============================================================================
#
# `$s3_analyze()` in r6_tteplan_pipeline.R calls these helpers. They sit in
# their own file because r6_tteplan_pipeline.R would pass 1000 code lines.
# A helper that stores a result takes the plan as `self`, so each line that
# names a result slot reads as it did inside the method.

#' The enrollment ids one s3 call targets
#'
#' @param ett The ETT grid of the plan.
#' @param enrollment_ids,ett_ids The arguments of `$s3_analyze()`.
#' @return Character vector. An `ett_ids` argument narrows the enrollments to
#'   the ones its ETTs need.
#' @noRd
.s3_target_enrollment_ids <- function(ett, enrollment_ids, ett_ids) {
  all_enrollment_ids <- unique(ett$enrollment_id)
  if (!is.null(enrollment_ids)) {
    bad <- setdiff(enrollment_ids, all_enrollment_ids)
    if (length(bad) > 0L) {
      stop(
        "Unknown enrollment_ids: ",
        paste(bad, collapse = ", "),
        call. = FALSE
      )
    }
    all_enrollment_ids <- enrollment_ids
  }
  # When ett_ids is given, auto-narrow enrollments to only those needed
  if (!is.null(ett_ids)) {
    bad_ett <- setdiff(ett_ids, ett$ett_id)
    if (length(bad_ett) > 0L) {
      stop(
        "Unknown ett_ids: ",
        paste(bad_ett, collapse = ", "),
        call. = FALSE
      )
    }
    ett_enrollment_ids <- unique(
      ett$enrollment_id[ett$ett_id %in% ett_ids]
    )
    all_enrollment_ids <- intersect(all_enrollment_ids, ett_enrollment_ids)
  }
  return(all_enrollment_ids)
}

#' Drop the stored s3 results of the scope one s3 call recomputes
#'
#' @param self The `TTEPlan`. The name is `self`, so the slot lines read as
#'   they do in `$s3_analyze()`.
#' @param ett The ETT grid of the plan.
#' @param all_enrollment_ids From `.s3_target_enrollment_ids()`.
#' @param enrollment_ids,ett_ids The arguments of `$s3_analyze()`.
#' @return `NULL`, invisibly. It changes the plan.
#' @noRd
.s3_clear_scope <- function(
  self,
  ett,
  all_enrollment_ids,
  enrollment_ids,
  ett_ids
) {
  if (is.null(self$results_enrollment)) {
    self$results_enrollment <- list()
  }
  if (is.null(self$results_ett)) {
    self$results_ett <- list()
  }

  # Recompute everything in the targeted scope on every call: drop any
  # previously stored results for it, so the stores are pure output
  # containers, never a skip cache (Phase 5': the TTE stages hold no
  # staleness opinion; see PROJECT.md).
  if (is.null(enrollment_ids) && is.null(ett_ids)) {
    self$results_enrollment <- list()
    self$results_ett <- list()
  } else {
    for (eid in all_enrollment_ids) {
      self$results_enrollment[[eid]] <- NULL
    }
    # Drop exactly the ETTs that will be recomputed below (== ett_subset):
    # the ETTs under the targeted enrollments, further narrowed by ett_ids
    # if given. Using the raw `ett_ids` here would clear an ETT whose
    # enrollment is outside `all_enrollment_ids` -- dropped but never
    # recomputed, silently losing that result.
    drop_ett_ids <- ett$ett_id[ett$enrollment_id %in% all_enrollment_ids]
    if (!is.null(ett_ids)) {
      drop_ett_ids <- intersect(drop_ett_ids, ett_ids)
    }
    for (eid in drop_ett_ids) {
      self$results_ett[[eid]] <- NULL
    }
  }
  return(invisible(NULL))
}

#' The enrollment work items of one s3 call
#'
#' @param plan A `TTEPlan`.
#' @param enr_todo Character vector, the enrollment ids.
#' @param output_dir Character(1), from `.tte_s3_output_dir()`.
#' @param n_threads Integer(1), the threads of one worker.
#' @return A list: `items`, named by enrollment id, and `s2_run`, the s2 run
#'   id of the analysis file each item reads.
#' @noRd
.s3_enrollment_items <- function(plan, enr_todo, output_dir, n_threads) {
  enr_items <- list()
  # The s2 run id of the ETT whose analysis file each enrollment item reads.
  enr_s2_run <- character(0)
  if (length(enr_todo) > 0L) {
    enr_items <- lapply(enr_todo, function(eid) {
      r <- .tte_s3_enrollment_item(plan, eid, output_dir, n_threads)
      enr_s2_run[[eid]] <<- r$s2_run
      return(r$item)
    })
    # Name the items by enrollment id so .batch_run uses those as stable ids:
    # a worker failure then reports the actual enrollment, not "item 1".
    names(enr_items) <- enr_todo
  }
  return(list(items = enr_items, s2_run = enr_s2_run))
}

#' One s3 ETT work item
#'
#' It names every formal `.s3_ett_worker()` takes, including the optional
#' ones: an optional argument silently absent is the arm_labels bug's shape,
#' and .batch_run rejects it. The worker matches every argument by name, so
#' the order of the elements carries no meaning.
#'
#' @param path Character(1), the analysis file.
#' @param r The resolution of one ETT from `.tte_s3_resolve_ett()`, which
#'   gives the ETT id, its follow-up and the rule.
#' @param method,weight_col,subgroup_var The analysis call.
#' @param n_threads Integer(1), the threads of one worker.
#' @param conf_level Numeric(1), the confidence level of the study.
#' @return A list, the arguments of `.s3_ett_worker()`.
#' @noRd
.s3_item <- function(
  path,
  r,
  method,
  weight_col,
  subgroup_var = NULL,
  n_threads,
  conf_level
) {
  return(list(
    analysis_path = path,
    ett_id = r$ett_id,
    n_threads = n_threads,
    method = method,
    weight_col = weight_col,
    subgroup_var = subgroup_var,
    conf_level = conf_level,
    horizon_rule = r$rule,
    follow_up = r$follow_up
  ))
}

#' The ETT work items of one s3 call
#'
#' @param ett_todo The ETT rows this call analyses.
#' @param output_dir Character(1), from `.tte_s3_output_dir()`.
#' @param horizon_rule The minimum-events rule of the spec.
#' @param spec The parsed specification.
#' @param n_threads Integer(1), the threads of one worker.
#' @return A list: `items`, the work items, and `map`, the ETT row and the
#'   result slot of each item.
#' @noRd
.s3_ett_items <- function(ett_todo, output_dir, horizon_rule, spec, n_threads) {
  # The study's confidence level, resolved ONCE and carried on every item.
  # It is a study property, not a per-figure one: s3 computes the interval
  # long before any figure exists.
  rd_conf_level <- .s3_conf_level(spec)
  all_items <- list()
  item_map <- list()
  if (nrow(ett_todo) == 0L) {
    return(list(items = all_items, map = item_map))
  }
  for (i in seq_len(nrow(ett_todo))) {
    # The analysis file, weight, follow-up and rule of each estimand.
    # `$s3_feasibility()` resolves them through the same helper.
    r <- .tte_s3_resolve_ett(ett_todo, i, output_dir, horizon_rule, spec)
    one <- .s3_items_of_ett(ett_todo, i, r, n_threads, rd_conf_level)
    all_items <- c(all_items, one$items)
    item_map <- c(item_map, one$map)
  }
  # Stable ids: one per (ETT, analysis call), so a worker failure names
  # the exact analysis ("e01_f32_104w_45__irr__analysis_weight_pp"), not
  # "item 371". Unique by construction: weight_col separates the PP IRRs
  # from each other and from ITT; subgroup_var separates the stratified
  # calls. .batch_run stops on any collision rather than papering over it.
  names(all_items) <- vapply(
    all_items,
    function(it) {
      return(paste(
        c(
          it$ett_id,
          it$method,
          if (nzchar(it$weight_col)) it$weight_col,
          it$subgroup_var
        ),
        collapse = "__"
      ))
    },
    character(1)
  )
  return(list(items = all_items, map = item_map))
}

#' The work items of one ETT
#'
#' @param ett_todo The ETT rows this call analyses.
#' @param i Integer(1), the row of the ETT.
#' @param r The resolution of the ETT from `.tte_s3_resolve_ett()`.
#' @param n_threads Integer(1), the threads of one worker.
#' @param conf_level Numeric(1), the confidence level of the study.
#' @return A list: `items` and `map`, as in `.s3_ett_items()`.
#' @noRd
.s3_items_of_ett <- function(ett_todo, i, r, n_threads, conf_level) {
  sg_vars <- if (
    "subgroup_vars" %in%
      names(ett_todo) &&
      !is.null(ett_todo$subgroup_vars[[i]])
  ) {
    ett_todo$subgroup_vars[[i]]
  } else {
    character(0)
  }
  calls <- if (.tte_ett_horizon_only(ett_todo, i)) {
    .s3_horizon_calls(r$estimands, sg_vars)
  } else {
    .s3_estimate_calls(r$estimands, sg_vars)
  }
  items <- lapply(calls, function(cl) {
    return(.s3_item(
      cl$path,
      r,
      cl$method,
      cl$weight_col,
      cl$subgroup_var,
      n_threads = n_threads,
      conf_level = conf_level
    ))
  })
  map <- lapply(calls, function(cl) {
    return(list(ett_i = i, slot = cl$slot))
  })
  return(list(items = items, map = map))
}

#' One analysis call of an ETT: its file, method, weight, slot and subgroup
#' @noRd
.s3_call <- function(path, method, weight_col, slot, subgroup_var = NULL) {
  return(list(
    path = path,
    method = method,
    weight_col = weight_col,
    slot = slot,
    subgroup_var = subgroup_var
  ))
}

#' The analysis calls of a feasibility-horizon ETT
#'
#' The horizon record of each estimand, and no other call. The call also
#' computes the per-level records of every subgroup variable, because a
#' part-year ETT MAY take its per-level decisions from this ETT.
#'
#' @param est_s3 The estimands of the ETT, from `.tte_s3_resolve_ett()`.
#' @param sg_vars The subgroup variables of the ETT.
#' @return A list of calls, from `.s3_call()`.
#' @noRd
.s3_horizon_calls <- function(est_s3, sg_vars) {
  calls <- list()
  for (est in names(est_s3)) {
    calls[[length(calls) + 1L]] <- .s3_call(
      est_s3[[est]]$path,
      "horizon",
      est_s3[[est]]$weight,
      paste0("horizon_", est),
      if (length(sg_vars) > 0L) as.character(unlist(sg_vars))
    )
  }
  return(calls)
}

#' The analysis calls of a reported ETT
#'
#' @param est_s3 The estimands of the ETT, from `.tte_s3_resolve_ett()`.
#' @param sg_vars The subgroup variables of the ETT.
#' @return A list of calls, from `.s3_call()`.
#' @noRd
.s3_estimate_calls <- function(est_s3, sg_vars) {
  # The summary and the unweighted rates. This call carries no estimand
  # and it reads the analysis file of the first estimand the constant
  # names.
  calls <- list(.s3_call(
    est_s3[[1L]]$path,
    "summary_and_rates",
    "",
    "summary_and_rates"
  ))

  # The ratio and rate calls, one estimand at a time.
  for (est in est_s3) {
    for (cl in est$ratio_calls) {
      calls[[length(calls) + 1L]] <- .s3_call(
        est$path,
        cl$method,
        cl$weight_col,
        cl$slot
      )
    }
  }

  # The absolute scale, for EVERY ETT and with nothing to switch it
  # off. Four calls per ETT, one per `rd_calls` entry: each estimand on
  # its truncated and on its untruncated weight. With the summary and
  # the six ratio and rate calls, an ETT takes 11 items before its
  # subgroup items.
  #
  # It used to be computed in the export path, behind a figure option.
  # A production script that did not set the option drew every figure
  # without it, with no error and no warning. A quantity a figure can
  # switch off is a quantity a script can forget to ask for. So this
  # stage computes it. The export path only formats it.
  for (est in est_s3) {
    for (cl in est$rd_calls) {
      calls[[length(calls) + 1L]] <- .s3_call(
        est$path,
        "risk_difference",
        cl$weight_col,
        cl$slot
      )
    }
  }

  return(c(calls, .s3_subgroup_calls(est_s3, sg_vars)))
}

#' The effect-modification calls of a reported ETT
#'
#' Each subgroup variable takes three calls for every member of
#' `.TTE_ESTIMANDS`: the stratified IRRs (irr_by_subgroup), the interaction
#' test (effect_modification_test), and the risk differences by level with their
#' test (rd_by_subgroup). Each call reads the analysis file and the
#' baseline weight of its estimand. Old grids without subgroup_vars
#' contribute nothing.
#'
#' @param est_s3 The estimands of the ETT, from `.tte_s3_resolve_ett()`.
#' @param sg_vars The subgroup variables of the ETT.
#' @return A list of calls, from `.s3_call()`.
#' @noRd
.s3_subgroup_calls <- function(est_s3, sg_vars) {
  calls <- list()
  for (sv in sg_vars) {
    for (est in est_s3) {
      calls <- c(calls, .irr_s3_subgroup_calls(est, sv))
      calls[[length(calls) + 1L]] <- .s3_call(
        est$path,
        "rd_by_subgroup",
        est$weight,
        "rdsub",
        sv
      )
    }
  }
  return(calls)
}

#' The md5 digest of a spec object
#'
#' Serialisation version 2 expands the compact vectors of R, so the digest is
#' the same before and after a save.
#'
#' @param spec A parsed specification, or `NULL`.
#' @return Character(1), 32 lower-case hex digits.
#' @noRd
.tte_spec_digest <- function(spec) {
  return(digest::digest(spec, algo = "md5", serializeVersion = 2L))
}

#' The md5 of the spec file of a plan
#'
#' A plan built in code has no `dir_spec_cp`, so it has no spec file. Its
#' value is the digest of its spec object.
#'
#' @param plan A `TTEPlan`.
#' @return Character(1), 32 lower-case hex digits. It stops when the plan
#'   names a spec file that is not there.
#' @noRd
.tte_spec_md5 <- function(plan) {
  if (is.null(plan$dir_spec_cp)) {
    return(.tte_spec_digest(plan$spec))
  }
  path <- plan$spec_path
  if (!file.exists(path)) {
    stop("The spec file of the plan is not there: ", path, call. = FALSE)
  }
  return(digest::digest(file = path, algo = "md5"))
}

#' The spec stamps that s3 sets on every result it stores
#'
#' @param plan A `TTEPlan`.
#' @return A list: `spec_md5_s3`, from `.tte_spec_md5()`, and
#'   `spec_digest_s3`, the digest of the spec object that s3 uses.
#' @noRd
.s3_spec_stamps <- function(plan) {
  return(list(
    spec_md5_s3 = .tte_spec_md5(plan),
    spec_digest_s3 = .tte_spec_digest(plan$spec)
  ))
}

#' Run the s3 enrollment loop and store its results
#'
#' Both s3 loops go through the ONE generic runner. The generic worker calls
#' the target with `do.call()` and EVERY named formal. So the arm_labels bug
#' cannot happen here: a hand-written dispatch script dropped that optional
#' formal without an error.
#'
#' @param self The `TTEPlan`. The name is `self`, so the slot lines read as
#'   they do in `$s3_analyze()`.
#' @param enr_todo Character vector, the enrollment ids.
#' @param enr_items The work items, from `.s3_enrollment_items()`.
#' @param enr_s2_run The s2 run id of each item.
#' @param s3_version Character(1), the swereg version that runs s3.
#' @param spec_stamps From `.s3_spec_stamps()`.
#' @param n_workers,swereg_dev_path,p The pool settings and the progressor.
#' @return Character vector, the s2 version of each stored result.
#' @noRd
.s3_run_enrollment_loop <- function(
  self,
  enr_todo,
  enr_items,
  enr_s2_run,
  s3_version,
  spec_stamps,
  n_workers,
  swereg_dev_path,
  p
) {
  s2_versions <- character(0)
  if (length(enr_items) == 0L) {
    return(s2_versions)
  }
  enr_results <- .batch_run(
    target = .batch_target("swereg", ".s3_enrollment_worker"),
    items = enr_items,
    n_workers = n_workers,
    dev_path = swereg_dev_path,
    p = p
  )

  for (i in seq_along(enr_todo)) {
    self$results_enrollment[[enr_todo[i]]] <- enr_results[[i]]
    # A NULL return stores nothing, so it takes no stamp either.
    if (is.null(enr_results[[i]])) {
      next
    }
    self$results_enrollment[[enr_todo[i]]][[
      "swereg_version_s3"
    ]] <- s3_version
    self$results_enrollment[[enr_todo[i]]][["s1_run_id"]] <- self$s1_run_id
    self$results_enrollment[[enr_todo[i]]][["s2_run_id"]] <-
      enr_s2_run[[enr_todo[i]]]
    for (k in names(spec_stamps)) {
      self$results_enrollment[[enr_todo[i]]][[k]] <- spec_stamps[[k]]
    }
    s2_versions <- c(
      s2_versions,
      enr_results[[i]][["swereg_version_s2"]] %||% NA_character_
    )
  }
  return(s2_versions)
}

#' Run the s3 ETT loop and store its results
#'
#' Estimate health is read off the worker returns of THIS call. Both signals
#' were invisible during a run. The `warning()` inside `.tte_fit_irr()` fires
#' in a worker subprocess. The pool keeps that subprocess's output only when
#' the item fails, so a warning from a successful fit reaches nobody. An NA
#' ratio reached the operator only as an empty cell in a sheet opened days
#' later. In one 30-batch run 1,232 of 1,710 stored ratios were NA and nothing
#' said so. The Slurm log now names both, and the risk differences that are
#' missing or have no interval.
#'
#' @param self The `TTEPlan`. The name is `self`, so the slot lines read as
#'   they do in `$s3_analyze()`.
#' @param ett_todo The ETT rows this call analyses.
#' @param all_items,item_map From `.s3_ett_items()`.
#' @param s3_version Character(1), the swereg version that runs s3.
#' @param spec_stamps From `.s3_spec_stamps()`.
#' @param n_workers,swereg_dev_path,p The pool settings and the progressor.
#' @return A list of three fields, each with one element per worker return.
#'   `ratio` comes from `.s3_irr_health()` and `rd` from `.s3_rd_health()`.
#'   `s2_versions` is the s2 version of the return.
#' @noRd
.s3_run_ett_loop <- function(
  self,
  ett_todo,
  all_items,
  item_map,
  s3_version,
  spec_stamps,
  n_workers,
  swereg_dev_path,
  p
) {
  out <- list(
    ratio = list(),
    rd = list(),
    s2_versions = character(0)
  )
  if (length(all_items) == 0L) {
    return(out)
  }
  all_results <- .batch_run(
    target = .batch_target("swereg", ".s3_ett_worker"),
    items = all_items,
    n_workers = n_workers,
    dev_path = swereg_dev_path,
    p = p
  )

  # Assemble per-ETT results from the flat list
  for (j in seq_along(all_results)) {
    m <- item_map[[j]]
    eid <- ett_todo$ett_id[m$ett_i]
    .s3_store_ett_result(
      self,
      ett_todo,
      all_results,
      j,
      m,
      eid,
      s3_version,
      spec_stamps
    )
    out$s2_versions <- c(
      out$s2_versions,
      all_results[[j]][["swereg_version_s2"]] %||% NA_character_
    )
    out$ratio[[j]] <- .s3_irr_health(all_results[[j]], eid)
    out$rd[[j]] <- .s3_rd_health(all_results[[j]], eid)
  }
  rm(all_results)
  # The horizon decisions, after every worker return is stored. It stops
  # when an ETT of this run has no decision for an estimand. A part-year
  # ETT reads the decision of its source ETT in the grid.
  self$results_ett <- .s3_apply_horizon_rule(
    self$results_ett,
    ett_todo$ett_id,
    self$ett
  )
  return(out)
}

#' Store one worker return of the s3 ETT loop
#'
#' @param self The `TTEPlan`. The name is `self`, so the slot lines read as
#'   they do in `$s3_analyze()`.
#' @param ett_todo The ETT rows this call analyses.
#' @param all_results The worker returns.
#' @param j Integer(1), the return to store.
#' @param m The map entry of the return: the ETT row and the slot.
#' @param eid Character(1), the ETT id.
#' @param s3_version Character(1), the swereg version that runs s3.
#' @param spec_stamps From `.s3_spec_stamps()`.
#' @return `NULL`, invisibly. It changes the plan.
#' @noRd
.s3_store_ett_result <- function(
  self,
  ett_todo,
  all_results,
  j,
  m,
  eid,
  s3_version,
  spec_stamps
) {
  if (is.null(self$results_ett[[eid]])) {
    self$results_ett[[eid]] <- list(
      enrollment_id = ett_todo$enrollment_id[m$ett_i],
      description = ett_todo$description[m$ett_i],
      computed_at = Sys.time()
    )
  }
  # The s2 stamp of each worker is merged, not overwritten. The PP and
  # ITT analysis files of one ETT can come from different s2 versions.
  s2_prev <- if ("swereg_version_s2" %in% names(self$results_ett[[eid]])) {
    list(self$results_ett[[eid]][["swereg_version_s2"]])
  } else {
    list()
  }
  # The file and package stamps are merged for the same reason.
  res <- .s3_merge_stamps(all_results[[j]], self$results_ett[[eid]])
  for (k in names(res)) {
    self$results_ett[[eid]][[k]] <- res[[k]]
  }
  if (!is.null(all_results[[j]])) {
    self$results_ett[[eid]]$swereg_version_s2 <- do.call(
      .s2_version_union,
      c(s2_prev, list(all_results[[j]][["swereg_version_s2"]]))
    )
  }
  self$results_ett[[eid]][["swereg_version_s3"]] <- s3_version
  for (k in names(spec_stamps)) {
    self$results_ett[[eid]][[k]] <- spec_stamps[[k]]
  }
  self$results_ett[[eid]][["s1_run_id"]] <- self$s1_run_id
  self$results_ett[[eid]][["s2_run_id"]] <-
    .tte_s2_run_of(ett_todo)[m$ett_i]
  return(invisible(NULL))
}

#' The ratio health of one worker return
#'
#' @param res One worker return of the s3 ETT loop.
#' @param eid Character(1), the ETT id.
#' @return A list: `irr_id`, `irr_na` and `irr_warn`, one element per ratio
#'   row of every `irr_*` slot of `res`.
#' @noRd
.s3_irr_health <- function(res, eid) {
  irr_id <- character(0)
  irr_na <- logical(0)
  irr_warn <- logical(0)
  for (slot in grep("^irr_", names(res), value = TRUE)) {
    v <- res[[slot]]
    if (!data.table::is.data.table(v) || !"IRR" %in% names(v)) {
      next
    }
    is_na <- is.na(v$IRR)
    w <- if ("warn" %in% names(v)) {
      as.logical(v$warn)
    } else {
      rep(FALSE, nrow(v))
    }
    irr_id <- c(irr_id, rep(eid, nrow(v)))
    irr_na <- c(irr_na, is_na)
    irr_warn <- c(irr_warn, !is.na(w) & w & !is_na)
  }
  return(list(irr_id = irr_id, irr_na = irr_na, irr_warn = irr_warn))
}

#' Warn when s3 ran on analysis files of another swereg version
#'
#' s3 calls the methods of the serialised analysis enrollment, which keep the
#' bindings of the version that ran s2. A result is then computed by that
#' version's estimators, whatever version runs s3.
#'
#' @param s2_versions Character vector, the s2 version of each stored result.
#' @param s3_version Character(1), the swereg version that runs s3.
#' @return `NULL`, invisibly.
#' @noRd
.s3_warn_stale_s2 <- function(s2_versions, s3_version) {
  stale_s2 <- is.na(s2_versions) | s2_versions != s3_version
  if (any(stale_s2)) {
    seen <- unique(s2_versions[stale_s2])
    warning(
      "s3 ran swereg ",
      s3_version,
      " on analysis files that s2 wrote with swereg ",
      paste(ifelse(is.na(seen), "unknown", seen), collapse = ", "),
      ". Those results use the s2 version's estimator methods. ",
      "Rerun s2 to compute them with ",
      s3_version,
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

#' The risk-difference health of one worker return
#'
#' @param res One worker return of the s3 ETT loop.
#' @param eid Character(1), the ETT id.
#' @return A data.frame with one row per `rd_pp*` and `rd_itt*` slot of `res`.
#'   `id` is the ETT id. `missing` is `TRUE` when the slot holds no risk
#'   difference. `no_interval` is `TRUE` when it holds one without an interval.
#' @noRd
.s3_rd_health <- function(res, eid) {
  slots <- grep("^rd_(pp|itt)(_trunc|_untrunc)?$", names(res), value = TRUE)
  rows <- lapply(slots, function(slot) {
    v <- res[[slot]]
    stored <- data.table::is.data.table(v) && nrow(v) > 0L
    missing <- !stored || is.na(v$rd[1L])
    return(data.frame(
      id = eid,
      missing = missing,
      no_interval = !missing && anyNA(c(v$rd_lo[1L], v$rd_hi[1L]))
    ))
  })
  return(do.call(rbind, rows))
}

#' Print the risk-difference lines of s3
#'
#' @param health A list of the returns of `.s3_rd_health()`.
#' @return `NULL`, invisibly. It prints nothing when s3 ran no risk difference.
#' @noRd
.s3_report_rd_health <- function(health) {
  health <- do.call(rbind, health)
  n <- NROW(health)
  if (n == 0L) {
    return(invisible(NULL))
  }
  line <- function(hit, what) {
    cat(sprintf(
      "s3: %d of %d risk differences %s: %s\n",
      sum(hit),
      n,
      what,
      paste(sort(unique(health$id[hit])), collapse = ", ")
    ))
    return(invisible(NULL))
  }
  if (any(health$missing)) {
    line(health$missing, "are missing")
  } else {
    cat(sprintf("s3: all %d risk differences are finite.\n", n))
  }
  if (any(health$no_interval)) {
    line(health$no_interval, "have no interval")
  }
  return(invisible(NULL))
}

#' Print the two estimate-health lines of s3
#'
#' @param health A list of the returns of `.s3_irr_health()`.
#' @return `NULL`, invisibly.
#' @noRd
.s3_report_estimate_health <- function(health) {
  pick <- function(nm) return(unlist(lapply(health, function(h) h[[nm]])))
  irr_id <- pick("irr_id")
  irr_na <- pick("irr_na")
  irr_warn <- pick("irr_warn")
  n_irr <- length(irr_id)
  if (any(irr_na)) {
    cat(sprintf(
      "s3: %d of %d ETT estimates are NA (no events in one arm): %s\n",
      sum(irr_na),
      n_irr,
      paste(sort(unique(irr_id[irr_na])), collapse = ", ")
    ))
  } else {
    cat(sprintf("s3: all %d ETT estimates are finite.\n", n_irr))
  }
  if (any(irr_warn)) {
    cat(sprintf(
      "s3: %d of %d ETT fits raised a warning: %s\n",
      sum(irr_warn),
      n_irr,
      paste(sort(unique(irr_id[irr_warn])), collapse = ", ")
    ))
  } else {
    cat("s3: no ETT fit raised a warning.\n")
  }
  return(invisible(NULL))
}
