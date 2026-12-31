# Clone-censor-weight in the stages of a TTEPlan. s1 builds the weekly panel, s2
# fits the weights, and s3 reads the weights. The engine is in R/tte_ccw_*.R.

# The memory for the vectors of one s2 worker, in megabytes. A large fit then
# frees memory earlier, and its peak stays below 16 GB.
.TTE_CCW_MAX_VSIZE <- 12 * 1024

#' The arms of one enrollment
#'
#' @param spec The specification of a plan.
#' @param enrollment_id Character(1).
#' @return A data.table with one row for each arm, the comparator first: `arm`
#'   (the id, `never` for the comparator), `arm_name`, `min_weeks` and
#'   `reference`. `NULL` for a sequential enrollment.
#' @noRd
.tte_ccw_arms <- function(spec, enrollment_id) {
  for (e in spec$enrollments[.tte_ccw_enrollments(spec)]) {
    if (!identical(as.character(e$id), as.character(enrollment_id))) {
      next
    }
    regimes <- e$treatment$regimes
    return(data.table::data.table(
      arm = c("never", vapply(regimes, `[[`, "", "id")),
      arm_name = c(
        as.character(e$treatment$arms$comparator %||% .TTE_CCW_COMPARATOR),
        vapply(regimes, `[[`, "", "name")
      ),
      min_weeks = c(NA_integer_, vapply(regimes, `[[`, 1L, "min_weeks")),
      reference = c(TRUE, rep(FALSE, length(regimes)))
    ))
  }
  return(NULL)
}

# Which rows of an ETT grid are clone-censor-weight?
.tte_ett_is_ccw <- function(ett, spec) {
  ids <- vapply(
    spec$enrollments[.tte_ccw_enrollments(spec)],
    function(e) return(as.character(e$id)),
    character(1L)
  )
  return(as.character(ett$enrollment_id) %in% ids)
}

# The name of the panel file of s1, beside the imputed file of the enrollment.
.tte_ccw_panel_file <- function(file_imp) {
  return(paste0("ccw_panel_", file_imp))
}

#' The s2 runs of the clone-censor-weight ETTs of a plan
#'
#' The models are fitted once for each outcome, on the longest follow-up. Every
#' shorter horizon reads the same weights. A horizon-only ETT can be longer than
#' each reported one. It gets its own fit, so it cannot change an estimate.
#'
#' @param ett `plan$ett`.
#' @param spec `plan$spec`.
#' @return A list. `file` has the weight file of each row of `ett`, `NA` for a
#'   sequential one. `fits` has the rows of `ett` that s2 fits.
#' @noRd
.tte_ccw_fits <- function(ett, spec) {
  file <- rep(NA_character_, nrow(ett))
  rows <- which(.tte_ett_is_ccw(ett, spec))
  horizon_only <- vapply(rows, .tte_ett_horizon_only, NA, ett = ett)
  groups <- split(
    rows,
    list(ett$enrollment_id[rows], ett$outcome_var[rows], horizon_only),
    drop = TRUE
  )
  fits <- vapply(
    groups,
    function(g) return(g[which.max(ett$follow_up[g])]),
    integer(1L)
  )
  for (k in seq_along(groups)) {
    file[groups[[k]]] <- ett$file_analysis[fits[k]]
  }
  return(list(file = file, fits = sort(unname(fits))))
}


#' Stop unless a panel or weight file is the one that the plan needs
#'
#' Two runs, or two directories, can have files with the same name.
#'
#' @param made_by The record in the file: `run_id` (of the stage that wrote it),
#'   `enrollment_id`, `outcome`, `follow_up` and `min_weeks`.
#' @param expected The same record, from the plan.
#' @param path The file, for the message.
#' @return `invisible(NULL)`.
#' @noRd
.tte_ccw_check_file <- function(made_by, expected, path) {
  text <- function(x) return(paste(sort(unique(x)), collapse = ", "))
  same <- vapply(
    names(expected),
    function(field) {
      return(identical(text(made_by[[field]]), text(expected[[field]])))
    },
    logical(1L)
  )
  if (!all(same)) {
    stop(
      "The file ",
      path,
      " does not belong to this plan and run. These differ: ",
      paste(names(expected)[!same], collapse = ", "),
      ". Give the directory of this run, or run s1 and s2 again.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The record of the panel file of one enrollment.
.tte_ccw_panel_made_by <- function(ett, spec, enrollment_id, s1_run_id) {
  # Outside `[ ]`, where `enrollment_id` is the column.
  rows <- which(as.character(ett$enrollment_id) == enrollment_id)
  own <- ett[rows]
  return(list(
    run_id = s1_run_id,
    enrollment_id = enrollment_id,
    outcome = unique(own$outcome_var),
    follow_up = as.integer(max(own$follow_up)),
    min_weeks = .tte_ccw_arms(spec, enrollment_id)$min_weeks[-1L]
  ))
}


# s1 --------------------------------------------------------------------------

#' The person-weeks that the weekly panel of one skeleton file needs
#'
#' @param skeleton The person-weeks of the enrolled women of the file.
#' @param design The [TTEDesign] of the enrollment.
#' @param enrolled_ids The enrolled person-trials.
#' @return A data.table with the columns that `.tte_ccw_panel()` reads. The weeks
#'   go from the week before a woman's first enrollment period to the end of the
#'   follow-up of her last one.
#' @noRd
.s1d_ccw_person_weeks <- function(skeleton, design, enrolled_ids) {
  period <- enrolled_ids$enrollment_period_id
  person <- enrolled_ids[[design$person_id_var]]
  width <- design$period_width
  from <- tapply(period, person, min) * width - 1L
  to <- (tapply(period, person, max) + 1L) * width + design$follow_up_time - 1L
  at <- match(as.character(skeleton[[design$person_id_var]]), names(from))
  week <- .tte_week_index0(skeleton$isoyearweek)
  rows <- which(week >= from[at] & week <= to[at])
  cols <- c(
    design$person_id_var,
    "isoyearweek",
    design$treatment_var,
    design$time_treatment_var,
    design$eligible_var,
    .tte_observed_column(design$observed_var),
    design$death_var,
    design$confounder_vars
  )
  # A missing column stops here. The engine would read it as `FALSE`.
  return(skeleton[rows, unique(cols), with = FALSE])
}

#' The weekly panel of one enrollment, for all outcomes
#'
#' The panel is that of `.tte_ccw_panel()` for an outcome that never happens.
#' `.tte_ccw_outcome_panel()` then gives the panel of one outcome. Each skeleton
#' file is read alone, so the person-weeks are never in memory together.
#'
#' @param first One row for each person-trial, after `$s2_ipw()`.
#' @param design The [TTEDesign] of the enrollment.
#' @param paths The files of `.s1d_ccw_person_weeks()`.
#' @param min_weeks Integer vector.
#' @return As from `.tte_ccw_panel()`. `trials` also has the column
#'   `weeks_to_event_<outcome>` of each outcome.
#' @noRd
.s1e_ccw_panel <- function(first, design, paths, min_weeks) {
  event_cols <- paste0("weeks_to_event_", unique(design$outcome_vars))
  no_event <- design$clone()
  no_event$outcome_vars <- ".no_event"
  data.table::set(first, j = "weeks_to_event_.no_event", value = NA_integer_)
  parts <- list()
  n_trials <- 0L
  for (path in paths) {
    person_weeks <- qs2_read(path, nthreads = 1L)
    rows <- which(
      first[[design$person_id_var]] %in% person_weeks[[design$person_id_var]]
    )
    if (length(rows) == 0L) {
      next
    }
    own <- TTEEnrollment$new(first[rows], no_event, data_level = "trial")
    part <- .tte_ccw_panel(own, person_weeks, ".no_event", min_weeks)
    data.table::set(
      part$trials,
      j = event_cols,
      value = own$data[, event_cols, with = FALSE]
    )
    data.table::set(
      part$weeks,
      j = "trial",
      value = part$weeks$trial + n_trials
    )
    n_trials <- n_trials + nrow(part$trials)
    parts[[length(parts) + 1L]] <- part
  }
  panel <- parts[[1L]]
  for (x in c("trials", "weeks")) {
    panel[[x]] <- data.table::rbindlist(lapply(parts, `[[`, x))
    parts <- lapply(parts, function(part) {
      part[[x]] <- NULL
      return(part)
    })
  }
  return(panel)
}


# s2 --------------------------------------------------------------------------

#' The weekly panel of one outcome and follow-up
#'
#' @param panel The return of `.s1e_ccw_panel()`. The function can change it.
#' @param outcome Character(1).
#' @param follow_up Integer(1), in weeks.
#' @return The panel that `.tte_ccw_panel()` gives for this outcome and a design
#'   with this follow-up.
#' @noRd
.tte_ccw_outcome_panel <- function(panel, outcome, follow_up) {
  trials <- panel$trials
  last_event <- trials[[paste0("weeks_to_event_", outcome)]] - 1L
  data.table::set(
    trials,
    j = "planned_end",
    value = pmin(trials$planned_end, as.integer(follow_up))
  )
  last <- pmin(trials$planned_end - 1L, last_event, na.rm = TRUE)
  keep <- panel$weeks$week <= last[panel$weeks$trial]
  if (!all(keep)) {
    panel$weeks <- panel$weeks[keep]
  }
  weeks <- panel$weeks
  # An outcome in the week in which the woman is gone does not count.
  event <- which(weeks$week == last_event[weeks$trial] & !is.na(weeks$outcome))
  data.table::set(weeks, event, "outcome", 1L)
  data.table::set(weeks, event, "death", 0L)
  # A course that ends after the last row was not seen to end.
  unseen <- which(trials$course - trials$lead > last)
  data.table::set(trials, unseen, "course", NA_integer_)
  data.table::set(
    trials,
    j = grep("^weeks_to_event_", names(trials), value = TRUE),
    value = NULL
  )
  return(panel)
}

#' Worker of s2: the weights of one enrollment and outcome
#'
#' @param panel_path The panel file of s1.
#' @param outcome,follow_up The outcome and the longest follow-up of the fit.
#' @param n_threads The data.table and mgcv threads.
#' @param panel_made_by The record that the panel file MUST have.
#' @param s2_run_id The id of this s2 run.
#' @return `list(analysis = )`. It holds `weights` and `models` of
#'   `.tte_ccw_weights()`, the parts of the panel that s3 needs, and `made_by`.
#'   `panel$trials` also has the columns of `.tte_ccw_ends()`.
#' @noRd
.s2_ccw_worker <- function(
  panel_path,
  outcome,
  follow_up,
  n_threads,
  panel_made_by,
  s2_run_id
) {
  data.table::setDTthreads(n_threads)
  limit <- mem.maxVSize()
  on.exit(mem.maxVSize(limit))
  mem.maxVSize(.TTE_CCW_MAX_VSIZE)
  panel <- qs2_read(panel_path, nthreads = 1L)
  .tte_ccw_check_file(panel$made_by, panel_made_by, panel_path)
  panel <- .tte_ccw_outcome_panel(panel, outcome, follow_up)
  ends <- .tte_ccw_ends(panel)
  out <- .tte_ccw_weights(panel)
  panel$trials <- cbind(panel$trials, ends)
  panel$weeks <- NULL
  return(list(
    analysis = list(
      weights = out$weights,
      models = out$models,
      panel = panel,
      made_by = list(
        run_id = s2_run_id,
        enrollment_id = panel_made_by$enrollment_id,
        outcome = outcome,
        follow_up = as.integer(follow_up),
        min_weeks = panel$min_weeks
      ),
      swereg_version_s2 = as.character(utils::packageVersion("swereg"))
    )
  ))
}

#' Run s2 for the clone-censor-weight ETTs of a plan
#'
#' @param ett,spec The grid and the specification of the plan.
#' @param output_dir,out_abs The directory, and its absolute path.
#' @param run_ids Character vector with `s1`, the run that made the panels, and
#'   `s2`, this run.
#' @param n_threads,n_workers,dev_path,p The settings of the workers.
#' @return The return of the dispatcher.
#' @noRd
.s2_ccw_run <- function(
  ett,
  spec,
  output_dir,
  out_abs,
  run_ids,
  n_threads,
  n_workers,
  dev_path,
  p
) {
  rows <- .tte_ccw_fits(ett, spec)$fits
  items <- lapply(rows, function(i) {
    return(list(
      panel_path = file.path(output_dir, .tte_ccw_panel_file(ett$file_imp[i])),
      outcome = ett$outcome_var[i],
      follow_up = ett$follow_up[i],
      n_threads = n_threads,
      panel_made_by = .tte_ccw_panel_made_by(
        ett,
        spec,
        as.character(ett$enrollment_id[i]),
        run_ids[["s1"]]
      ),
      s2_run_id = run_ids[["s2"]]
    ))
  })
  outputs <- lapply(rows, function(i) {
    return(c(analysis = file.path(out_abs, ett$file_analysis[i])))
  })
  ids <- paste0("s2_", ett$file_analysis[rows], recycle0 = TRUE)
  names(items) <- names(outputs) <- ids
  .stage_count_line(
    length(items),
    "Loop 2: Clone-censor-weight, one fit for each outcome (%d file(s))\n"
  )
  return(.s2_dispatch_nonempty(
    ".s2_ccw_worker",
    items,
    outputs,
    n_workers,
    dev_path,
    p
  ))
}


# s3 --------------------------------------------------------------------------

#' Worker of s3: the risks of one clone-censor-weight ETT
#'
#' It reads the weights of s2 and fits no model.
#'
#' @param weights_path The weight file of s2.
#' @param ett_id,follow_up The ETT and its follow-up in weeks.
#' @param arms The table of `.tte_ccw_arms()`.
#' @param conf_level,horizon_rule As for `.s3_ett_worker()`.
#' @param estimates Logical. `FALSE` gives the minimum-events records only, for a
#'   horizon-only ETT.
#' @param n_threads The data.table threads.
#' @param made_by The record that the weight file MUST have.
#' @return A list of result slots: those of `.tte_ccw_judge()`, and for a reported
#'   ETT `leaving_ccw`, the table of `.tte_ccw_count_exits()` with the column
#'   `analysis`, and `ccw`, which has:
#'   - `arms`;
#'   - `risks` and `contrasts` of `.tte_ccw_risks()` for each week, with the arm
#'     ids, and the column `analysis`: `all_periods`, or `full_follow_up` for the
#'     entry periods that allow the whole follow-up;
#'   - `skipped`, the reason of an analysis that gave no result;
#'   - `models`, `n_boot`, `seed` and `conf_level`.
#' @noRd
.s3_ccw_worker <- function(
  weights_path,
  ett_id,
  follow_up,
  arms,
  conf_level,
  horizon_rule,
  estimates,
  n_threads,
  made_by
) {
  data.table::setDTthreads(n_threads)
  data_files <- .s3_file_record(weights_path)
  stored <- qs2_read(weights_path, nthreads = 1L)
  .tte_ccw_check_file(stored$made_by, made_by, weights_path)
  # The engine names an arm by its minimum.
  codes <- c("never", as.character(arms$min_weeks[-1L]))
  out <- .tte_ccw_judge(stored, arms, follow_up, horizon_rule)
  if (estimates) {
    trials <- stored$panel$trials
    analysed <- .tte_ccw_analyses(trials, follow_up)
    out$leaving_ccw <- data.table::rbindlist(
      lapply(analysed, function(keep) {
        return(.tte_ccw_count_exits(
          trials,
          arms,
          follow_up,
          stored$panel$person_id_var,
          keep
        ))
      }),
      idcol = "analysis"
    )
    risks <- contrasts <- skipped <- list()
    for (analysis in c("all_periods", "full_follow_up")) {
      one <- .s3_safe_call(
        \() {
          return(.tte_ccw_risks(
            stored$weights,
            stored$panel,
            seq_len(follow_up),
            n_boot = .S3_RD_N_BOOT,
            seed = .S3_RD_SEED,
            conf_level = conf_level,
            full_horizon = analysis == "full_follow_up"
          )[c("risks", "contrasts")])
        },
        paste("clone-censor-weight,", analysis),
        ett_id
      )
      if (isTRUE(one$skipped)) {
        skipped[[analysis]] <- one$reason
        next
      }
      risks[[analysis]] <- one$risks
      contrasts[[analysis]] <- one$contrasts
    }
    with_ids <- function(tables) {
      x <- data.table::rbindlist(tables, idcol = "analysis")
      for (col in intersect(c("arm", "reference"), names(x))) {
        data.table::set(x, j = col, value = arms$arm[match(x[[col]], codes)])
      }
      return(x)
    }
    out$ccw <- list(
      arms = arms,
      risks = with_ids(risks),
      contrasts = with_ids(contrasts),
      skipped = skipped,
      models = stored$models,
      n_boot = .S3_RD_N_BOOT,
      seed = .S3_RD_SEED,
      conf_level = conf_level
    )
  }
  out$swereg_version_s2 <- stored$swereg_version_s2
  out$data_files <- data_files
  out$packages_s3 <- .loaded_package_versions()
  return(out)
}

#' The woman-trials of each analysis
#'
#' The second analysis keeps the woman-trials that `.tte_ccw_risks()` keeps.
#'
#' @return A list of logical vectors along `trials`.
#' @noRd
.tte_ccw_analyses <- function(trials, follow_up) {
  return(list(
    all_periods = rep(TRUE, nrow(trials)),
    full_follow_up = trials$planned_end >= follow_up
  ))
}

#' What s3 and the feasibility step both store for one ETT
#'
#' @param stored The weight file of s2.
#' @param arms,follow_up,horizon_rule As for `.s3_ccw_worker()`.
#' @return A list. `horizon_ccw` has the minimum-events record of each contrast,
#'   by analysis. `persons_ccw` is the return of `.tte_ccw_persons_weighted()`.
#' @noRd
.tte_ccw_judge <- function(stored, arms, follow_up, horizon_rule) {
  codes <- c("never", as.character(arms$min_weeks[-1L]))
  panel <- stored$panel
  return(list(
    horizon_ccw = lapply(
      .tte_ccw_analyses(panel$trials, follow_up),
      function(keep) {
        return(.tte_ccw_horizon_records(
          stored$weights,
          keep,
          arms$arm,
          codes,
          follow_up,
          horizon_rule
        ))
      }
    ),
    persons_ccw = .tte_ccw_persons_weighted(
      panel$persons,
      stored$weights,
      panel$trials,
      panel$person_id_var,
      arms
    )
  ))
}

#' The minimum-events record of each contrast
#'
#' The rule is that of the sequential design, on the truncated weights of the two
#' arms of the contrast. In a record of two minima, the arm with the longer one is
#' the `intervention`, and the other the `comparator`.
#'
#' @param weights The weights of s2.
#' @param trials Logical vector, the woman-trials that count.
#' @param ids,codes The id of each arm, and its name in `weights`. The
#'   comparator is first.
#' @param follow_up,rule As for `.tte_horizon_record()`.
#' @return A list of records, each with the ids `arm` and `reference`. The name is
#'   the arm id for a contrast against the comparator, and `<arm> vs
#'   <reference>` for two minima.
#' @noRd
.tte_ccw_horizon_records <- function(
  weights,
  trials,
  ids,
  codes,
  follow_up,
  rule
) {
  weight_trunc <- arm <- week <- outcome <- NULL
  # The rule adds weights, so one row for each arm, week and event is enough.
  sums <- weights[
    trials[weights$trial],
    list(weight_trunc = sum(weight_trunc)),
    by = list(arm = as.character(arm), tstart = week, event = outcome)
  ]
  data.table::set(sums, j = "tstop", value = sums$tstart + 1L)
  # Each arm against each earlier one, as the contrasts of `.tte_ccw_risks()`.
  # The comparator is first, so its contrasts come first.
  pairs <- utils::combn(seq_along(codes), 2L)
  records <- lapply(seq_len(ncol(pairs)), function(k) {
    b <- pairs[1L, k]
    a <- pairs[2L, k]
    x <- sums[arm %in% codes[c(a, b)]]
    data.table::set(x, j = "treated", value = x$arm == codes[a])
    record <- .tte_horizon_record(
      x,
      "weight_trunc",
      follow_up,
      rule,
      "treated"
    )
    return(c(list(arm = ids[a], reference = ids[b]), record))
  })
  names(records) <- ifelse(
    pairs[1L, ] == 1L,
    ids[pairs[2L, ]],
    paste(ids[pairs[2L, ]], "vs", ids[pairs[1L, ]])
  )
  return(records)
}

#' The s3 work items of the clone-censor-weight ETTs of one call
#'
#' @param rows The rows of `ett` that this call analyses.
#' @param ett,spec The whole grid and the specification of the plan.
#' @param output_dir The directory of the weight files.
#' @param rule The minimum-events rule.
#' @param n_threads The threads of one worker.
#' @return A list of items, named by ETT id.
#' @noRd
.s3_ccw_items <- function(rows, ett, spec, output_dir, rule, n_threads) {
  file <- .tte_ccw_fits(ett, spec)$file
  fit <- match(file, ett$file_analysis)
  conf_level <- .s3_conf_level(spec)
  items <- lapply(rows, function(i) {
    rule$exempt <- .tte_enrollment_rule_exempt(spec, ett$enrollment_id[i])
    arms <- .tte_ccw_arms(spec, ett$enrollment_id[i])
    return(list(
      weights_path = file.path(output_dir, file[i]),
      ett_id = ett$ett_id[i],
      follow_up = as.integer(ett$follow_up[i]),
      arms = arms,
      conf_level = conf_level,
      horizon_rule = rule,
      estimates = !.tte_ett_horizon_only(ett, i),
      n_threads = n_threads,
      made_by = list(
        run_id = .tte_s2_run_of(ett)[i],
        enrollment_id = as.character(ett$enrollment_id[i]),
        outcome = ett$outcome_var[i],
        follow_up = as.integer(ett$follow_up[fit[i]]),
        min_weeks = arms$min_weeks[-1L]
      )
    ))
  })
  names(items) <- ett$ett_id[rows]
  return(items)
}

#' Run s3 for clone-censor-weight ETTs and store the results
#'
#' The minimum-events rule comes before the plan changes. After an error, the plan
#' holds no result that the rule has not judged.
#'
#' @param self The `TTEPlan`.
#' @param ett_todo The ETT rows of this call.
#' @param items From `.s3_ccw_items()`, in the order of `ett_todo`.
#' @param s3_version,spec_stamps,n_workers,swereg_dev_path,p As for
#'   `.s3_run_ett_loop()`.
#' @return As from `.s3_run_ett_loop()`.
#' @noRd
.s3_run_ccw_loop <- function(
  self,
  ett_todo,
  items,
  s3_version,
  spec_stamps,
  n_workers,
  swereg_dev_path,
  p
) {
  out <- list(rd = list(), s2_versions = character(0))
  if (length(items) == 0L) {
    return(out)
  }
  if (length(self$spec$subgroups) > 0L) {
    cat("s3: no subgroup analysis for the design clone_censor_weight.\n")
  }
  results <- .batch_run(
    target = .batch_target("swereg", ".s3_ccw_worker"),
    items = items,
    n_workers = n_workers,
    dev_path = swereg_dev_path,
    p = p
  )
  computed <- results
  # The rule can need a source ETT of an earlier run.
  ids <- ett_todo$ett_id
  judged <- self$results_ett
  judged[ids] <- results
  results <- .s3_apply_ccw_rule(judged, ids, self$ett)[ids]
  for (j in seq_along(results)) {
    .s3_store_ett_result(
      self,
      ett_todo,
      results,
      j,
      list(ett_i = j),
      ett_todo$ett_id[j],
      s3_version,
      spec_stamps
    )
    if (items[[j]]$estimates) {
      out$rd[[length(out$rd) + 1L]] <- .s3_ccw_health(
        # Before the rule, because a withheld number is not a missing one.
        computed[[j]]$ccw$contrasts,
        ett_todo$ett_id[j],
        items[[j]]$follow_up
      )
    }
  }
  .s3_drop_ccw_part_years(self, ids)
  out$s2_versions <- vapply(results, `[[`, "", "swereg_version_s2")
  .s3_ccw_report(results)
  return(out)
}

# As `.s3_rd_health()`: the main contrasts at the end of follow-up.
.s3_ccw_health <- function(contrasts, ett_id, follow_up) {
  analysis <- secondary <- weeks <- NULL
  main <- if (nrow(contrasts) > 0L) {
    contrasts[
      analysis == "all_periods" & !secondary & weeks == follow_up
    ]
  }
  missing <- is.null(main) || nrow(main) == 0L || anyNA(main$rd)
  return(data.frame(
    id = ett_id,
    missing = missing,
    no_interval = !missing && anyNA(main$rd_lo)
  ))
}

#' Apply the minimum-events rule to clone-censor-weight results
#'
#' Each contrast of each analysis has a decision of its own, made on its two arms
#' and its women. It holds for both kinds of weight. `.tte_ccw_combine()` then
#' gives a contrast of two minima the limits of its arms. As in the sequential
#' design, a part-year ETT takes the decision of the next whole
#' year, and an exempt enrollment keeps all estimates.
#'
#' @param results_ett,ett_ids,ett As for `.s3_apply_horizon_rule()`.
#' @return `results_ett`, with the withheld contrasts set to `NA`.
#' @noRd
.s3_apply_ccw_rule <- function(results_ett, ett_ids, ett) {
  sources <- .tte_horizon_sources(ett)
  part <- ett_ids %in% names(sources)
  for (eid in c(ett_ids[!part], ett_ids[part])) {
    res <- results_ett[[eid]]
    source <- sources[[eid]]
    for (analysis in names(res$horizon_ccw)) {
      records <- res$horizon_ccw[[analysis]]
      if (!is.null(source)) {
        from <- results_ett[[source$ett_id]]$horizon_ccw[[analysis]]
        records <- .tte_ccw_records_from_source(records, from, eid, source)
      }
      records <- .tte_ccw_combine(records)
      res$horizon_ccw[[analysis]] <- records
      res$ccw$contrasts <- .tte_ccw_withhold(
        res$ccw$contrasts,
        analysis,
        records
      )
    }
    results_ett[[eid]] <- res
  }
  return(results_ett)
}

# The records of a part-year ETT, with the decisions of its source ETT. A partial
# run can find a source that an earlier s3 decided under another rule. It stops
# then: the weights of the source are not at hand here.
.tte_ccw_records_from_source <- function(records, from, eid, source) {
  for (arm in names(records)) {
    old <- from[[arm]]$rule
    if (!is.null(old) && !identical(old, records[[arm]]$rule)) {
      stop(
        "s3_analyze(): ETT ",
        eid,
        " takes the decision of the minimum-events rule from ETT ",
        source$ett_id,
        ". That decision was made with another threshold or exemption than ",
        "the specification has now. Run $s3_analyze() on both ETTs.",
        call. = FALSE
      )
    }
    records[[arm]] <- .tte_horizon_from_source(
      records[[arm]],
      from[[arm]],
      eid,
      source,
      "s3_analyze()"
    )
    records[[arm]]$withheld_by <- from[[arm]]$withheld_by
  }
  return(records)
}

#' Report a contrast of two minima no longer than each of its arms
#'
#' The difference of two arms and one RD against the comparator give the other
#' RD. So the contrast is withheld when its own decision fails, and when one of
#' its arms is withheld against the comparator. The contrasts against the
#' comparator do not depend on it.
#'
#' @param records The records of one analysis, from `.tte_ccw_horizon_records()`.
#' @return `records`. A contrast that an arm limits has the status of that arm,
#'   and `withheld_by`, its id. A second call changes nothing.
#' @noRd
.tte_ccw_combine <- function(records) {
  main <- Filter(function(r) return(r$reference == "never"), records)
  names(main) <- vapply(main, `[[`, "", "arm")
  for (k in names(records)) {
    own <- records[[k]]
    if (own$reference == "never") {
      next
    }
    # The contrast itself is first, so it keeps its own status in a tie.
    all <- c(list(own), main[c(own$arm, own$reference)])
    values <- function(field) return(vapply(all, `[[`, own[[field]], field))
    limit <- all[[which.min(values("reportable_weeks"))]]
    if (limit$reportable_weeks < own$reportable_weeks) {
      fields <- c("reportable_weeks", "fail_lo", "fail_hi", "fail_arm")
      own[fields] <- limit[fields]
      own$withheld_by <- limit$arm
      if (!isTRUE(own$exempt)) {
        own$status <- sub(
          paste0(.HORIZON_STATUS_PREFIX, ": "),
          paste0(.HORIZON_STATUS_PREFIX, ": ", limit$arm, " against never, "),
          limit$status,
          fixed = TRUE
        )
      }
    }
    own$withheld <- any(values("withheld"))
    # It passes a cut that it and both arms pass.
    own$max_passing_cut <- min(values("max_passing_cut"))
    years <- lapply(all, `[[`, "by_year")
    own$by_year <- data.table::copy(own$by_year)
    data.table::set(
      own$by_year,
      j = "reportable",
      value = Reduce(`&`, lapply(years, `[[`, "reportable"))
    )
    data.table::set(
      own$by_year,
      j = "max_passing_cut",
      value = do.call(pmin, lapply(years, `[[`, "max_passing_cut"))
    )
    records[[k]] <- own
  }
  return(records)
}

#' Drop the part-year results that hold an older decision of their source
#'
#' A run on the whole-year ETT alone can change the decision that a stored
#' part-year result took from it. That result MUST NOT stay in the plan.
#'
#' @param self The `TTEPlan`.
#' @param ids The ETTs that this call stored.
#' @return `invisible(NULL)`. It prints the ETTs to run again.
#' @noRd
.s3_drop_ccw_part_years <- function(self, ids) {
  sources <- .tte_horizon_sources(self$ett)
  sources <- Filter(function(s) return(s$ett_id %in% ids), sources)
  sources <- sources[setdiff(names(sources), ids)]
  for (eid in names(sources)) {
    old <- self$results_ett[[eid]]$horizon_ccw
    from <- self$results_ett[[sources[[eid]]$ett_id]]$horizon_ccw
    if (is.null(old) || .tte_ccw_same_decisions(old, from)) {
      next
    }
    self$results_ett[[eid]] <- NULL
    cat(sprintf(
      paste0(
        "s3: dropped the result of ETT %s. ETT %s decides it, and that ",
        "decision changed. Run $s3_analyze() on ETT %s again.\n"
      ),
      eid,
      sources[[eid]]$ett_id,
      eid
    ))
  }
  return(invisible(NULL))
}

# Do the part-year records hold the rule and the decisions of their source? The
# reportable weeks differ, because the part-year follow-up is shorter.
.tte_ccw_same_decisions <- function(records, from) {
  fields <- c("rule", setdiff(.HORIZON_DECISION_FIELDS, "reportable_weeks"))
  same <- function(a, b) return(isTRUE(all.equal(a[fields], b[fields])))
  return(all(vapply(
    names(records),
    function(analysis) {
      own <- records[[analysis]]
      return(all(mapply(same, own, from[[analysis]][names(own)])))
    },
    NA
  )))
}

# The contrasts, without the estimates that the records of one analysis withhold.
.tte_ccw_withhold <- function(contrasts, analysis, records) {
  if (is.null(contrasts)) {
    return(NULL)
  }
  # The numbers are removed by reference, and the caller keeps the first ones.
  contrasts <- data.table::copy(contrasts)
  for (record in records) {
    if (!record$withheld || isTRUE(record$exempt)) {
      next
    }
    own <- contrasts$analysis == analysis &
      contrasts$arm == record$arm &
      contrasts$reference == record$reference
    late <- own & contrasts$weeks > record$reportable_weeks
    contrasts <- .tte_rd_withhold_rows(contrasts, late, record$status)
    if (record$reference != "never") {
      # The plan keeps the risk difference for death against the comparator, as
      # in the sequential design.
      death <- c("rd_death", "rd_death_lo", "rd_death_hi")
      data.table::set(contrasts, which(late), death, NA_real_)
      data.table::set(contrasts, which(late), "rd_death_status", record$status)
    }
  }
  return(contrasts)
}

# The line of `.s3_horizon_report()` for clone-censor-weight.
.s3_ccw_report <- function(results, step = "s3", verb = "withheld") {
  withheld <- function(record) {
    return(record$withheld && !isTRUE(record$exempt))
  }
  hits <- character()
  n <- 0L
  for (eid in names(results)) {
    # One list, with names as `all_periods.min52`.
    records <- unlist(results[[eid]]$horizon_ccw, recursive = FALSE)
    n <- n + length(records)
    records <- Filter(withheld, records)
    weeks <- vapply(records, `[[`, 1, "reportable_weeks")
    what <- paste0(
      eid,
      " (",
      names(records),
      ", ",
      weeks,
      " w)",
      recycle0 = TRUE
    )
    hits <- c(hits, what)
  }
  cat(sprintf(
    "%s: the minimum-events rule %s %d of %d clone-censor-weight contrasts%s\n",
    step,
    verb,
    length(hits),
    n,
    if (length(hits) > 0L) {
      paste0(" (reportable weeks): ", paste(hits, collapse = ", "))
    } else {
      "."
    }
  ))
  return(invisible(NULL))
}
