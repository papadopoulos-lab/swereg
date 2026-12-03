# The wide tables of the minimum-events rule: one row per outcome and
# comparison, one column per whole follow-up year, per-protocol only. The
# intention-to-treat estimate follows the per-protocol decision, so it needs
# no column of its own.
#
# `.minimum_events_wide()` builds two tables. `yn` holds the verdict of the
# rule at the spec's cut. `cut` holds the largest cut of `.HORIZON_CUT_GRID`
# at which the estimate still passes the rule. The Minimum events and Longest
# reportable sheets of r6_tteplan_feasibility_overview.R read them. Neither
# table holds an event count, a rate or expected events.



#' The per-year table of a horizon record
#'
#' A record of swereg 27.3.1 holds `by_year`. A record of `$s3_analyze()`
#' from swereg 27.3.0 holds none, and its window table still holds
#' `events_expected`, so the table is derived from the windows. A record
#' with neither is a feasibility record of swereg 27.3.0: its windows lost
#' `events_expected` in the worker, and the function stops.
#'
#' @param rec A horizon record.
#' @param ett_id Character(1), for the message.
#' @return The `by_year` table of `.tte_horizon_by_year()`.
#' @noRd
.minimum_events_by_year <- function(rec, ett_id) {
  if (data.table::is.data.table(rec$by_year)) {
    return(rec$by_year)
  }
  win <- rec$windows
  if (is.data.frame(win) && "events_expected" %in% names(win)) {
    return(.tte_horizon_by_year(data.table::as.data.table(win)))
  }
  stop(
    "Minimum events sheets: the record of ETT ",
    ett_id,
    " holds no decision for each follow-up year. It is a feasibility record ",
    "stored before swereg 27.3.1. Rerun the feasibility step, ",
    "$s3_feasibility().",
    call. = FALSE
  )
}


#' The column label of a whole follow-up year
#'
#' @param year Integer, the follow-up years.
#' @param spec The study specification, or `NULL`.
#' @return Character, the label of the spec follow-up with `52 * year`
#'   weeks, and otherwise `"1 year"` or `"<k> years"`.
#' @noRd
.minimum_events_year_label <- function(year, spec) {
  fu <- spec$follow_up %||% list()
  fu_weeks <- vapply(fu, function(f) as.numeric(f$weeks), numeric(1))
  fu_label <- vapply(fu, function(f) as.character(f$label), character(1))
  label <- fu_label[match(year * .HORIZON_WINDOW_WEEKS, fu_weeks)]
  own <- ifelse(year == 1L, "1 year", paste(year, "years"))
  label[is.na(label)] <- own[is.na(label)]
  return(label)
}


#' Stop when a horizon record is too old for the minimum-events tables
#'
#' @param ett `plan$ett`.
#' @param records A list of horizon records, keyed by ETT id.
#' @return `NULL`, invisibly.
#' @noRd
.minimum_events_assert_records <- function(ett, records) {
  # Every record of an ETT of the plan MUST carry `max_passing_cut` and a
  # per-year table.
  for (i in seq_len(nrow(ett))) {
    rec <- records[[ett$ett_id[i]]]
    if (!is.list(rec)) {
      next
    }
    if (!"max_passing_cut" %in% names(rec)) {
      stop(
        "Minimum events sheets: the record of ETT ",
        ett$ett_id[i],
        " holds no max_passing_cut. It was stored before swereg 27.3.0. ",
        "Rerun the step that wrote it.",
        call. = FALSE
      )
    }
    .minimum_events_by_year(rec, ett$ett_id[i])
  }
  return(invisible(NULL))
}


#' Stop when two ETTs of one row have the same follow-up
#'
#' @param ett `plan$ett`.
#' @param ett_fu Numeric, the follow-up of each row of `ett`, in weeks.
#' @param rows Integer, the rows of `ett` that belong to the table row.
#' @param eid Character(1), the enrollment id, for the message.
#' @param o Character(1), the outcome name, for the message.
#' @return `NULL`, invisibly.
#' @noRd
.minimum_events_assert_one_ett <- function(ett, ett_fu, rows, eid, o) {
  for (w in unique(ett_fu[rows])) {
    k <- rows[ett_fu[rows] == w]
    if (length(k) > 1L) {
      stop(
        "Minimum events sheets: ",
        length(k),
        " ETTs (",
        paste(ett$ett_id[k], collapse = ", "),
        ") share enrollment ",
        eid,
        ", outcome '",
        o,
        "' and follow-up ",
        w,
        " weeks, so they cannot share one cell. Give each outcome a ",
        "distinct name.",
        call. = FALSE
      )
    }
  }
  return(invisible(NULL))
}


#' The year cells of one row of the minimum-events tables
#'
#' @param ett `plan$ett`.
#' @param ett_fu Numeric, the follow-up of each row of `ett`, in weeks.
#' @param records A list of horizon records, keyed by ETT id.
#' @param rows Integer, the rows of `ett` that belong to the table row.
#' @param years Integer, the whole follow-up years of the table.
#' @param width Numeric(1), the weeks in one year.
#' @return A list. `yn`, `cut` and `withheld` hold one element per year, `NA`
#'   where the cell is empty. `any_longer` is `TRUE` when at least one cell
#'   reads the `by_year` of a longer ETT.
#' @noRd
.minimum_events_row <- function(ett, ett_fu, records, rows, years, width) {
  yn <- rep(NA_character_, length(years))
  cut <- rep(NA_character_, length(years))
  withheld <- rep(NA, length(years))
  any_longer <- FALSE
  for (j in seq_along(years)) {
    target <- width * years[j]
    k <- rows[ett_fu[rows] == target]
    own <- length(k) == 1L
    if (!own) {
      longer <- rows[ett_fu[rows] > target]
      if (length(longer) == 0L) {
        next
      }
      k <- longer[which.min(ett_fu[longer])]
    }
    rec <- records[[ett$ett_id[k]]]
    if (!is.list(rec)) {
      next
    }
    if (own) {
      fails <- isTRUE(rec$withheld)
      best <- rec$max_passing_cut
    } else {
      by_year <- .minimum_events_by_year(rec, ett$ett_id[k])
      row_k <- by_year[by_year$year == years[j], ]
      fails <- !isTRUE(row_k$reportable)
      best <- row_k$max_passing_cut
      any_longer <- TRUE
    }
    withheld[j] <- fails
    yn[j] <- if (fails) "-" else "Y"
    cut[j] <- if (is.na(best)) {
      "-"
    } else {
      format(best, trim = TRUE)
    }
  }
  return(list(
    yn = yn,
    cut = cut,
    withheld = withheld,
    any_longer = any_longer
  ))
}


#' The wide table of the per-protocol decisions
#'
#' The table has one column per whole follow-up year k = 1 to K. K is the
#' longest follow-up of all ETTs, feasibility-horizon ETTs included, in whole
#' years of `.HORIZON_WINDOW_WEEKS` weeks. No column stands for a follow-up
#' that is not a whole number of years.
#'
#' A cell of year k reads the ETT of its outcome and comparison with a
#' follow-up of `52 * k` weeks. It shows the decision of that record. When no such
#' ETT exists, the cell reads row k of `by_year` of the shortest ETT with a
#' longer follow-up. When no ETT of the row reaches year k, the cell is empty.
#' So an ETT shorter than one year appears in no cell.
#'
#' @param plan A TTEPlan.
#' @param records A list keyed by ETT id. Each element is the per-protocol
#'   horizon record of that ETT. An ETT without a record gets an empty cell.
#' @return A list. `table` is a data.frame with the columns `Outcome`, `#`,
#'   `Comparison` and one column per whole follow-up year. A year column
#'   takes the spec's follow-up label when the spec has a follow-up of that
#'   length, and otherwise `"1 year"` or `"<k> years"`. `yn` holds `"Y"` or `"-"`, `cut`
#'   the largest passing cut or `"-"`. A cell without an ETT record is `NA`,
#'   and `Outcome` is `NA` below the first row of each outcome. `withheld` is
#'   a logical matrix with the shape of the year columns, `NA` where a cell
#'   is empty. `table` has no rows when the plan has no ETT. Every cell shows
#'   the computed verdict of the rule, also for an exempt enrollment. The
#'   `Comparison` of an enrollment that the spec exempts ends with
#'   `" (exempt)"`. `any_exempt` is `TRUE` when at least one enrollment of a
#'   row is exempt. `any_longer` is `TRUE` when at least one cell reads the
#'   `by_year` of a longer ETT. `feasibility_weeks` is the longest follow-up
#'   of a feasibility-horizon ETT, or `NA` when the plan has none. A
#'   horizon-only ETT of `.tte_ceiling_follow_ups()` does not count there.
#'   `ceiling_note` is the note of `.minimum_events_ceilings()`.
#' @noRd
.minimum_events_wide <- function(plan, records) {
  ett <- plan$ett
  width <- .HORIZON_WINDOW_WEEKS
  ett_fu <- as.numeric(ett$follow_up)
  n_years <- if (length(ett_fu) == 0L) {
    0L
  } else {
    as.integer(floor(max(ett_fu) / width))
  }
  years <- seq_len(n_years)
  label <- .minimum_events_year_label(years, plan$spec)
  enr <- .osf_comparison_numbers(plan$spec)
  enr_ids <- unique(c(names(enr), unique(ett$enrollment_id)))
  enr_ids <- enr_ids[enr_ids %in% ett$enrollment_id]
  outcomes <- unique(ett$outcome_name)
  is_feas <- if ("feasibility_horizon" %in% names(ett)) {
    ett$feasibility_horizon %in% TRUE
  } else {
    rep(FALSE, nrow(ett))
  }
  # A horizon-only ETT is either the feasibility horizon or the whole year
  # that decides a part-year horizon.
  ceilings <- .minimum_events_ceilings(plan, is_feas)
  is_feas[ceilings$rows] <- FALSE

  .minimum_events_assert_records(ett, records)

  n <- length(outcomes) * length(enr_ids)
  yn <- matrix(NA_character_, n, n_years)
  cut <- matrix(NA_character_, n, n_years)
  withheld <- matrix(NA, n, n_years)
  out_col <- rep(NA_character_, n)
  num_col <- integer(n)
  cmp_col <- character(n)
  any_longer <- FALSE
  r <- 0L
  for (o in outcomes) {
    for (eid in enr_ids) {
      r <- r + 1L
      if (eid == enr_ids[1L]) {
        out_col[r] <- o
      }
      num_col[r] <- match(eid, enr_ids)
      cmp_col[r] <- .enrollment_label(plan, eid)
      if (.tte_enrollment_rule_exempt(plan$spec, eid)) {
        cmp_col[r] <- paste0(cmp_col[r], " (exempt)")
      }
      rows <- which(ett$enrollment_id == eid & ett$outcome_name == o)
      .minimum_events_assert_one_ett(ett, ett_fu, rows, eid, o)
      cells <- .minimum_events_row(
        ett,
        ett_fu,
        records,
        rows,
        years,
        width
      )
      yn[r, ] <- cells$yn
      cut[r, ] <- cells$cut
      withheld[r, ] <- cells$withheld
      any_longer <- any_longer || cells$any_longer
    }
  }
  base <- data.frame(
    Outcome = out_col,
    `#` = num_col,
    Comparison = cmp_col,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  as_table <- function(m) {
    colnames(m) <- label
    return(cbind(base, as.data.frame(m, stringsAsFactors = FALSE)))
  }
  any_exempt <- any(vapply(
    enr_ids,
    function(eid) .tte_enrollment_rule_exempt(plan$spec, eid),
    logical(1)
  ))
  return(list(
    yn = as_table(yn),
    cut = as_table(cut),
    withheld = withheld,
    any_exempt = n > 0L && any_exempt,
    any_longer = any_longer,
    feasibility_weeks = if (any(is_feas)) max(ett_fu[is_feas]) else NA_real_,
    ceiling_note = ceilings$note
  ))
}


#' The horizon-only ETTs that decide a part-year horizon
#'
#' `.tteplan_add_spec_etts()` adds them through `.tte_ceiling_follow_ups()`.
#' A horizon-only ETT is one of them when its follow-up is a whole year that
#' `.tte_ceiling_follow_ups()` returns for its enrollment.
#'
#' @param plan A TTEPlan.
#' @param is_feas Logical, `TRUE` on each horizon-only row of `plan$ett`.
#' @return A list. `rows` holds the row numbers of those ETTs in `plan$ett`.
#'   `note` holds one sentence per whole year, or is `NULL` when the plan has
#'   no such ETT.
#' @noRd
.minimum_events_ceilings <- function(plan, is_feas) {
  ett <- plan$ett
  rows <- integer(0)
  decides <- list()
  for (i in which(is_feas)) {
    for (fu in .tte_ceiling_follow_ups(plan$spec, ett$enrollment_id[i])) {
      if (fu$weeks == as.numeric(ett$follow_up[i])) {
        rows <- c(rows, i)
        key <- as.character(fu$weeks)
        decides[[key]] <- sort(unique(c(decides[[key]], fu$decides)))
      }
    }
  }
  weeks <- function(x) {
    return(paste0(format(x, trim = TRUE, scientific = FALSE), "-week"))
  }
  note <- vapply(
    names(decides),
    function(key) {
      return(paste0(
        "The ",
        weeks(as.numeric(key)),
        " follow-up is the whole year that decides the ",
        .osf_and(weeks(decides[[key]])),
        " follow-up; no estimate is reported for the ",
        weeks(as.numeric(key)),
        " follow-up."
      ))
    },
    character(1),
    USE.NAMES = FALSE
  )
  return(list(
    rows = rows,
    note = if (length(note) > 0L) paste(note, collapse = " ")
  ))
}
