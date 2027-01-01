# The results section for clone-censor-weight: one sentence with the risks of each
# trial, and one table for each analysis.

#' The estimates of one clone-censor-weight trial, as a reader sees them
#'
#' @param x The facts of `.results_facts()`.
#' @param ett_id Character(1).
#' @param weights `"truncated"` or `"untruncated"`.
#' @return Rows of `$get_estimates()` with `status` and `reason` of
#'   `.exhibit_status()`: the main contrasts first, and the second analysis last
#'   if it does not repeat the first.
#' @noRd
.results_ccw_rows <- function(x, ett_id, weights) {
  est <- x$estimates
  # Outside `[ ]`, where `ett_id` and `weights` are columns.
  rows <- which(est$ett_id == ett_id & est$weights == weights)
  own <- .exhibit_status(.exhibit_drop_same(est[rows]))
  return(own[.exhibit_contrast_order(own, unique(own$arm))])
}

# "At least 52 weeks versus Never", with "(secondary)" for two durations.
.results_ccw_contrast <- function(row) {
  return(.doc_escape(paste0(
    row$intervention_name,
    " versus ",
    row$comparator_name,
    if (row$secondary %in% TRUE) " (secondary)"
  )))
}

.results_ccw_risk <- function(risk) {
  return(.results_number(risk * .DOC_DENOMINATOR, 0L))
}

# The cells after the contrast: both risks, RD, RR and the RD for death.
.results_ccw_cells <- function(row) {
  if (row$status == "withheld") {
    return(rep("NE", 4L))
  }
  if (row$status == "not computed") {
    return(rep("not computed", 4L))
  }
  risks <- paste(
    .results_ccw_risk(row$risk_int),
    "and",
    .results_ccw_risk(row$risk_cmp)
  )
  # Two durations can be the same strategy up to the horizon.
  if (startsWith(row$interval_status, "same strategy") %in% TRUE) {
    return(c(risks, rep(row$interval_status, 3L)))
  }
  return(c(risks, .results_cells(row, FALSE)[c(1L, 2L, 4L)]))
}

#' The table of one analysis of one comparison
#'
#' @param x The facts of `.results_facts()`.
#' @param etts The rows of `x$ett` of the comparison.
#' @param weights As for `.results_ccw_rows()`.
#' @param analysis A name of `.TTE_CCW_ANALYSES`.
#' @return Character(1) of Markdown, or `NULL` without a row.
#' @noRd
.results_ccw_table <- function(x, etts, weights, analysis) {
  lines <- lapply(seq_len(nrow(etts)), function(i) {
    e <- etts[i, ]
    d <- .results_ccw_rows(x, e$ett_id, weights)
    # Outside `[ ]`, where `analysis` is a column.
    rows <- which(d$analysis == analysis)
    d <- d[rows]
    # Without any entry period, the second analysis has no table line.
    if (analysis == "full_follow_up" && !.results_ccw_has_periods(x, e)) {
      return(NULL)
    }
    return(vapply(
      seq_len(nrow(d)),
      function(k) {
        return(.doc_table_row(c(
          .doc_escape(.osf_one_line(e$outcome_name)),
          .results_horizon(x, as.numeric(e$follow_up)),
          .results_ccw_contrast(d[k]),
          .results_drop_death(x, e$outcome_var, .results_ccw_cells(d[k]))
        )))
      },
      ""
    ))
  })
  lines <- unlist(lines)
  if (length(lines) == 0L) {
    return(NULL)
  }
  per <- paste0(" per ", .doc_count(.DOC_DENOMINATOR), " persons")
  ci <- paste0(" (", x$pct, "% CI)")
  return(.results_table(
    c(
      "Outcome",
      "Horizon",
      "Contrast",
      paste0("Risks", per, ", first and second arm"),
      paste0("Risk difference", per, ci),
      paste0("Risk ratio", ci),
      if (x$competing) paste0("Risk difference for death", per, ci)
    ),
    lines
  ))
}

# Does an entry period allow the follow-up of this trial?
.results_ccw_has_periods <- function(x, e) {
  return(any(x$ccw_periods[[e$ett_id]] >= e$follow_up))
}

# Both tables of one comparison.
.results_ccw_tables <- function(x, etts, weights) {
  second <- .results_ccw_table(x, etts, weights, "full_follow_up")
  return(c(
    .results_ccw_table(x, etts, weights, "all_periods"),
    if (!is.null(second)) .doc_paragraph("ccw_results_second"),
    second
  ))
}

#' The risks of one trial in all arms, as a sentence
#'
#' @param x The facts of `.results_facts()`.
#' @param e One row of `x$ett`.
#' @return Character(1), or `NULL` when no contrast has an estimate. An arm that
#'   the rule withholds is not named.
#' @noRd
.results_ccw_sentence <- function(x, e) {
  d <- .results_ccw_rows(x, e$ett_id, "truncated")
  d <- d[which(.exhibit_is_main(d) & d$analysis == "all_periods")]
  d <- d[which(!d$status %in% c("withheld", "not computed"))]
  if (nrow(d) == 0L) {
    return(NULL)
  }
  risks <- .results_ccw_risk(c(d$risk_int, d$risk_cmp[1L]))
  arms <- .doc_escape(c(d$intervention_name, d$comparator_name[1L]))
  words <- .results_ccw_words
  return(paste0(
    words[["at"]],
    .results_horizon(x, as.numeric(e$follow_up)),
    words[["risk"]],
    .doc_escape(.osf_one_line(e$outcome_name)),
    words[["per"]],
    .doc_count(.DOC_DENOMINATOR),
    words[["was"]],
    .osf_and(paste0(risks, words[["arm"]], arms)),
    "."
  ))
}

.results_ccw_words <- c(
  at = "At ",
  risk = ", the risk of ",
  per = " per ",
  was = " persons was ",
  arm = " in the arm ",
  periods = "No entry period allows this follow-up",
  second = " (entry periods with the full follow-up)"
)

# The sentences and the tables of one comparison.
.results_ccw_estimates <- function(x, etts) {
  sentences <- unlist(lapply(
    seq_len(nrow(etts)),
    function(i) return(.results_ccw_sentence(x, etts[i, ]))
  ))
  return(c(
    if (length(sentences) > 0L) paste(sentences, collapse = " "),
    .results_ccw_tables(x, etts, "truncated")
  ))
}

#' What s3 could not compute for one trial, with the stored reasons
#'
#' @param x,e As for `.results_missing()`.
#' @return As from `.results_missing()`. The names are those of the analyses.
#' @noRd
.results_ccw_missing <- function(x, e) {
  d <- .results_ccw_rows(x, e$ett_id, "truncated")
  gone <- unique(d$analysis[d$status == "not computed"])
  reasons <- x$skips[[e$ett_id]]
  reason <- vapply(
    gone,
    function(a) {
      if (a == "full_follow_up" && !.results_ccw_has_periods(x, e)) {
        return(.results_ccw_words[["periods"]])
      }
      return(as.character(reasons[a]))
    },
    ""
  )
  label <- ifelse(
    gone == "full_follow_up",
    paste0("contrasts", .results_ccw_words[["second"]]),
    "contrasts"
  )
  return(stats::setNames(reason, label))
}

#' The primary result, with one sentence for each duration arm
#'
#' @param x The facts of `.results_facts()`.
#' @param e The row of `x$ett` of the primary result.
#' @return Character(1).
#' @noRd
.results_ccw_primary <- function(x, e) {
  d <- .results_ccw_rows(x, e$ett_id, .DOC_PRIMARY_WEIGHTS)
  d <- d[which(.exhibit_is_main(d) & d$analysis == "all_periods")]
  words <- .results_words
  return(paste(
    vapply(
      seq_len(nrow(d)),
      function(k) {
        arm <- paste0("For the arm ", .doc_escape(d$intervention_name[k]), ", ")
        cells <- .results_ccw_cells(d[k])
        if (cells[1L] == "NE") {
          held <- words[["held"]]
          return(paste0(
            arm,
            tolower(substr(held, 1L, 1L)),
            substring(held, 2L)
          ))
        }
        if (cells[1L] == "not computed") {
          return(paste0(arm, "the estimate was not computed."))
        }
        primary <- words[["primary"]]
        return(paste0(
          arm,
          tolower(substr(primary, 1L, 1L)),
          substring(primary, 2L),
          .doc_count(.DOC_DENOMINATOR),
          words[["units"]],
          cells[2L],
          words[["ratio"]],
          cells[3L],
          " (",
          x$pct,
          words[["interval"]]
        ))
      },
      ""
    ),
    collapse = " "
  ))
}
