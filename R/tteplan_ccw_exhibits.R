# The exhibits of clone-censor-weight. `tteplan_*_data()` calls these helpers, so
# a study uses the same calls for both designs.

#' The two groups at the start of each comparison
#'
#' Table 1 and the flow up to enrollment have the persons who start against the
#' comparators. The arms of clone-censor-weight part later.
#'
#' @param results The list of `.exhibit_results()`.
#' @param id Character(1), the enrollment id.
#' @return As `.exhibit_arms()`.
#' @noRd
.exhibit_groups <- function(results, id) {
  if (!.tte_is_ccw_enrollment(results$spec, id)) {
    return(.exhibit_arms(results, id))
  }
  labels <- .tte_arm_labels_resolved(.lookup_arm_labels(results$spec, id))
  return(data.table::data.table(
    enrollment_id = id,
    arm = c("intervention", "comparator"),
    arm_name = unname(labels[c("intervention", "comparator")]),
    reference = c(FALSE, TRUE),
    arm_order = 1:2
  ))
}

.TTE_CCW_TABLE1_NOTE <- paste(
  "Each person who starts treatment is in every arm with a minimum duration.",
  "These arms have the same persons at the start, so they share one column."
)

# The note of table 1. `NULL` with fewer than two duration arms.
.tte_ccw_table1_note <- function(spec, enrollment_id) {
  if (NROW(.tte_ccw_arms(spec, enrollment_id)) > 2L) {
    return(.TTE_CCW_TABLE1_NOTE)
  }
  return(NULL)
}

#' The arms of a results object
#'
#' @param plan A `TTEPlan`.
#' @param eids Character, the enrollment ids.
#' @param arms The two rows of each enrollment, from `.plan_results_arms()`.
#' @return `arms` itself without clone-censor-weight. Else those enrollments have
#'   one row for each arm, and the table has `order` and `same_until_week`: no
#'   person can reach the shortest minimum before that week, so the arms with a
#'   minimum are the same until then.
#' @noRd
.tte_ccw_results_arms <- function(plan, eids, arms) {
  ccw <- Filter(
    function(id) return(.tte_is_ccw_enrollment(plan$spec, id)),
    eids
  )
  if (length(ccw) == 0L) {
    return(arms)
  }
  own <- lapply(ccw, function(id) {
    x <- .tte_ccw_arms(plan$spec, id)
    same <- x$min_weeks[2L] - as.integer(plan$period_width)
    return(data.table::data.table(
      enrollment_id = id,
      arm = x$arm,
      arm_name = x$arm_name,
      reference = x$reference,
      # The comparator is last, as in the sequential design.
      order = c(nrow(x), seq_len(nrow(x) - 1L)),
      same_until_week = if (nrow(x) > 2L && same > 0L) same else NA_integer_
    ))
  })
  arms <- arms[!arms$enrollment_id %in% ccw]
  data.table::set(arms, j = "order", value = 1L + arms$reference)
  data.table::set(arms, j = "same_until_week", value = NA_integer_)
  out <- rbind(arms, data.table::rbindlist(own))
  return(out[order(match(out$enrollment_id, eids))])
}

#' Name the contrasts of clone-censor-weight rows
#'
#' The heading holds the label of the selected trial and the analysis, and the
#' label the two arms. The rows of a sequential trial then get a heading too.
#'
#' @param d The rows of `.exhibit_match()`.
#' @return `d`. A table without clone-censor-weight is unchanged.
#' @noRd
.exhibit_ccw_labels <- function(d) {
  if (!any(!is.na(d[["analysis"]]))) {
    return(d)
  }
  join <- function(...) {
    parts <- list(...)
    return(vapply(
      seq_len(nrow(d)),
      function(i) {
        x <- vapply(parts, function(p) return(as.character(p[i])), "")
        return(paste(unique(x[!is.na(x) & nzchar(x)]), collapse = ". "))
      },
      ""
    ))
  }
  one <- data.table::uniqueN(d$selected) == 1L && !any(d$own_label)
  trial <- if (one) rep(NA_character_, nrow(d)) else d$label
  heading <- join(
    d$group_label,
    trial,
    unname(.TTE_CCW_ANALYSES[d$analysis])
  )
  pair <- paste(d$intervention_name, "vs", d$comparator_name)
  label <- paste0(pair, ifelse(d$secondary %in% TRUE, " (secondary)", ""))
  data.table::set(d, j = "group_label", value = heading)
  data.table::set(d, j = "label", value = label)
  data.table::set(d, j = "own_label", value = FALSE)
  return(d)
}

#' Leave out the second analysis where it repeats the first
#'
#' It does when each entry period allows the follow-up and the minimum-events rule
#' decided the same for each contrast of both analyses. The two can take their
#' decisions from other persons, at a longer follow-up.
#'
#' @param d Rows of estimates, with the decisions that the reader sees.
#' @return `d` without those rows. `second_left_out` marks the trials that lost
#'   them, and a note below the figure or table says so.
#' @noRd
.exhibit_drop_same <- function(d) {
  if (is.null(d[["analysis"]])) {
    return(d)
  }
  second <- d$analysis %in% "full_follow_up"
  contrast <- paste(d$ett_id, d$weights, d$arm, d$reference_arm, sep = "\r")
  at <- match(contrast, contrast[second])
  decided <- function(rows) {
    return(paste(
      d$horizon_reportable_weeks[rows],
      .tte_horizon_withheld(d$horizon_status[rows])
    ))
  }
  same <- d$same_entry_periods %in%
    TRUE &
    decided(seq_len(nrow(d))) == decided(which(second)[at])
  # One contrast with another decision keeps the whole analysis.
  trial <- paste(d$ett_id, d$weights, sep = "\r")
  out <- trial %in% trial[second] & !trial %in% trial[!same]
  data.table::set(d, j = "second_left_out", value = out)
  return(d[which(!(second & out))])
}

# That note, or `NULL`.
.exhibit_same_note <- function(d) {
  same <- d[["second_left_out"]] %in% TRUE
  if (!any(same)) {
    return(NULL)
  }
  weeks <- sort(unique(d$follow_up[same]))
  # Another comparison can have entry periods that do not allow it.
  other <- d$follow_up[!same & !is.na(d$analysis)]
  where <- if (any(weeks %in% other)) {
    paste0("In ", .osf_and(unique(d$enrollment_name[same])), ", every")
  } else {
    "Every"
  }
  return(paste0(
    where,
    " entry period allows ",
    .osf_and(.doc_count(weeks)),
    " weeks of follow-up. The analysis of the entry periods with the full ",
    "follow-up is then the same, and is not shown."
  ))
}

# The note as the last row of a table of text.
.exhibit_note_row <- function(out, note) {
  if (is.null(note)) {
    return(out)
  }
  last <- out[1L]
  data.table::set(last, j = names(last), value = "")
  data.table::set(last, j = 1L, value = note)
  return(rbind(out, last))
}

# The contrasts that each selected trial MUST have: all rows of the sequential
# design, and for the other design the arms against the comparator.
.exhibit_is_main <- function(d) {
  if (is.null(d[["analysis"]])) {
    return(rep(TRUE, nrow(d)))
  }
  return(
    d$analysis %in% c(NA, "all_periods") & !d$secondary %in% TRUE
  )
}

# The order of the contrasts of one trial: the main ones first, by arm.
.exhibit_contrast_order <- function(d, arms) {
  arm <- match(d$arm, arms)
  if (is.null(d[["analysis"]])) {
    return(order(arm))
  }
  analysis <- match(d$analysis, names(.TTE_CCW_ANALYSES))
  return(order(analysis, d$secondary %in% TRUE, arm))
}

# Do all rows of a figure or table come from clone-censor-weight? It then shows
# the risk in each arm, because an arm has no rate and no simple count.
.exhibit_all_ccw <- function(df) {
  analysis <- df[["analysis"]]
  return(!is.null(analysis) && nrow(df) > 0L && !anyNA(analysis))
}

# What the label of a row in `$export()` adds. The labels of an exhibit hold it.
.forest_ccw_suffix <- function(row) {
  if (!is.null(row[["label"]]) || is.na(row[["analysis"]] %||% NA)) {
    return("")
  }
  return(paste0(
    ", ",
    row$intervention_name,
    " vs ",
    row$comparator_name,
    if (row$secondary %in% TRUE) " (secondary)",
    if (row$analysis == "full_follow_up") {
      ", entry periods with the full follow-up"
    }
  ))
}

# The rows of `tteplan_feasibility_data()`, with the contrast in the label.
.exhibit_ccw_windows <- function(out, h, spec, id) {
  for (i in which(!is.na(h$analysis))) {
    contrast <- .tte_ccw_contrast_label(
      spec,
      id[i],
      list(arm = h$contrast_arm[i], reference = h$reference_arm[i]),
      paste0(h$analysis[i], ".")
    )
    data.table::set(out, i, "label", paste0(out$label[i], ": ", contrast))
  }
  data.table::set(out, j = "analysis", value = h$analysis)
  # The decision of s3, and not the verdict of the window.
  ccw <- which(!is.na(h$analysis))
  data.table::set(out, ccw, "pass", h$reported[ccw])
  data.table::set(out, j = "reason", value = .exhibit_ccw_reasons(h, spec, id))
  return(out)
}

# Why the decision on a window can differ from its expected events.
.exhibit_ccw_reasons <- function(h, spec, id) {
  return(vapply(
    seq_len(nrow(h)),
    function(i) {
      if (is.na(h$analysis[i])) {
        return("")
      }
      failed <- !h$reported[i]
      limit <- h$withheld_by[i]
      parts <- c(
        if (failed && !is.na(limit)) {
          main <- list(arm = limit, reference = "never")
          label <- .tte_ccw_contrast_label(spec, id[i], main, "")
          paste(label, "is withheld")
        } else if (failed && h$pass[i] && is.na(h$decided_by_weeks[i])) {
          "another arm or an earlier year fails"
        },
        if (!is.na(h$decided_by_weeks[i])) {
          paste("decided at", .doc_count(h$decided_by_weeks[i]), "weeks")
        }
      )
      return(paste(parts, collapse = ", "))
    },
    ""
  ))
}

# Risks per 10,000, and NE where the rule withholds the contrast.
.exhibit_risk_cells <- function(df, side) {
  risk <- df[[paste0("risk_", side)]]
  hidden <- .forest_withheld(df)
  cell <- .doc_count(round(10000 * risk))
  cell[is.na(risk)] <- "-"
  cell[is.na(risk) & hidden %in% TRUE] <- "NE"
  return(cell)
}

#' The table of estimates of clone-censor-weight
#'
#' @param df The rows after `.forest_text_cells()`.
#' @param label_header,ci The headings of `tteplan_estimates_table()`.
#' @return A data.table for display.
#' @noRd
.exhibit_ccw_table <- function(df, label_header, ci) {
  out <- data.table::data.table(
    Group = df$group_label,
    label = df$txt_desc,
    first = .exhibit_risk_cells(df, "int"),
    second = .exhibit_risk_cells(df, "cmp"),
    rd = df$txt_rd,
    rr = df$txt_rr
  )
  data.table::setnames(
    out,
    c(
      "Group",
      label_header,
      "Risk per 10,000, first arm",
      "Risk per 10,000, second arm",
      paste0("Risk difference per 10,000", ci),
      paste0("Risk ratio", ci)
    )
  )
  return(out[])
}

#' The rows of the flow after enrollment: who leaves each arm, and why
#'
#' @param leaving The table of `.acc_ccw_leaving()`.
#' @param spec The specification.
#' @param eid Character(1), the enrollment id.
#' @return Long rows as `tteplan_flow_data()` has, or `NULL`. `n_arm` counts
#'   person-trials, except in the step `persons`. The kind is `arm` for the first and
#'   last steps and `leaving` for a reason. It takes the trial of
#'   `study$primary_result`, or else the first one at its longest follow-up.
#' @noRd
.tte_ccw_flow_rows <- function(leaving, spec, eid) {
  if (is.null(leaving)) {
    return(NULL)
  }
  x <- leaving[which(
    leaving$enrollment_id == eid & leaving$analysis == "all_periods"
  )]
  if (nrow(x) == 0L) {
    return(NULL)
  }
  primary <- spec$study[["primary_result"]]
  own <- which(
    x$outcome_var %in% primary$outcome & x$follow_up %in% primary$weeks
  )
  x <- if (length(own) > 0L) {
    x[own]
  } else {
    x[which(x$outcome_var == x$outcome_var[1L])]
  }
  longest <- which(x$follow_up == max(x$follow_up))
  x <- x[longest]
  # The comparator is first in the table, and last in an exhibit.
  x <- x[c(seq_len(nrow(x))[-1L], 1L)]
  steps <- c(
    persons = "Persons",
    trials = "Person-trials",
    .TTE_CCW_REASONS
  )
  end <- paste("Followed to week", .doc_count(x$follow_up[1L]))
  steps[["followed"]] <- end
  rows <- lapply(seq_along(steps), function(k) {
    step <- names(steps)[k]
    return(data.table::data.table(
      enrollment_id = eid,
      step_order = 1000 + k,
      step = step,
      kind = if (step %in% c("persons", "trials", "followed")) {
        "arm"
      } else {
        "leaving"
      },
      label = steps[[k]],
      detail = paste0(
        "outcome: ",
        x$outcome_name[1L],
        ", ",
        .doc_count(x$follow_up[1L]),
        " weeks"
      ),
      inclusion = FALSE,
      arm = x$arm,
      arm_name = x$arm_name,
      reference = x$arm == "never",
      arm_order = seq_len(nrow(x)),
      n_arm = as.numeric(x[[step]])
    ))
  })
  return(data.table::rbindlist(rows))
}

# Are the long flow rows those of `.tte_ccw_flow_rows()`?
.flow_is_arm_table <- function(d) {
  own <- d$kind %in% c("arm", "leaving")
  return(if (any(d$kind == "arm")) own else rep(FALSE, nrow(d)))
}

#' The box of the flow diagram with one column for each arm
#'
#' @param rows The rows of `.tte_ccw_flow_rows()`.
#' @param prev_node The node above.
#' @return Lines of the DOT graph.
#' @noRd
.consort_dot_arm_table <- function(rows, prev_node) {
  arms <- .exhibit_arm_labels(rows)
  cell <- function(text, align = "RIGHT", bold = FALSE, fill = "white") {
    text <- gsub("&", "&amp;", text, fixed = TRUE)
    text <- gsub("<", "&lt;", text, fixed = TRUE)
    text <- gsub(">", "&gt;", text, fixed = TRUE)
    text <- gsub("'", "&#39;", text, fixed = TRUE)
    text <- gsub("\"", "&#34;", text, fixed = TRUE)
    # Graphviz aligns each line at the break that ends it.
    left <- align == "LEFT" && grepl("\n", text, fixed = TRUE)
    br <- if (left) "<BR ALIGN=\"LEFT\"/>" else "<BR/>"
    text <- paste0(gsub("\n", br, text, fixed = TRUE), if (left) br)
    return(paste0(
      "<TD ALIGN=\"",
      align,
      "\" BGCOLOR=\"",
      fill,
      "\">",
      if (bold) "<B>",
      text,
      if (bold) "</B>",
      "</TD>"
    ))
  }
  line <- function(cells) {
    return(paste0("<TR>", paste(cells, collapse = ""), "</TR>"))
  }
  wrap <- function(x, width) return(paste(strwrap(x, width), collapse = "\n"))
  head <- c(
    cell("", "LEFT", fill = "#E8F4FD"),
    vapply(
      arms,
      function(a) return(cell(wrap(a, 16L), "CENTER", TRUE, "#E8F4FD")),
      ""
    )
  )
  steps <- unique(rows$step)
  body <- vapply(
    steps,
    function(step) {
      at <- which(rows$step == step)
      own <- rows[at]
      n <- .doc_count(own$n_arm[match(names(arms), own$arm)])
      n[is.na(own$n_arm[match(names(arms), own$arm)])] <- "-"
      bold <- own$kind[1L] == "arm"
      fill <- if (bold) "#EAF6EA" else "#FFF4E0"
      return(line(c(
        cell(own$label[1L], "LEFT", bold, fill),
        vapply(n, cell, "", align = "RIGHT", bold = bold, fill = fill)
      )))
    },
    ""
  )
  # A narrow table keeps the text of the figure large on a page.
  note <- paste(
    c(
      paste0("Arms of the analysis (", rows$detail[1L], ")."),
      "A person who starts treatment has one clone in each",
      "arm with a minimum. Do not add these arms.",
      "All rows below the persons count person-trials."
    ),
    collapse = "\n"
  )
  span <- sub(
    "<TD ",
    paste0("<TD COLSPAN=\"", length(arms) + 1L, "\" "),
    cell(note, "LEFT"),
    fixed = TRUE
  )
  return(c(
    paste0(
      "  arm_table [shape = plaintext, margin = 0, label = <",
      "<TABLE BORDER=\"0\" CELLBORDER=\"1\" CELLSPACING=\"0\" CELLPADDING=\"4\">",
      line(span),
      line(head),
      paste(body, collapse = ""),
      "</TABLE>>];"
    ),
    sprintf("  %s -> arm_table;", prev_node)
  ))
}
