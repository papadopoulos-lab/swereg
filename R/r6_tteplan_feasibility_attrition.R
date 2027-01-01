# The Attrition by arm sheet of feasibility.xlsx. `.write_feasibility_sheets()` in
# r6_tteplan_feasibility.R writes it with the other overview sheets.

#' Merge the steps of several comparisons without a change to any order
#'
#' @param orders A list of character vectors, the steps of each comparison.
#' @return Character, every step once. Each comparison has its own order in it.
#'   `NULL` when two comparisons apply the same steps in a different order.
#' @noRd
.overview_merge_steps <- function(orders) {
  out <- character(0)
  left <- unique(unlist(orders))
  while (length(left) > 0L) {
    # A step is free when no comparison has another open step before it.
    free <- vapply(
      left,
      function(step) {
        return(all(vapply(
          orders,
          function(o) return(!step %in% o || step == setdiff(o, out)[1L]),
          NA
        )))
      },
      NA
    )
    if (!any(free)) {
      return(NULL)
    }
    out <- c(out, left[free][1L])
    left <- left[!free | cumsum(free) > 1L]
  }
  return(out)
}


#' The comparisons that share one order of steps
#'
#' @param orders A list by enrollment id of the steps of each comparison.
#' @return A list of blocks. Each has `eids` and the merged `steps`. A
#'   comparison is in the first block that can keep its order.
#' @noRd
.overview_step_blocks <- function(orders) {
  blocks <- list()
  for (eid in names(orders)) {
    at <- length(blocks) + 1L
    steps <- orders[[eid]]
    for (k in seq_along(blocks)) {
      merged <- .overview_merge_steps(orders[c(blocks[[k]]$eids, eid)])
      if (!is.null(merged)) {
        at <- k
        steps <- merged
        break
      }
    }
    eids <- if (at <= length(blocks)) blocks[[at]]$eids
    blocks[[at]] <- list(eids = c(eids, eid), steps = steps)
  }
  return(blocks)
}


#' The person-trials left after each step of a block, and removed by it
#'
#' @param block One element of `.overview_step_blocks()`.
#' @param counts A list by enrollment id of `.tte_attrition_steps()`.
#' @return A list of two matrices, `left` and `removed`, with one row per step
#'   and the columns intervention and comparator of each comparison.
#' @noRd
.overview_attrition_counts <- function(block, counts) {
  cols <- as.vector(rbind(
    paste(block$eids, "intervention"),
    paste(block$eids, "comparator")
  ))
  left <- matrix(
    NA_real_,
    length(block$steps),
    length(cols),
    dimnames = list(block$steps, cols)
  )
  removed <- left
  for (i in seq_along(block$eids)) {
    g <- counts[[block$eids[i]]]
    j <- 2L * i - 1:0
    n <- as.matrix(g[, c("n_arm_intervention", "n_arm_comparator")])
    left[g$step_name, j] <- n
    removed[g$step_name, j] <- rbind(NA, -diff(n))
  }
  return(list(left = left, removed = removed))
}


#' The steps that remove nobody in any comparison that has them
#'
#' @param counts A list by enrollment id of `.tte_attrition_steps()`.
#' @return Character, the steps. A step with an unknown removal in one comparison
#'   is not among them.
#' @noRd
.overview_nobody <- function(counts) {
  none <- unlist(lapply(unname(counts), function(g) {
    n <- diff(g$n_arm_intervention) %in% 0 & diff(g$n_arm_comparator) %in% 0
    return(stats::setNames(n, g$step_name[-1L]))
  }))
  return(setdiff(names(none), names(none)[!none]))
}


#' Write one table of the Attrition by arm sheet
#'
#' @param title The title above the table.
#' @param m A matrix of `.overview_attrition_counts()`.
#' @param labels The labels of the steps, named by step.
#' @param nobody The steps that remove nobody in any comparison.
#' @param row The row of the title.
#' @return The first row after the table and two empty rows.
#' @noRd
.write_overview_attrition_block <- function(
  wb,
  sht,
  title,
  m,
  labels,
  nobody,
  row
) {
  n_steps <- nrow(m)
  openxlsx::writeData(wb, sht, title, startRow = row)
  openxlsx::addStyle(
    wb,
    sht,
    openxlsx::createStyle(textDecoration = "bold"),
    rows = row,
    cols = 1L
  )
  d <- data.frame(
    Step = seq_len(n_steps),
    Criterion = unname(labels[rownames(m)]),
    m,
    check.names = FALSE,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  openxlsx::writeData(
    wb,
    sht,
    d,
    startRow = row + 1L,
    headerStyle = openxlsx::createStyle(
      textDecoration = "bold",
      fgFill = .OVERVIEW_FILL[["grey"]],
      wrapText = TRUE
    )
  )
  openxlsx::addStyle(
    wb,
    sht,
    openxlsx::createStyle(numFmt = "#,##0"),
    rows = row + 1L + seq_len(n_steps),
    cols = 2L + seq_len(ncol(m)),
    gridExpand = TRUE,
    stack = TRUE
  )
  red <- which(rownames(m) %in% nobody)
  if (length(red) > 0L) {
    openxlsx::addStyle(
      wb,
      sht,
      openxlsx::createStyle(fgFill = .OVERVIEW_FILL[["red"]]),
      rows = row + 1L + red,
      cols = seq_len(ncol(d)),
      gridExpand = TRUE,
      stack = TRUE
    )
  }
  return(row + n_steps + 3L)
}


#' Write the Attrition by arm sheet
#'
#' Comparisons that cannot share one order of steps have tables of their own.
#' @noRd
.write_overview_attrition <- function(wb, plan) {
  sht <- .SHEETS_OVERVIEW[["attrition"]]
  start <- .overview_head(
    wb,
    sht,
    "Attrition by arm: person-trials left after each step, and removed by it",
    paste0(
      "One column per comparison and arm, before the comparator draw. Steps ",
      "run top to bottom, so a step removes only what the steps above it left. ",
      "A comparison with another order of steps has tables of its own. ",
      "An empty cell is a step that the comparison does not have, or a count ",
      "that is not stored. ",
      "A row in red removes nobody in any comparison, and every count is known: its variable may be ",
      "missing from the data (see the Coverage sheets)."
    ),
    c(red = "Removes nobody in any comparison")
  )
  att <- plan$get_attrition()
  if (nrow(att) == 0L) {
    openxlsx::writeData(wb, sht, "(no attrition rows)", startRow = start)
    return(invisible(NULL))
  }
  eids <- .attrition_ids(att)
  if (length(eids) == 0L) {
    openxlsx::writeData(
      wb,
      sht,
      "The overall counts of the steps are missing. Run s1 again.",
      startRow = start
    )
    return(invisible(NULL))
  }
  counts <- lapply(stats::setNames(nm = eids), function(eid) {
    return(.tte_attrition_steps(att, eid))
  })
  blocks <- .overview_step_blocks(lapply(counts, function(g) {
    return(g$step_name)
  }))
  steps <- unique(unlist(lapply(blocks, function(b) return(b$steps))))
  labels <- stats::setNames(.overview_step_labels(steps, att, plan), steps)
  tables <- lapply(blocks, .overview_attrition_counts, counts)
  nobody <- .overview_nobody(counts)
  titles <- c(
    left = "Person-trials left after the step",
    removed = "Person-trials removed by the step"
  )
  row <- start
  for (k in seq_along(blocks)) {
    for (what in names(titles)) {
      title <- titles[[what]]
      if (length(blocks) > 1L) {
        title <- paste0(title, ": ", paste(blocks[[k]]$eids, collapse = ", "))
      }
      row <- .write_overview_attrition_block(
        wb,
        sht,
        title,
        tables[[k]][[what]],
        labels,
        nobody,
        row
      )
    }
  }
  widest <- 2L * max(lengths(lapply(blocks, function(b) return(b$eids))))
  openxlsx::setColWidths(
    wb,
    sht,
    cols = seq_len(2L + widest),
    widths = c(6, 55, rep(13, widest))
  )
  openxlsx::freezePane(wb, sht, firstActiveCol = 3L)
  return(invisible(NULL))
}
