# Table 1 as numbers, from the stored baseline panels.
#
# s3 stores each cell as text, such as "52.88 (4.13)". The readers here are the
# inverse of the `.t1_fmt_*()` functions in R/table1.R, and `tteplan_table1()`
# prints the numbers with those functions again.

# The form of each stored cell, and the columns that take its numbers in order.
.T1_CELLS <- list(
  none = character(0),
  count = "count",
  count_percent = c("count", "percent"),
  percent = "percent",
  mean = "mean",
  mean_sd = c("mean", "sd"),
  median_quartiles = c("median", "q1", "q3"),
  range = c("min", "max")
)
.T1_NUMBERS <- unique(unlist(.T1_CELLS))

#' The form of stored baseline cells
#'
#' @param x Character, the cells.
#' @param level Character, the level of each cell, which names the statistic of
#'   a cell with two numbers.
#' @return Character, names of `.T1_CELLS`. `NA` for an unknown form.
#' @noRd
.t1_cell_form <- function(x, level) {
  n <- "-?[0-9][0-9,]*(\\.[0-9]+)?"
  is <- function(form) return(grepl(paste0("^", form, "$"), x))
  return(data.table::fcase(
    is.na(x) | x == ""                                  , "none"             ,
    is("[0-9][0-9,]*")                                  , "count"            ,
    is(paste0(n, " \\(", n, "%\\)"))                    , "count_percent"    ,
    is(paste0(n, "%"))                                  , "percent"          ,
    is(n)                                               , "mean"             ,
    is(paste0(n, " \\(", n, "\\)"))                     , "mean_sd"          ,
    is(paste0(n, " \\(", n, ", ", n, "\\)"))            , "median_quartiles" ,
    is(paste0(n, ", ", n)) & startsWith(level, "Range") , "range"            ,
    default = NA_character_
  ))
}

# The numbers of a stored cell. A comma belongs to a number if 3 digits follow.
.t1_cell_numbers <- function(x) {
  x <- ifelse(is.na(x), "", x)
  found <- regmatches(
    x,
    gregexpr("-?[0-9]+(,[0-9]{3}(?![0-9]))*(\\.[0-9]+)?", x, perl = TRUE)
  )
  return(lapply(found, function(n) return(gsub(",", "", n, fixed = TRUE))))
}

#' The numbers of one column of stored cells
#' @return A data.table with `cell`, `digits` and the columns `.T1_NUMBERS`.
#' @noRd
.t1_read_cells <- function(x, level) {
  form <- .t1_cell_form(x, level)
  if (anyNA(form)) {
    stop(
      "A baseline cell has an unknown form: ",
      x[which(is.na(form))[1L]],
      ".",
      call. = FALSE
    )
  }
  parts <- .t1_cell_numbers(x)
  out <- data.table::data.table(
    cell = form,
    # A percentage has its own decimals, and a count has none.
    digits = vapply(
      parts,
      function(n) {
        last <- if (length(n)) n[length(n)] else ""
        return(
          if (grepl(".", last, fixed = TRUE)) {
            nchar(sub("^.*\\.", "", last))
          } else {
            0L
          }
        )
      },
      1L
    )
  )
  for (field in .T1_NUMBERS) {
    value <- mapply(
      function(f, n) {
        return(as.numeric(n[match(field, .T1_CELLS[[f]])]))
      },
      form,
      parts,
      USE.NAMES = FALSE
    )
    data.table::set(out, j = field, value = as.numeric(value))
  }
  return(out)
}

#' Print the numbers of long baseline rows with the formatters of s3
#' @noRd
.t1_cell_text <- function(d) {
  return(vapply(
    seq_len(nrow(d)),
    function(i) {
      r <- d[i]
      return(switch(
        r$cell,
        none = "",
        count = .doc_count(r$count),
        count_percent = .t1_fmt_count_pct(
          r$count,
          r$percent,
          FALSE,
          0L,
          r$digits
        ),
        percent = .t1_fmt_count_pct(0, r$percent, TRUE, 0L, r$digits),
        mean = .t1_fmt_mean_sd(r$mean, NA_real_, r$digits),
        mean_sd = .t1_fmt_mean_sd(r$mean, r$sd, r$digits),
        median_quartiles = .t1_fmt_median_q(r, r$digits),
        range = .t1_fmt_range(r, r$digits)
      ))
    },
    ""
  ))
}

#' Get baseline characteristics as numbers
#'
#' The data hold one row per characteristic, level, weighting and arm.
#' The numbers have the decimals of the stored table.
#'
#' @param results The results object that `$export_tables()` wrote to `results.qs2`, or a [TTEPlan].
#' @param enrollment The enrollment id. The default is that of `study$primary_result`.
#' @param weighting `"after"`, `"before"` or both. `"after"` uses the truncated treatment weights.
#' @return A data.table. `column` is the column of the skeleton and `variable` the name in the specification.
#'   `cell` names the numbers of a row: `count`, `percent`, `mean`, `sd`, `median`, `q1`, `q3`, `min` and `max`.
#'   `arm` is `"overall"` or an arm, and `arm_name`, `reference` and `arm_order` describe it.
#'   `smd` compares the arm with the reference arm.
#'   A computed confounder has one row, `"Yes"`, for the persons with the condition.
#'   The last row names the conditions that the rare-condition rule excluded.
#'   For clone-censor-weight, the table compares the persons who start treatment with the comparators, and the last row says why.
#' @family tte_exhibits
#' @seealso [tteplan_table1()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_table1(tteplan_table1_data(results, weighting = c("before", "after")))
#' }
#' @export
tteplan_table1_data <- function(
  results,
  enrollment = NULL,
  weighting = "after"
) {
  weighting <- match.arg(weighting, c("before", "after"), several.ok = TRUE)
  results <- .exhibit_results(results)
  eid <- as.character(.exhibit_primary(results, "enrollment", enrollment))
  .exhibit_comparison_labels(results, eid)
  plan <- .exhibit_plan(results)
  arms <- .exhibit_groups(results, eid)
  panels <- lapply(weighting, function(w) {
    rows <- .exhibit_panel(plan, eid, w, length(weighting) > 1L)
    return(cbind(weighting = w, .table1_long(rows, arms, results$spec)))
  })
  out <- .table1_drop_empty(data.table::rbindlist(panels))
  note <- c(
    .table1_note(plan),
    .tte_ccw_table1_note(results$spec, eid)
  )
  note <- if (length(note) > 0L) paste(note, collapse = " ")
  out <- rbind(out, .table1_note_rows(out, note))
  data.table::set(out, j = "enrollment_id", value = eid)
  data.table::setcolorder(out, "enrollment_id")
  return(out[])
}

#' One stored baseline panel, without the excluded rare conditions
#'
#' The panel before weighting has the variant "supplementary" only, so a table
#' with both panels reads that variant for both.
#' @noRd
.exhibit_panel <- function(plan, eid, weighting, both) {
  stored <- c(before = "none", after = "ipw_trunc")[[weighting]]
  b <- .tte_sparse_drop_baseline_rows(plan$get_baselines(), plan)
  b <- b[which(
    b$enrollment_id == eid & b$imputation == "imputed" & b$weighting == stored
  )]
  # `which()` is outside `[`, where a name can be a column of the table.
  kind <- if (both || !"main" %in% b$variant) "supplementary" else "main"
  at <- which(b$variant == kind)
  b <- b[at]
  if (nrow(b) == 0L) {
    stop(
      "No baseline panel ",
      weighting,
      " weighting of enrollment ",
      eid,
      ". Run s3 again.",
      call. = FALSE
    )
  }
  return(b)
}

.table1_long <- function(b, arms, spec) {
  stem <- sub(" \\(.*$", "", as.character(b$variable))
  level <- as.character(b$level)
  computed <- names(.tte_condition_names(spec))
  # The column is FALSE for a person with the condition.
  yes <- stem %in% computed & level == "FALSE"
  no_case <- setdiff(stem[stem %in% computed], stem[yes])
  if (length(no_case)) {
    stop(
      "The baseline panel has no row for the persons with ",
      paste(no_case, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  keep <- !(stem %in% computed & level == "TRUE")
  name <- .table1_names(spec, unique(stem))
  level[yes] <- "Yes"
  absent <- setdiff(arms$arm, names(b))
  if (length(absent)) {
    stop(
      "The baseline panel has no column for arm ",
      paste(absent, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  groups <- rbind(
    data.table::data.table(
      arm = "overall",
      arm_name = "Overall",
      reference = FALSE,
      arm_order = 0L
    ),
    arms[, -"enrollment_id"]
  )
  base <- data.table::data.table(
    row = seq_along(stem),
    column = stem,
    variable = unname(name[stem]),
    level = level
  )
  long <- lapply(seq_len(nrow(groups)), function(i) {
    arm <- groups$arm[i]
    return(cbind(
      base,
      groups[rep(i, nrow(base))],
      .t1_read_cells(as.character(b[[arm]]), level),
      smd = .table1_smd(b, groups, i)
    )[keep])
  })
  long <- data.table::rbindlist(long)
  long[which(long$cell == "mean_sd" & long$level == ""), "level"] <- "Mean (SD)"
  return(long[order(long$row, long$arm_order)])
}

# The stored difference of two arms belongs to the arm that is not the
# reference. A panel with more arms has one column `smd_<arm>` per contrast.
.table1_smd <- function(b, groups, i) {
  if (groups$arm[i] == "overall" || groups$reference[i]) {
    return(rep(NA_real_, nrow(b)))
  }
  own <- b[[paste0("smd_", groups$arm[i])]]
  if (is.null(own) && nrow(groups) == 3L) {
    own <- b$smd_numeric
  }
  return(as.numeric(own %||% rep(NA_real_, nrow(b))))
}

.table1_names <- function(spec, stems) {
  names_of <- c(
    N = "N",
    "Sum of weights" = "Sum of weights",
    .tte_sparse_author_names(spec)
  )
  condition <- .tte_condition_names(spec)
  names_of[names(condition)] <- condition
  unknown <- setdiff(stems, names(names_of))
  if (length(unknown)) {
    stop(
      "No confounder of the specification has the baseline column ",
      paste(unknown, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  return(names_of)
}

# The supplementary panels have a row for missing values, and the panel without
# weights has no sum of weights. Such a row goes if it is empty in all panels.
.table1_drop_empty <- function(d) {
  shown <- (is.na(d$count) | d$count == 0) &
    (is.na(d$percent) | d$percent == 0)
  empty <- (d$level == "Missing" & shown) |
    (d$column == "Sum of weights" & d$cell == "none")
  key <- paste(d$column, d$level)
  gone <- vapply(split(empty, key), all, NA)
  d <- d[!key %in% names(gone)[gone]]
  return(d)
}

# The note as the last row of each panel.
.table1_note_rows <- function(d, note) {
  if (is.null(note)) {
    return(NULL)
  }
  last <- data.table::copy(d[!duplicated(d$weighting)])
  last$variable <- note
  last$column <- ""
  last$level <- ""
  last$cell <- "none"
  last$row <- max(d$row) + 1L
  for (j in c(.T1_NUMBERS, "smd")) {
    data.table::set(last, j = j, value = rep(NA_real_, nrow(last)))
  }
  return(last)
}

.table1_note <- function(plan) {
  report <- .tte_sparse_report(plan)
  if (is.null(report) || !length(report$excluded)) {
    return(NULL)
  }
  return(paste0(
    "Not shown: ",
    paste(report$excluded, collapse = ", "),
    ". Fewer than ",
    .doc_count(report$min_n),
    " persons had each of them in the smallest arm at baseline."
  ))
}

#' The wide text cells of long Table 1 rows
#'
#' @param d The rows of `tteplan_table1_data()`.
#' @param labels Arm labels, named by arm, or `NULL`.
#' @param level_labels,variable_labels See `tteplan_table1()`.
#' @return A data.table for display.
#' @noRd
.table1_wide <- function(d, labels, level_labels, variable_labels) {
  d <- data.table::copy(data.table::as.data.table(d))
  arms <- .exhibit_arms_of(d)
  labels <- .exhibit_labels(
    labels %||% stats::setNames(arms$arm_name, arms$arm),
    arms$arm
  )
  data.table::set(d, j = "text", value = .t1_cell_text(d))
  # Two stored levels MAY have one label, so the panels match on the stored one.
  data.table::set(d, j = "stored_level", value = d$level)
  for (v in intersect(names(level_labels), d$column)) {
    at <- which(d$column == v & d$level %in% names(level_labels[[v]]))
    new <- unlist(level_labels[[v]])[d$level[at]]
    data.table::set(d, at, "level", unname(new))
  }
  for (v in intersect(names(variable_labels), d$column)) {
    at <- which(d$column == v)
    data.table::set(d, at, "variable", as.character(variable_labels[[v]]))
  }
  panels <- lapply(unique(d$weighting), function(w) {
    return(.table1_panel(d[which(d$weighting == w)], arms, labels))
  })
  names(panels) <- unique(d$weighting)
  text <- lapply(panels, .table1_text, arms = arms, labels = labels)
  if (length(panels) == 1L) {
    return(text[[1L]])
  }
  return(.table1_beside(panels, text))
}

#' One panel of long rows as the wide rows that `.table1_format()` reads
#' @noRd
.table1_panel <- function(d, arms, labels) {
  rows <- d[!duplicated(d$row)]
  columns <- c(
    "row",
    "column",
    "variable",
    "level",
    "stored_level",
    "weighting"
  )
  out <- rows[, columns, with = FALSE]
  for (arm in c("overall", names(labels))) {
    at <- which(d$arm == arm)
    own <- d[at]
    i <- match(rows$row, own$row)
    data.table::set(out, j = arm, value = own$text[i])
    data.table::set(out, j = paste0("smd_", arm), value = own$smd[i])
  }
  other <- arms$arm[!arms$reference]
  if (length(other) == 1L) {
    data.table::set(
      out,
      j = "smd_numeric",
      value = out[[paste0("smd_", other)]]
    )
    data.table::set(out, j = "smd_stored", value = TRUE)
  }
  return(out)
}

# Several contrasts have one column of standardized mean differences each.
.table1_text <- function(panel, arms, labels) {
  out <- .table1_format(panel, labels)
  other <- arms$arm[!arms$reference]
  if (length(other) > 1L) {
    for (arm in other) {
      data.table::set(
        out,
        j = paste0("SMD, ", labels[[arm]]),
        value = vapply(panel[[paste0("smd_", arm)]], .t1_fmt_smd, "")
      )
    }
  }
  return(out)
}

# The panels before and after weighting, side by side, without the column for
# all persons. Both panels have one variant, so they have the same rows, except
# a row that `.table1_drop_empty()` cannot see in one panel alone.
.table1_beside <- function(panels, text) {
  key <- function(p) return(paste(p$column, p$stored_level, p$variable))
  keys <- lapply(panels, key)
  first <- keys[[1L]]
  if (!all(vapply(keys, setequal, NA, first))) {
    stop(
      "The baseline panels before and after weighting have other rows.",
      call. = FALSE
    )
  }
  out <- text[[1L]][, c("Variable", "Level"), with = FALSE]
  for (w in names(panels)) {
    i <- match(first, keys[[w]])
    for (column in setdiff(
      names(text[[w]]),
      c("Variable", "Level", "Overall")
    )) {
      data.table::set(
        out,
        j = paste0(column, ", ", w, " weighting"),
        value = text[[w]][[column]][i]
      )
    }
  }
  return(out[])
}
