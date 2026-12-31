# The red box of the CONSORT diagram: the steps that remove person-trials.

# The characters in a line of the red box. The text has 10 points, and most
# diagrams are then less than 10 inches wide. So the text keeps 7 points when
# the diagram is 7 inches wide on a page.
.CONSORT_LABEL_WIDTH <- 76L

#' The label of the red "Excluded" box, grouped as CONSORT 2010 groups it.
#'
#' CONSORT 2010 sorts the people who did not enter the cohort into three
#' groups. This builds one heading per non-empty group, and puts each criterion
#' under its own heading. Each label names what the removed person-trials had,
#' or the inclusion criterion that they did not meet. The conditions of the
#' rare-condition rule have their own heading, which states the rule once.
#'
#' Every line counts person-trials. The first line also gives the persons
#' excluded entirely. The tables give them for each step.
#'
#' A step is "other" when the pipeline drops it for a reason the protocol does
#' not state: the treatment-validity drop, and the time-zero steps. Otherwise a
#' step is an inclusion criterion when `inclusion_steps` names it, and an
#' exclusion criterion when it does not.
#'
#' `landmark_candidates` gets no bullet at all. It is the base count of the
#' time-zero qualification cascade, and it excludes nobody.
#'
#' THE GROUP NEVER COMES FROM THE COLUMN-NAME PREFIX. A `no_prior_value` rule
#' builds an `eligible_no_` column from either an inclusion block or an
#' exclusion block, so the prefix cannot tell the two apart. Only the spec can.
#'
#' @param elig The `start` and `exclusion` rows of the flow, in pipeline order.
#'   Row 1 is the starting cohort and carries no bullet.
#' @param labels_inline A function from one step name to its one-line label.
#' @param inclusion_steps The eligibility columns the spec's inclusion blocks
#'   build, from `.tte_inclusion_step_names()`.
#' @param fmt The number formatter of the calling renderer.
#' @param width The characters in a line. A longer line continues below, with
#'   an indent.
#' @return One Graphviz label string. `\l` separates the lines, because `\l`
#'   is a left-justified newline and left-aligns every line.
#' @noRd
.consort_excluded_label <- function(
  elig,
  labels_inline,
  inclusion_steps,
  fmt,
  width = .CONSORT_LABEL_WIDTH
) {
  rows <- elig[-1L]
  # The mask of `landmark_candidates` in `.tte_qualify_candidates()` is
  # `rep(TRUE, nrow(candidates))`, so the step excludes nobody and is not a
  # reason. Drop it before the grouping runs, so each heading total stays the
  # sum of the bullets under it.
  rows <- rows[!as.character(rows$step) %in% "landmark_candidates"]
  step <- as.character(rows$step)
  group <- data.table::fcase(
    step == "eligible_valid_treatment" | grepl("^landmark_", step) , "other"     ,
    step %in% inclusion_steps                                      , "inclusion" ,
    default = "exclusion"
  )
  headings <- c(
    inclusion = "Not meeting inclusion criteria",
    exclusion = "Meeting exclusion criteria",
    other = "Other reasons"
  )

  rare <- .consort_rare_heading(vapply(step, labels_inline, ""))
  group[!is.na(rare)] <- "rare"
  headings <- append(
    headings,
    c(rare = stats::na.omit(rare)[1L] %||% ""),
    after = 2L
  )
  count <- function(text, n) {
    return(paste0(text, " (n = ", fmt(n), ")"))
  }

  lines <- sprintf(
    "Excluded (n = %s):",
    .consort_drop_counts(
      elig$n_persons[1L] - elig$n_persons[nrow(elig)],
      elig$n_person_trials[1L] - elig$n_person_trials[nrow(elig)],
      fmt
    )
  )
  for (g in names(headings)) {
    hit <- which(group == g)
    if (length(hit) == 0L) {
      next
    }
    total <- sum(rows$change_person_trials[hit])
    lines <- c(lines, paste0(count(headings[[g]], total), ":"))
    for (j in hit) {
      name <- sub(.CONSORT_RARE, "", labels_inline(step[j]))
      lines <- c(
        lines,
        paste("-", count(name, rows$change_person_trials[j]))
      )
    }
  }
  lines <- vapply(lines, .consort_wrap_line, "", width = width)
  return(paste0(paste(lines, collapse = "\\l"), "\\l"))
}


# The remark that `.tte_sparse_consort_labels()` adds to each condition.
.CONSORT_RARE <- " \\(rare-condition rule: (.*)\\)$"

# The rule of each label, as the heading of its group. `NA` for a label of no
# rare condition.
.consort_rare_heading <- function(labels) {
  rule <- sub(paste0("^.*", .CONSORT_RARE), "\\1", labels)
  return(ifelse(
    grepl(.CONSORT_RARE, labels),
    paste0("Rare conditions, ", rule),
    NA_character_
  ))
}

# One line of the box on as many lines as `width` characters need. A later line
# has an indent, and a count stays whole.
.consort_wrap_line <- function(line, width) {
  line <- gsub("(n = ", "(n\u00a0=\u00a0", line, fixed = TRUE)
  parts <- strwrap(line, width)
  parts <- gsub("(n\u00a0=\u00a0", "(n = ", parts, fixed = TRUE)
  return(paste(parts, collapse = "\\l&#160;&#160;&#160;&#160;"))
}


#' The counts of the first line of the CONSORT side box
#'
#' A step removes person-trials. It removes a person only when it removes her
#' last person-trial, so the person count is the number of persons the step
#' excluded entirely. The person-trials come first, because they are what the
#' step removes. A person count that is missing gives no person clause.
#'
#' @param n_persons Numeric(1), the persons the step excluded entirely.
#' @param n_person_trials Numeric(1), the person-trials the step removed.
#' @param fmt The number formatter of the calling renderer.
#' @return A character(1), for example
#'   `"48,122,520 person-trials; 1 person excluded entirely"`.
#' @noRd
.consort_drop_counts <- function(n_persons, n_person_trials, fmt) {
  pt <- paste(
    fmt(n_person_trials),
    if (isTRUE(n_person_trials == 1)) "person-trial" else "person-trials"
  )
  if (is.na(n_persons)) {
    return(pt)
  }
  return(paste0(
    pt,
    "; ",
    fmt(n_persons),
    if (isTRUE(n_persons == 1)) " person" else " persons",
    " excluded entirely"
  ))
}
