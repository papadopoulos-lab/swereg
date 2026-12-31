# The flow of persons and person-trials as an exhibit: the counts as long rows,
# and the diagram as a grob.

#' Get the flow of persons and person-trials
#'
#' The data hold one row per step and arm, from the first count to the analysis dataset.
#' The counts and labels are those of the CONSORT diagram that `$export_tables()` draws.
#'
#' @param results The results object that `$export_tables()` wrote to `results.qs2`, or a [TTEPlan].
#' @param enrollment The enrollment id. The default is that of `study$primary_result`.
#' @return A data.table. `step`, `kind`, `label` and `detail` describe the step, and `inclusion` marks an inclusion criterion.
#'   `n_persons` and `n_person_trials` count what remains after the step, and `change_persons` and `change_person_trials` what it removed.
#'   `arm`, `arm_name`, `reference` and `arm_order` describe the arm.
#'   `n_arm` and `change_arm` count its person-trials.
#'   For clone-censor-weight, the rows up to enrollment have the persons who start and the comparators.
#'   The rows after it have the arms, with the kind `arm` for the first and last counts and `leaving` for each reason to leave.
#'   A person who starts has a clone in each arm with a minimum, so those arms MUST NOT be added.
#' @family tte_exhibits
#' @seealso [tteplan_flow_plot()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_flow_plot(tteplan_flow_data(results))
#' }
#' @export
tteplan_flow_data <- function(results, enrollment = NULL) {
  results <- .exhibit_results(results)
  eid <- as.character(.exhibit_primary(results, "enrollment", enrollment))
  name <- .exhibit_comparison_labels(results, eid)
  arms <- .exhibit_groups(results, eid)
  plan <- .exhibit_plan(results)
  flow <- if (setequal(arms$arm, c("intervention", "comparator"))) {
    .plan_cohort_flow(plan, eid)
  } else {
    .exhibit_flow_arms(results, eid, arms$arm)
  }
  if (is.null(flow)) {
    stop(
      "The attrition of enrollment ",
      eid,
      " lacks the overall count of a step. Run s1 again.",
      call. = FALSE
    )
  }
  labels <- .build_criterion_label_lookup(plan, eid, flow$step)
  label <- unname(labels[flow$step])
  label[is.na(label)] <- flow$step[is.na(label)]
  # The window is the second line of a label: "name\\n(window)".
  at <- regexpr("\\n(", label, fixed = TRUE)
  detail <- ifelse(at > 0L, substring(label, at + 3L, nchar(label) - 1L), "")
  label <- ifelse(at > 0L, substr(label, 1L, at - 1L), label)
  steps <- data.table::data.table(
    enrollment_id = eid,
    enrollment_name = unname(name),
    period_width = results$design$period_width,
    step_order = as.numeric(seq_len(nrow(flow))),
    step = flow$step,
    kind = flow$kind,
    label = label,
    detail = detail,
    inclusion = flow$step %in%
      .tte_inclusion_step_names(
        results$spec,
        .criterion_find_enrollment(results$spec, eid)
      ),
    n_persons = flow$n_persons,
    n_person_trials = flow$n_person_trials,
    change_persons = flow$change_persons,
    change_person_trials = flow$change_person_trials,
    change_kind = flow$change_kind
  )
  k <- rep(seq_len(nrow(steps)), each = nrow(arms))
  long <- cbind(
    steps[k],
    arms[rep(seq_len(nrow(arms)), nrow(steps)), -"enrollment_id"]
  )
  cell <- function(prefix) {
    columns <- as.matrix(flow[, paste0(prefix, arms$arm), with = FALSE])
    return(as.numeric(t(columns)))
  }
  data.table::set(long, j = "n_arm", value = cell("n_"))
  data.table::set(long, j = "change_arm", value = cell("change_"))
  after <- .tte_ccw_flow_rows(results$leaving, results$spec, eid)
  if (!is.null(after)) {
    long <- rbind(long, after, fill = TRUE)
  }
  return(long[])
}

#' The cohort flow of an enrollment with other arms than two
#'
#' The tables hold one column per arm: `n_arm_<arm>` in the attrition,
#' `n_<arm>_enrolled` in the comparator draw and `n_baseline_<arm>` in the
#' baselines. A table without the columns adds no step.
#'
#' @param results The list of `.exhibit_results()`.
#' @param eid Character(1), the enrollment id.
#' @param arms Character, the arms.
#' @return The flow in the form of `.build_cohort_flow()`, or `NULL`.
#' @noRd
.exhibit_flow_arms <- function(results, eid, arms) {
  att <- results$attrition
  att <- att[which(att$enrollment_id == eid)]
  columns <- paste0("n_arm_", arms)
  absent <- setdiff(columns, names(att))
  if (length(absent)) {
    stop(
      "The attrition has no column ",
      paste(absent, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  overall <- att[which(is.na(att$enrollment_period_id))]
  if (!nrow(overall) || !setequal(overall$step_name, att$step_name)) {
    return(NULL)
  }
  overall <- overall[order(overall$step_order)]
  counts <- function(d, columns) {
    d <- lapply(d[, columns, with = FALSE], as.numeric)
    return(data.table::as.data.table(stats::setNames(d, paste0("n_", arms))))
  }
  flow <- cbind(
    data.table::data.table(
      step = as.character(overall$step_name),
      kind = c("start", rep("exclusion", nrow(overall) - 1L)),
      n_persons = as.numeric(overall$n_persons),
      n_person_trials = as.numeric(overall$n_person_trials)
    ),
    counts(overall, columns)
  )
  later <- function(d, columns, step, kind) {
    d <- d[which(d$enrollment_id == eid)]
    if (!nrow(d) || !all(columns %in% names(d))) {
      return(NULL)
    }
    n <- d[, lapply(.SD, sum, na.rm = TRUE), .SDcols = columns]
    return(cbind(
      data.table::data.table(
        step = step,
        kind = kind,
        n_persons = NA_real_,
        n_person_trials = sum(unlist(n))
      ),
      counts(n, columns)
    ))
  }
  flow <- data.table::rbindlist(list(
    flow,
    later(
      results$matching %||% data.table::data.table(enrollment_id = ""),
      paste0("n_", arms, "_enrolled"),
      "enrolled_after_comparator_draw",
      "selection"
    ),
    later(
      # The baselines repeat the counts on every row.
      utils::head(
        results$baselines[which(results$baselines$enrollment_id == eid)],
        1L
      ),
      paste0("n_baseline_", arms),
      "analysis_dataset",
      "analysis"
    )
  ))
  return(.flow_add_changes(flow, itt_known = FALSE, arms = arms))
}

#' Draw the flow of persons and person-trials as a grob
#'
#' The function draws [tteplan_flow_diagram()] as an image, because `writeit::figure()` accepts no DiagrammeR graph.
#' It needs the packages DiagrammeR, DiagrammeRsvg and rsvg.
#' The text is made to have 7 points or more in an image 7 inches wide.
#' Declare the figure with the proportions of `figure_size`, because another height makes the text smaller.
#'
#' @param data The data of [tteplan_flow_data()], with any number of arms.
#'   Rows of the kind `leaving` give the clones that left each arm for one reason, in `n_arm`.
#' @param label_width The characters in a line of the box with the exclusions.
#'   A larger value makes the diagram wider, and its text smaller on the page.
#' @param pixels The width of the image.
#' @return A grob. Its attribute `figure_size` holds the width of 7 inches and the height that belongs to it.
#' @family tte_exhibits
#' @seealso [tteplan_flow_data()], `vignette("tte-exhibits")`.
#' @examples
#' arms <- data.frame(
#'   arm = c("a", "b", "c"), arm_name = c("First", "Second", "Control"),
#'   reference = c(FALSE, FALSE, TRUE), arm_order = 1:3
#' )
#' steps <- data.frame(
#'   step = c("start", "age"), step_order = 1:2, kind = c("start", "exclusion"),
#'   label = c("Before exclusions", "Outside of age range"),
#'   detail = c("", "45 - 60 years"), inclusion = c(FALSE, TRUE),
#'   n_persons = c(600000, 500000), n_person_trials = c(900000, 750000),
#'   change_persons = c(NA, 100000), change_person_trials = c(NA, 150000)
#' )
#' d <- merge(steps, arms)
#' d$n_arm <- d$n_person_trials / 3
#' d$change_arm <- d$change_person_trials / 3
#' if (all(vapply(
#'   c("DiagrammeR", "DiagrammeRsvg", "rsvg"), requireNamespace, NA,
#'   quietly = TRUE
#' ))) {
#'   g <- tteplan_flow_plot(d)
#' }
#' @export
tteplan_flow_plot <- function(data, label_width = 76, pixels = 3000) {
  .require_consort_stack()
  graph <- DiagrammeR::grViz(.flow_long_dot(data, label_width))
  image <- rsvg::rsvg_nativeraster(.consort_svg(graph), width = pixels)
  out <- grid::rasterGrob(image)
  attr(out, "figure_size") <- c(
    width = 7,
    height = 7 * nrow(image) / ncol(image)
  )
  return(out)
}

.flow_step_text <- function(d, separator) {
  return(ifelse(
    nzchar(d$detail),
    paste0(d$label, separator, "(", d$detail, ")"),
    d$label
  ))
}

#' The DOT graph of long flow rows
#'
#' The graph is the one that the CONSORT files of `$export_tables()` show.
#'
#' @param data The rows of `tteplan_flow_data()`.
#' @param label_width As in `tteplan_flow_plot()`.
#' @return Character(1).
#' @noRd
.flow_long_dot <- function(data, label_width = .CONSORT_LABEL_WIDTH) {
  d <- data.table::as.data.table(data)
  own <- .flow_is_arm_table(d)
  arm_rows <- d[which(own)]
  d <- d[which(!own)]
  arms <- .exhibit_arm_labels(d)
  d <- d[order(d$step_order)]
  key <- paste(d$step_order, d$step)
  steps <- d[!duplicated(key)]
  for (arm in names(arms)) {
    at <- which(d$arm == arm)
    own <- d[at]
    i <- match(key[!duplicated(key)], key[at])
    data.table::set(steps, j = paste0("n_", arm), value = own$n_arm[i])
    data.table::set(
      steps,
      j = paste0("change_", arm),
      value = own$change_arm[i]
    )
  }
  return(.build_consort_dot(
    steps,
    eid = as.character(steps[["enrollment_id"]][1L] %||% "flow"),
    label = NULL,
    arms = arms,
    criterion_labels = stats::setNames(
      .flow_step_text(steps, "\\n"),
      steps$step
    ),
    inclusion_steps = steps$step[steps$inclusion],
    period_width = steps[["period_width"]][1L],
    label_width = label_width,
    arm_rows = arm_rows
  ))
}

#' The side box with the clones that left each arm, by reason
#' @noRd
.consort_dot_leaving <- function(rows, arms, prev_node, box_width) {
  text <- vapply(
    seq_len(nrow(rows)),
    function(i) {
      return(paste0(
        "- ",
        .consort_esc(rows$label[i]),
        " (",
        paste(.flow_arm_text(rows[i], arms), collapse = ", "),
        ")"
      ))
    },
    ""
  )
  return(c(
    sprintf(
      "  leaving [label = 'Left the assigned strategy:\\l%s\\l', style = 'filled,dashed', fillcolor = '#FFF4E0', width = %.1f];",
      paste(text, collapse = "\\l"),
      box_width * 1.4
    ),
    "  leave_split [shape = point, width = 0.01, label = ''];",
    sprintf("  %s -> leave_split [arrowhead = none];", prev_node),
    "  leave_split -> leaving [constraint = false];",
    "  {rank = same; leave_split; leaving}"
  ))
}
