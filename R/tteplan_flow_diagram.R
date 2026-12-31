#' Draw the flow of persons and person-trials
#'
#' The diagram shows stored counts after each step.
#' The overall person count is separate because a person can enter several arms or periods.
#'
#' @param data One row per step in display order, with `step`, `n_persons` and `n_person_trials`.
#'   For arm A, supply person-trials in `n_A` and optional distinct persons in `persons_A`.
#'   Use the same prefixes for the other arms.
#'   The steps `analysis_dataset_itt` and `analysis_dataset` use the plan labels for intention-to-treat and per-protocol analysis.
#'   The rows of [tteplan_flow_data()] also work, and they need no `labels`.
#' @param labels A character vector of labels named by arm, in display order.
#'   The plan supplies a list with `arms` and its study labels for the detailed CONSORT diagram.
#' @return A DiagrammeR graph, or `NULL` for an empty flow.
#' @family tte_plan
#' @seealso [TTEPlan], `vignette("tte-workflow")`.
#' @examples
#' if (requireNamespace("DiagrammeR", quietly = TRUE)) {
#'   arms <- c(C = "Control", A = "First", B = "Second")
#'   d <- data.frame(
#'     step = c("Eligible", "Enrolled"),
#'     n_persons = c(55, 44), n_person_trials = c(90, 60),
#'     n_C = c(50, 20), n_A = 20, n_B = 20
#'   )
#'   g <- tteplan_flow_diagram(d, arms)
#' }
#'
#' # Eligible and excluded person-trials form an exhaustive partition.
#' home <- tempfile()
#' dir.create(home)
#' code <- file.path(home, "blocks.R")
#' writeLines(c(
#'   "blocks <- list(flow = writeit::block(",
#'   "  fn = function(x) return(flow_counts(x)), format = 'flow',",
#'   "  parts = list(n = 'n', total = 'total', part = 'step',",
#'   "               levels = c('Eligible', 'Excluded'))))"
#' ), code)
#' analysis <- file.path(home, "analysis.R")
#' writeLines("flow_counts <- function(x) return(x$flow)", analysis)
#' counts <- data.frame(step = c("Eligible", "Excluded"), n = c(7, 3), total = 10)
#' results <- file.path(home, "input.qs2")
#' writeit::write_results(
#'   list(flow = counts), results, "v001",
#'   c(analysis.R = unname(tools::md5sum(analysis)))
#' )
#' writeit::make_blocks(results, code, file.path(home, "blocks.qs2"), home)
#' @export
tteplan_flow_diagram <- function(data, labels = NULL) {
  if (is.null(data) || !nrow(data)) {
    return(NULL)
  }
  flow <- data.table::as.data.table(data)
  if (is.null(labels)) {
    dot <- .flow_long_dot(flow)
  } else if (is.list(labels)) {
    arms <- .exhibit_labels(labels$arms, c("intervention", "comparator"))
    dot <- .build_consort_dot(
      flow = flow,
      eid = labels$eid,
      label = labels$title,
      intervention_label = arms[["intervention"]],
      comparator_label = arms[["comparator"]],
      criterion_labels = labels$criteria,
      inclusion_steps = labels$inclusion_steps,
      period_width = labels$period_width,
      arm_rows = labels$arm_rows
    )
  } else {
    fields <- setdiff(
      grep("^n_", names(flow), value = TRUE),
      c("n_persons", "n_person_trials")
    )
    arms <- .exhibit_labels(labels, sub("^n_", "", fields))
    dot <- .flow_steps_dot(flow, arms)
  }
  return(DiagrammeR::grViz(dot))
}

.FLOW_ANALYSIS_LABELS <- c(
  analysis_dataset_itt = "Analysis dataset (intention-to-treat)",
  analysis_dataset = "Analysis dataset (per-protocol)"
)

.flow_steps_dot <- function(flow, arms) {
  graph <- .consort_dot_head("flow", 3.6, NULL)
  for (i in seq_len(nrow(flow))) {
    step <- flow[i]
    text <- c(
      .consort_display_crit(as.character(step$step), .FLOW_ANALYSIS_LABELS),
      .flow_count(step$n_persons, "persons"),
      .flow_count(step$n_person_trials, "person-trials"),
      .flow_arm_text(step, arms)
    )
    graph <- c(
      graph,
      sprintf("  n%d [label = '%s'];", i, paste(text, collapse = "\\n"))
    )
    if (i > 1L) {
      graph <- c(graph, sprintf("  n%d -> n%d;", i - 1L, i))
    }
  }
  return(paste(c(graph, "}"), collapse = "\n"))
}

.flow_count <- function(n, unit) {
  if (!length(n) || is.na(n)) {
    return(NULL)
  }
  return(paste(.consort_fmt(n), unit))
}

.flow_arm_text <- function(step, arms, prefix = "n_") {
  return(vapply(
    names(arms),
    function(arm) {
      counts <- c(
        .flow_count(step[[paste0("persons_", arm)]], "persons"),
        .flow_count(step[[paste0(prefix, arm)]], "person-trials")
      )
      return(paste0(
        .consort_esc(arms[[arm]]),
        ": ",
        paste(counts, collapse = ", ")
      ))
    },
    character(1)
  ))
}
