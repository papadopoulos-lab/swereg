# The timeline is schematic. The lengths above the axis are in calendar weeks.
.diagram <- function(extra = 0) {
  q <- ggplot2::ggplot()
  q <- q +
    ggplot2::theme_void() +
    ggplot2::coord_cartesian(
      xlim = c(0, 100),
      ylim = c(-extra, 100),
      expand = FALSE
    )
  return(q)
}

.diagram_label <- function(
  x,
  y,
  label,
  bold = FALSE,
  colour = "#192C3D",
  size = 3.45,
  hjust = 0
) {
  return(ggplot2::annotate(
    "text",
    x = x,
    y = y,
    label = label,
    size = size,
    hjust = hjust,
    fontface = if (bold) "bold" else "plain",
    colour = colour,
    lineheight = 1.06
  ))
}

.diagram_line <- function(
  x,
  y,
  to,
  end = y,
  colour = "#B8C6CB",
  width = 0.35,
  arrow = NULL
) {
  return(ggplot2::geom_segment(
    data = data.frame(x, y, to, end),
    ggplot2::aes(x = x, xend = to, y = y, yend = end),
    colour = colour,
    linewidth = width,
    arrow = arrow
  ))
}

.timeline_weeks <- function(n) {
  return(paste(
    paste(n, collapse = ", "),
    if (length(n) == 1L && n == 1) "week" else "weeks"
  ))
}

# The person-level exclusion can see later weeks. It is not a look-back.
.timeline_windows <- function(entries) {
  return(unique(unlist(lapply(entries, function(e) {
    impl <- e$implementation
    w <- .osf_window_value(impl)
    if (identical(w, "lifetime_before_baseline")) {
      return(Inf)
    }
    if (is.numeric(w)) {
      return(impl[["window_weeks"]] %||% w)
    }
    return(NULL)
  }))))
}

.timeline_facts <- function(spec, e) {
  years <- spec$inclusion_criteria$isoyears
  for (a in e$additional_inclusion) {
    if (identical(.tte_entry_type(a), "isoyear_range")) {
      years <- c(a$min, a$max)
    }
  }
  criteria <- c(
    spec$inclusion_criteria$criteria,
    spec$exclusion_criteria,
    e$additional_inclusion,
    e$additional_exclusion
  )
  washouts <- .tte_washouts(spec, e)
  other <- Filter(
    function(a) return(!isTRUE(.tte_entry_type(a) %in% .TTE_WASHOUT_TYPES)),
    criteria
  )
  conf <- Filter(
    function(a) return(isTRUE(a$implementation$computed)),
    spec$confounders
  )
  fu <- Filter(
    function(f) return(.tte_follow_up_applies(f, e$id)),
    spec$follow_up
  )
  return(list(
    years = unique(unlist(years)),
    windows = list(
      Washout = unique(vapply(
        washouts,
        function(w) return(w$impl$window_weeks),
        numeric(1)
      )),
      Criteria = .timeline_windows(other),
      Confounders = .timeline_windows(conf)
    ),
    horizons = sort(unique(vapply(
      fu,
      function(f) return(f$weeks),
      numeric(1)
    ))),
    tolerance = c(
      e$intervention_tolerance_weeks %||% 0,
      e$comparator_tolerance_weeks %||% 0
    ),
    # `NULL` for the sequential design.
    arms = .tte_ccw_arms(spec, e$id)
  ))
}

.timeline_history <- function(windows) {
  keys <- names(windows)[lengths(windows) > 0L]
  if (!length(keys)) {
    return("None specified")
  }
  return(paste(
    vapply(
      keys,
      function(k) {
        w <- windows[[k]]
        text <- c(
          if (any(is.finite(w))) .timeline_weeks(sort(w[is.finite(w)])),
          if (any(is.infinite(w))) "all prior weeks"
        )
        return(paste(k, paste(text, collapse = " and ")))
      },
      character(1)
    ),
    collapse = "   /   "
  ))
}

# What the timeline of clone-censor-weight says on its arms.
.timeline_ccw_notes <- function(arms) {
  own <- arms[!arms$reference]
  names <- mapply(.doc_ccw_arm_name, own$arm_name, own$min_weeks)
  return(c(
    Arms = paste0(
      "A person who starts counts in each of: ",
      .osf_and(unname(names)),
      "."
    ),
    `Leaves an arm` = paste(
      "The first week off treatment, before the minimum duration of the arm.",
      "A comparator: the first week off the comparator strategy."
    )
  ))
}

#' The timeline for one or more comparisons with the same timing
#'
#' @param spec A parsed study specification.
#' @param comparisons Positions in the enrollment list.
#' @return A ggplot. The enrollment period ends where follow-up starts.
#' @noRd
.tte_timeline <- function(spec, comparisons = 1L) {
  d <- .timeline_facts(spec, spec$enrollments[[comparisons[1L]]])
  numbers <- .osf_comparison_numbers(spec)[comparisons]
  scope <- if (length(comparisons) == length(spec$enrollments)) {
    if (length(comparisons) == 1L) "Study timeline" else "All comparisons"
  } else {
    paste(
      if (length(comparisons) == 1L) "Comparison" else "Comparisons",
      paste(numbers, collapse = ", ")
    )
  }
  years <- if (length(d$years)) {
    paste(
      if (length(d$years) == 1L) "ISO year of entry" else "ISO years of entry",
      paste(d$years, collapse = " to ")
    )
  } else {
    "No ISO year restriction"
  }
  prior <- unlist(d$windows)
  history <- .timeline_history(d$windows)
  horizons <- .timeline_weeks(d$horizons)
  end <- paste(
    "Outcome,",
    if (!is.null(spec$death_var)) "death,",
    "loss to follow-up, study end or horizon"
  )
  note <- c(
    history,
    "At least one eligible week on either strategy.",
    "Any eligible week on the intervention assigns that arm. Otherwise assign the comparator.",
    "Observed at the start of follow-up week 1. No study outcome during enrollment.",
    end,
    sprintf("Through ISO week %s, inclusive", spec$admin_censoring_isoyearweek),
    sprintf(
      "Intervention %s  /  Comparator %s",
      .timeline_weeks(d$tolerance[1L]),
      .timeline_weeks(d$tolerance[2L])
    ),
    "Stop at the start of the first week past tolerance for consecutive weeks off the assigned strategy."
  )
  keys <- c(
    "Look-back",
    "Eligibility",
    "Assignment",
    "Time zero",
    "First to occur",
    "Study end",
    "Tolerance",
    "Per protocol"
  )
  if (!is.null(d$arms)) {
    # The last two rows are on the tolerance and the per-protocol stop.
    own <- .timeline_ccw_notes(d$arms)
    keys <- c(keys[1:6], names(own))
    note <- c(note[1:6], unname(own))
  }
  if (!length(prior)) {
    keys <- keys[-1L]
    note <- note[-1L]
  }
  note <- stringr::str_wrap(note, 52)
  # Keep each label above the axis on one line.
  if (nchar(horizons) > 22L) {
    note <- c(note, stringr::str_wrap(horizons, 44))
    keys <- c(keys, "Horizons")
    horizons <- paste(length(d$horizons), "horizons")
  }
  if (nchar(scope) > 22L) {
    numbers <- paste(numbers, collapse = ", ")
    note <- c(stringr::str_wrap(numbers, 52), note)
    keys <- c("Comparisons", keys)
    scope <- "Study timeline"
  }
  n <- stringr::str_count(note, "\n") + 1
  heights <- n + 0.48
  # Grow the notes below the axis when the text exceeds the standard height.
  extra <- 4 * max(0, sum(heights) - 17)
  edges <- 66 - (65 + extra) * c(0, cumsum(heights)) / sum(heights)
  centres <- (edges[-1L] + edges[-length(edges)]) / 2
  ink <- "#153954"
  teal <- "#006D68"
  q <- .diagram(extra)
  q <- q +
    .diagram_label(1, 96, scope, TRUE, ink, 4.2) +
    .diagram_label(99, 96, years, TRUE, teal, hjust = 1) +
    .diagram_line(1, 91, 99, colour = ink, width = 0.55)
  q <- q +
    .diagram_line(
      26,
      77,
      2,
      colour = "#536976",
      width = 0.8,
      arrow = if (any(is.infinite(prior))) {
        grid::arrow(length = grid::unit(2.5, "mm"))
      }
    ) +
    .diagram_line(26, 77, 56, colour = ink, width = 1.9) +
    .diagram_line(
      56,
      77,
      98,
      colour = teal,
      width = 1,
      arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")
    ) +
    .diagram_line(56, 74, 56, 88, ink, 0.55) +
    .diagram_label(
      c(13, 41, 77),
      86,
      c("Look-back", "Enrollment", "Follow-up"),
      TRUE,
      ink,
      hjust = 0.5
    ) +
    .diagram_label(
      c(13, 41, 77),
      81,
      c(
        if (length(prior)) "Prior weeks" else "None specified",
        .timeline_weeks(spec$period_width),
        horizons
      ),
      hjust = 0.5
    ) +
    .diagram_label(56, 71, "Time zero", TRUE, ink, hjust = 0.5) +
    .diagram_label(99, 71, "Schematic", colour = "#536976", size = 3, hjust = 1)
  q <- q +
    .diagram_line(1, edges, 99) +
    .diagram_label(1, centres, keys, TRUE, ink) +
    .diagram_label(24, centres, note)
  attr(q, "height") <- 4.4 * (1 + extra / 100)
  return(q)
}

#' A worked draw from a qualified pool, with one circle per comparator
#'
#' @param pool,drawn Qualified and sampled comparator IDs in a single trial.
#' @param intervention Number of qualified intervention person-trials.
#' @param ratio,period_width,seed The settings of the trial.
#' @return A ggplot.
#' @noRd
.tte_comparator_draw <- function(
  pool,
  drawn,
  intervention,
  ratio,
  period_width,
  seed
) {
  target <- round(intervention * ratio)
  x <- 34 + 60 * (seq_along(pool) - 0.5) / length(pool)
  selected <- pool %in% drawn
  navy <- "#153954"
  teal <- "#006D68"
  q <- .diagram()
  q <- q +
    .diagram_label(
      1,
      93,
      sprintf("%s-week enrollment period", period_width),
      TRUE,
      navy,
      4.1
    ) +
    .diagram_label(
      99,
      93,
      sprintf(
        "Target ratio  %s:1    /    Seed %s",
        ratio,
        seed
      ),
      TRUE,
      teal,
      hjust = 1
    ) +
    .diagram_line(1, 85, 99, colour = navy, width = 0.55) +
    .diagram_label(
      1,
      73,
      sprintf("Qualified for the intervention arm      %s", intervention),
      TRUE,
      navy
    ) +
    .diagram_label(1, 57, paste("Comparator pool", length(pool)), TRUE, navy) +
    .diagram_label(1, 23, paste("Drawn", length(drawn)), TRUE, teal)
  q <- q +
    ggplot2::annotate(
      "point",
      x = x,
      y = 57,
      shape = 21,
      colour = navy,
      fill = "white",
      size = 10.8,
      stroke = 0.9
    ) +
    .diagram_label(x, 57, pool, TRUE, navy, hjust = 0.5) +
    .diagram_line(
      x[selected],
      46,
      x[selected],
      35,
      teal,
      0.6,
      grid::arrow(length = grid::unit(2, "mm"), type = "closed")
    ) +
    ggplot2::annotate(
      "point",
      x = x[selected],
      y = 23,
      shape = 19,
      colour = teal,
      size = 11.5
    ) +
    .diagram_label(x[selected], 23, pool[selected], TRUE, "white", hjust = 0.5)
  q <- q +
    .diagram_label(
      1,
      5,
      sprintf(
        "Target %s    /    Available %s    /    Sample %s without replacement",
        target,
        length(pool),
        min(target, length(pool))
      ),
      TRUE,
      navy
    )
  return(q)
}

#' The files of an enrollment and one of its emulated target trials
#'
#' @param ett One row of the ETT grid.
#' @param version The version in the specification file name.
#' @return A ggplot.
#' @noRd
.tte_stages <- function(ett, version) {
  stage <- c("s0", "s1", "s2", "+", "s3", "+")
  title <- c(
    "Create and save the plan",
    paste("Weight enrollment", ett$enrollment_id),
    paste("Prepare", ett$ett_id),
    "Optional feasibility check",
    "Analyse both panels and save",
    "Export tables"
  )
  output <- c(
    FILENAME_TTEPLAN,
    paste(ett$file_raw, ett$file_imp, sep = "\n"),
    paste(ett$file_analysis, ett$file_analysis_itt, sep = "\n"),
    .FILENAME_FEASIBILITY_XLSX,
    FILENAME_TTEPLAN,
    paste(
      FILENAME_TABLES_XLSX,
      .FILENAME_FEASIBILITY_XLSX,
      "results.qs2",
      sep = "\n"
    )
  )
  input <- c(
    paste(filename_spec(version), "and study"),
    "Plan and skeletons",
    "Plan and imputed enrollment",
    "Plan and analysis files",
    "Plan and analysis files",
    "Plan with results"
  )
  y <- c(84, 69, 54, 39, 24, 9)
  navy <- "#153954"
  teal <- "#006D68"
  q <- .diagram()
  q <- q +
    .diagram_label(
      c(10, 54),
      97,
      c("Stage and input", "Files written"),
      TRUE,
      navy,
      4
    ) +
    .diagram_line(1, 92, 99, colour = navy, width = 0.55) +
    .diagram_line(4, c(84, 69, 24), 4, c(69, 54, 9), navy, 0.55) +
    .diagram_line(4, 54, 4, 24, teal, 0.55) +
    .diagram_line(10, y[-6L] - 7.5, 99)
  q <- q +
    ggplot2::annotate("point", x = 4, y = y, size = 11.5, colour = navy) +
    .diagram_label(4, y, stage, TRUE, "white", hjust = 0.5) +
    .diagram_label(10, y + 2.4, title, TRUE, navy) +
    .diagram_label(10, y - 2.4, input, colour = "#384F61") +
    .diagram_label(54, y, output, colour = teal)
  return(q)
}

#' Which design answers which question
#'
#' @return A ggplot, with the question on the left and the design on the right.
#' @noRd
.tte_design_choice <- function() {
  ink <- "#153954"
  teal <- "#006D68"
  question <- c(
    "What happens after people are assigned\nto a strategy, whatever they do later?",
    "What happens if people stay on their\nstrategy during the whole follow-up?",
    "What happens if people take the treatment\nfor at least a given time, and then as usual?"
  )
  design <- c(
    "Sequential design,\nintention-to-treat",
    "Sequential design,\nper-protocol",
    "Clone-censor-weight"
  )
  y <- c(74, 45, 16)
  box <- function(from, to, fill) {
    return(ggplot2::annotate(
      "rect",
      xmin = from,
      xmax = to,
      ymin = y - 11,
      ymax = y + 11,
      fill = fill,
      colour = "#738894",
      linewidth = 0.35
    ))
  }
  q <- .diagram() +
    .diagram_label(1, 94, "Your question", TRUE, ink, 4.2) +
    .diagram_label(67, 94, "Design", TRUE, teal, 4.2) +
    box(1, 58, "#E5EFF6") +
    box(67, 99, "#DBEFEA") +
    .diagram_line(
      58.5,
      y,
      66.5,
      colour = ink,
      width = 0.8,
      arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")
    ) +
    .diagram_label(3, y, question) +
    .diagram_label(69, y, design, TRUE, ink)
  return(q)
}

#' How long each starter counts in each duration arm
#'
#' @param d A data.frame with one row for each person and arm: `person`, `arm`,
#'   `leaves`, the follow-up week in which the person leaves the arm, or `NA`, and
#'   `on_treatment`, the follow-up week in which the first course ends.
#' @param minima Named integer vector, the follow-up week in which each arm reaches
#'   its minimum duration, by arm.
#' @param follow_up The follow-up in weeks.
#' @return A ggplot, with one panel for each arm.
#' @noRd
.tte_ccw_courses <- function(d, minima, follow_up) {
  d$person <- factor(d$person, rev(unique(d$person)))
  d$arm <- factor(d$arm, names(minima))
  .data <- NULL
  d$end <- ifelse(is.na(d$leaves), follow_up, d$leaves)
  d$treated <- pmin(d$on_treatment, d$end)
  d$left <- !is.na(d$leaves)
  marks <- data.frame(
    arm = factor(names(minima), names(minima)),
    week = unname(minima)
  )
  q <- ggplot2::ggplot(d, ggplot2::aes(y = .data$person)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = .data$end, yend = .data$person),
      colour = "#B8C6CB",
      linewidth = 1.2
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = .data$treated, yend = .data$person),
      colour = "#006D68",
      linewidth = 3
    ) +
    ggplot2::geom_vline(
      data = marks,
      ggplot2::aes(xintercept = .data$week),
      linetype = "dashed",
      colour = "#153954"
    ) +
    ggplot2::geom_point(
      data = d[d$left, ],
      ggplot2::aes(x = .data$end),
      shape = 4,
      size = 3,
      stroke = 1.2,
      colour = "#A33B20"
    ) +
    ggplot2::facet_wrap(ggplot2::vars(.data$arm), ncol = 1L) +
    ggplot2::scale_x_continuous(
      breaks = seq(0, follow_up, by = 52),
      limits = c(0, follow_up)
    ) +
    ggplot2::labs(x = "Weeks since time zero", y = NULL) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 6)),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0)
    )
  return(q)
}
