# The flow diagram of a paper: the names of the steps, their windows, one
# heading for the rare conditions, and the size of the text on a page.

fr_impl <- function(variable, window, ...) {
  return(list(
    source_variable = variable,
    window = window,
    computed = TRUE,
    ...
  ))
}

# One criterion of each kind, as the spec gives them.
fr_change <- function(s) {
  s$inclusion_criteria$criteria <- list(list(
    name = "No earlier treatment",
    implementation = fr_impl(
      "rd_tx",
      "lifetime_before_baseline",
      type = "only_prior_value",
      value = "control"
    )
  ))
  s$exclusion_criteria <- list(
    list(
      name = "Event in the past year",
      implementation = fr_impl("osd_a", 52L)
    ),
    list(name = "Recent event", implementation = fr_impl("osd_b", 26L)),
    list(
      name = "Shared identity number",
      implementation = fr_impl(
        "osd_common",
        "lifetime_before_and_after_baseline"
      )
    ),
    list(
      name = "Prior rare event",
      implementation = fr_impl("osd_rare_b", "lifetime_before_baseline")
    )
  )
  return(s)
}

fr_labels <- function(change = fr_change) {
  plan <- doc_plan(change)
  steps <- unlist(lapply(
    c(plan$spec$inclusion_criteria$criteria, plan$spec$exclusion_criteria),
    function(e) {
      type <- swereg:::.tte_entry_type(e)
      if (identical(type, "only_prior_value")) {
        return(swereg:::.tte_eligible_col_name(type, e$implementation))
      }
      return(swereg:::.tte_exclusion_col_name(e$implementation))
    }
  ))
  labels <- swereg:::.build_criterion_label_lookup(plan, "01", steps)
  return(unname(labels[steps]))
}

test_that("a step names the people it removes, and states a window once", {
  expect_identical(
    fr_labels(),
    c(
      "Earlier treatment",
      "Event in the past year",
      "Recent event\\n(26 weeks before baseline)",
      "Shared identity number\\n(at any time)",
      "Prior rare event"
    )
  )
})

test_that("two criteria with one name keep both windows", {
  labels <- fr_labels(function(s) {
    s$exclusion_criteria <- lapply(
      list(52L, "lifetime_before_baseline"),
      function(w) {
        return(list(name = "Prior event", implementation = fr_impl("osd_a", w)))
      }
    )
    return(s)
  })
  expect_identical(
    labels,
    paste0(
      "Prior event\\n(",
      c("52 weeks before baseline", "lifetime before baseline"),
      ")"
    )
  )
})

fr_flow <- function() {
  rule <- "rare-condition rule: fewer than 100 persons at baseline in at least one arm of the driving comparison"
  steps <- data.frame(
    step = c(
      "start",
      "age",
      "stroke",
      "rare_a",
      "rare_b",
      "eligible_valid_treatment"
    ),
    kind = c("start", rep("exclusion", 5L)),
    label = c(
      "Before exclusions",
      "Outside of age range",
      paste("History of", strrep("a long operation ", 6L), "(LAE20, LAE21)"),
      "Lupus",
      "Obesity",
      "No week in either treatment arm"
    ),
    detail = c("", "45 - 59 years", "", rule, rule, ""),
    inclusion = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE),
    n_persons = c(9000, 8000, 7990, 7980, 7980, 7000),
    n_person_trials = c(90000, 70000, 69000, 68900, 68900, 40000)
  )
  steps$step_order <- seq_len(nrow(steps))
  steps$change_persons <- c(NA, -diff(steps$n_persons))
  steps$change_person_trials <- c(NA, -diff(steps$n_person_trials))
  d <- merge(
    steps,
    data.frame(
      arm = c("a", "b"),
      arm_name = c("Systemic treatment", "Local or no systemic treatment"),
      reference = c(FALSE, TRUE),
      arm_order = 1:2
    )
  )
  d$n_arm <- d$n_person_trials / 2
  d$change_arm <- d$change_person_trials / 2
  return(d)
}

test_that("the box gives persons once, the rule once and a count on each step", {
  dot <- swereg:::.flow_long_dot(fr_flow())
  box <- sub("^.*e1 \\[label = '([^']*)'.*$", "\\1", dot)
  lines <- strsplit(box, "\\l", fixed = TRUE)[[1L]]
  own <- lines[!startsWith(lines, "&#160;")]
  expect_identical(
    own[-5L],
    c(
      "Excluded (n = 50,000 person-trials; 2,000 persons excluded entirely):",
      "Not meeting inclusion criteria (n = 20,000):",
      "- Outside of age range (45 - 59 years) (n = 20,000)",
      "Meeting exclusion criteria (n = 1,000):",
      "Rare conditions, fewer than 100 persons at baseline in at least one arm of",
      "- Lupus (n = 100)",
      # A step that removes nobody was applied too.
      "- Obesity (n = 0)",
      "Other reasons (n = 28,900):",
      "- No week in either treatment arm (n = 28,900)"
    )
  )
  expect_match(own[5L], "^- History of a long operation")
  expect_length(gregexpr("excluded entirely", dot)[[1L]], 1L)
  expect_length(gregexpr("fewer than 100", dot)[[1L]], 1L)
  expect_true(any(endsWith(lines, "the driving comparison (n = 100):")))
  # The groups add up to the box.
  n <- function(x) {
    return(as.numeric(gsub(",", "", sub("^.*\\(n = ([0-9,]+).*$", "\\1", x))))
  }
  expect_equal(sum(20000, 1000, 100, 28900), n(lines[1L]))
})

test_that("the text has 7 points or more in a figure of 7 inches", {
  skip_if_not_installed("DiagrammeR")
  skip_if_not_installed("DiagrammeRsvg")
  skip_if_not_installed("rsvg")
  graph <- DiagrammeR::grViz(swereg:::.flow_long_dot(fr_flow()))
  svg <- gsub("\n", " ", DiagrammeRsvg::export_svg(graph))
  points <- as.numeric(sub('^.*<svg width="([0-9.]+)pt".*$', "\\1", svg))
  text <- as.numeric(sub(
    '^.*?font-size="([0-9.]+)".*$',
    "\\1",
    svg,
    perl = TRUE
  ))
  expect_gte(text * 7 * 72 / points, 7)
  g <- swereg::tteplan_flow_plot(fr_flow(), pixels = 700)
  size <- attr(g, "figure_size")
  expect_identical(size[["width"]], 7)
  height <- as.numeric(sub(
    '^.*? height="([0-9.]+)pt".*$',
    "\\1",
    svg,
    perl = TRUE
  ))
  expect_equal(size[["height"]], 7 * height / points, tolerance = 0.01)
})
