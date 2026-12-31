# The layout of the forest plot: one landscape page wide, with text that can be
# read.

fl_rows <- function(n, rd = seq(-30, 40, length.out = n)) {
  return(data.frame(
    label = paste("Analysis", seq_len(n)),
    group_label = NA_character_,
    enrollment_name = "Comparison",
    outcome_name = "Stroke",
    outcome_role = NA_character_,
    role_heading = NA_character_,
    follow_up = 52,
    intervention_name = "Oral drug",
    comparator_name = "Patch",
    events_unweighted_int = 1200,
    py_int = 10000,
    rate_int = 1,
    events_unweighted_cmp = 1300,
    py_cmp = 10000,
    rate_cmp = 1,
    rd = rd / 1e4,
    rd_lo = (rd - 5) / 1e4,
    rd_hi = (rd + 5) / 1e4,
    rr = 0.9,
    rr_lo = 0.8,
    rr_hi = 1.01,
    interval_status = "ok",
    rr_status = "ok",
    horizon_status = "all windows pass"
  ))
}

fl_text <- function(q) {
  return(data.table::rbindlist(lapply(seq_len(length(q)), function(i) {
    layers <- ggplot2::ggplot_build(q[[i]])$data
    layers <- Filter(function(d) return("label" %in% names(d)), layers)
    return(data.table::rbindlist(lapply(layers, function(d) {
      return(data.frame(
        panel = i,
        label = as.character(d$label),
        points = d$size * ggplot2::.pt
      ))
    })))
  })))
}

test_that("the figure is 10 inches wide with text of 8 points or more", {
  heights <- numeric(0)
  for (n in c(3L, 12L, 40L)) {
    q <- swereg::tteplan_forest_plot(fl_rows(n))
    size <- attr(q, "figure_size")
    expect_lte(size[["width"]], 10)
    expect_gte(min(fl_text(q)$points), 8)
    heights <- c(heights, size[["height"]])
    # The marks and the rows of every column share their heights.
    y <- ggplot2::layer_data(q[[1L]], 2L)$y
    expect_length(y, n)
    expect_equal(ggplot2::layer_data(q[[4L]], 3L)$y, y)
    expect_equal(ggplot2::layer_data(q[[5L]], 2L)$y, y)
  }
  # The height grows by the same amount for each row.
  expect_equal(diff(heights) / c(9, 28), rep(diff(heights)[1L] / 9, 2L))
})

test_that("a long label takes several lines, and the rows below move", {
  d <- fl_rows(3L)
  short <- attr(swereg::tteplan_forest_plot(d), "figure_size")
  d$label[2L] <- strrep("a label with many words ", 12L)
  q <- swereg::tteplan_forest_plot(d)
  shown <- ggplot2::layer_data(q[[1L]], 2L)
  expect_match(shown$label[2L], "\n")
  expect_identical(
    trimws(gsub("\n", " ", shown$label[2L])),
    trimws(d$label[2L])
  )
  expect_gt(attr(q, "figure_size")[["height"]], short[["height"]])
  gaps <- abs(diff(shown$y))
  lines <- lengths(strsplit(shown$label, "\n"))
  expect_equal(
    gaps,
    (lines[-3L] + lines[-1L]) / 2 * swereg:::.FOREST_LINE + 0.06
  )
})

test_that("one rule sets the decimals of all risk differences", {
  cell <- function(d) {
    q <- swereg::tteplan_forest_plot(d)
    return(ggplot2::layer_data(q[[5L]], 2L)$label)
  }
  d <- fl_rows(2L, c(-0.04, 4))
  # A value that rounds to zero has no sign.
  expect_identical(cell(d), c("0.0 (-5.0 to +5.0)", "+4.0 (-1.0 to +9.0)"))
  d$rd_hi[2L] <- 1234.4 / 1e4
  expect_identical(cell(d), c("0 (-5 to +5)", "+4 (-1 to +1,234)"))
  # The table of estimates keeps two decimals.
  tab <- swereg::tteplan_estimates_table(d)
  expect_identical(tab[[4L]][2L], "+4.00 (-1.00 to +1234.40)")
})

test_that("a withheld value does not set the decimals", {
  d <- fl_rows(2L, c(500, 1))
  d$horizon_status[1L] <- "below minimum-events rule: both arms, weeks 0-52"
  q <- swereg::tteplan_forest_plot(d)
  shown <- gsub("\n", " ", ggplot2::layer_data(q[[5L]], 2L)$label)
  expect_identical(
    shown,
    c("Withheld (minimum-events rule)", "+1.0 (-4.0 to +6.0)")
  )
  expect_identical(nrow(ggplot2::layer_data(q[[4L]], 3L)), 1L)
})

test_that("the axis says which arm each side favours", {
  sides <- function(d) {
    q <- swereg::tteplan_forest_plot(d)
    text <- lapply(ggplot2::ggplot_build(q[[4L]])$data, function(x) {
      if (!any(grepl("Favours", x$label))) {
        return(NULL)
      }
      expect_equal(sign(x$x), c(-1, 1))
      expect_lt(x$hjust[2L], x$hjust[1L])
      return(gsub("\n", " ", x$label))
    })
    return(unlist(text))
  }
  # A lower risk with the intervention is on the left.
  expect_identical(sides(fl_rows(3L)), c("Favours Oral drug", "Favours Patch"))
  d <- fl_rows(2L)
  d$intervention_name <- c("Oral drug", "Ring")
  expect_identical(sides(d), c("Favours Intervention", "Favours Patch"))
  q <- swereg::tteplan_forest_plot(d)
  heading <- function(i) return(ggplot2::layer_data(q[[i]], 1L)$label)
  expect_identical(heading(2L), "Intervention\nevents")
  expect_identical(heading(3L), "Patch\nevents")
})

test_that("a figure without any estimate still draws", {
  d <- fl_rows(2L)
  d$horizon_status <- "below minimum-events rule: both arms, weeks 0-52"
  path <- withr::local_tempfile(fileext = ".pdf")
  q <- swereg::tteplan_forest_plot(d)
  ggplot2::ggsave(path, q, width = 10, height = 3)
  expect_gt(file.size(path), 0)
})
