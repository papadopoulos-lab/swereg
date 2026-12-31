# The time axis and the colours of the risk curves.

test_that("the time axis is in weeks, months or years with whole steps", {
  axis <- function(last) return(swereg:::.time_axis(seq_len(last), last))
  expect_identical(axis(26)$unit, "weeks")
  expect_identical(axis(52)$unit, "months")
  expect_identical(axis(52)$labels, c("0", "3", "6", "9", "12"))
  expect_equal(axis(52)$breaks, c(0, 13, 26, 39, 52))
  expect_identical(axis(78)$labels, c("0", "3", "6", "9", "12", "15", "18"))
  expect_identical(axis(104)$unit, "years")
  expect_identical(axis(260)$labels, as.character(0:5))
  expect_equal(axis(260)$breaks, 52 * (0:5))
  expect_identical(axis(130)$labels, c("0", "1", "2"))
  expect_identical(axis(520)$labels, c("0", "2", "4", "6", "8", "10"))
})

sparse_risk <- function() {
  return(data.frame(
    arm = rep(c("a", "b"), each = 4L),
    week = c(4, 52, 60, 156),
    risk = c(0.01, 0.02, 0.03, 0.04),
    at_risk = c(100, 90, 80, 70, 50, 40, 30, 20)
  ))
}

test_that("a data frame with gaps has counts at its own weeks only", {
  q <- swereg::tteplan_risk_plot(sparse_risk(), c(a = "First", b = "Second"))
  shown <- ggplot2::layer_data(q[[1L]])
  # Years 0 and 2 have no row in the data.
  expect_equal(shown$x, rep(c(52, 156), 2L))
  expect_identical(shown$label[shown$y == 2], c("90", "70"))
  expect_identical(shown$label[shown$y == 1], c("40", "20"))
  axis <- ggplot2::layer_scales(q[[1L]])$x$breaks
  expect_equal(axis, c(0, 52, 104, 156))
  expect_identical(ggplot2::get_labs(q[[1L]])$x, "Time (years)")
})

test_that("a curve with every stop time counts the interval that holds a tick", {
  d <- sparse_risk()
  d$every_stop <- TRUE
  q <- swereg::tteplan_risk_plot(d, c(a = "First", b = "Second"))
  shown <- ggplot2::layer_data(q[[1L]])
  expect_equal(shown$x, rep(c(0, 52, 104, 156), 2L))
  # Week 104 is in the interval that ends at week 156.
  expect_identical(shown$label[shown$y == 2], c("100", "90", "70", "70"))
  expect_true(all(swereg::tteplan_risk_data(exh_three_arms())$every_stop))
})

test_that("the arms differ in lightness and in line type, without red or blue", {
  d <- data.frame(
    arm = rep(c("a", "b"), each = 2L),
    week = c(4, 9),
    risk = c(0.01, 0.02, 0.03, 0.04),
    at_risk = 10
  )
  q <- swereg::tteplan_risk_plot(d, c(a = "First", b = "Second"))
  lines <- ggplot2::layer_data(q)
  colours <- unique(lines$colour)
  expect_length(colours, 2L)
  expect_length(unique(lines$linetype), 2L)
  hsv <- grDevices::rgb2hsv(grDevices::col2rgb(colours))
  expect_true(all(hsv["h", ] > 0.03 & hsv["h", ] < 0.55 | hsv["h", ] > 0.7))
  grey <- colSums(grDevices::col2rgb(colours) * c(0.299, 0.587, 0.114))
  expect_gt(abs(diff(grey)), 100)
})
