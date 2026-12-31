# The time axis of the risk curves.

# A year is 52 weeks, as in the follow-up years of the minimum-events rule.
.TIME_WEEKS <- c(weeks = 1, months = 52 / 12, years = 52)

#' The unit and the ticks of a time axis
#'
#' Follow-up under one year keeps weeks, and the ticks are stored stop times.
#' From one year the unit is months, and from two years it is years.
#'
#' @param times The stop times of the curve, in weeks.
#' @param last The last week of the axis.
#' @return A list with `unit`, the ticks in weeks as `breaks`, and `labels`.
#' @noRd
.time_axis <- function(times, last) {
  if (last < 52) {
    breaks <- .risk_table_break_times(times)
    return(list(unit = "weeks", breaks = breaks, labels = .doc_count(breaks)))
  }
  unit <- if (last < 104) "months" else "years"
  size <- .TIME_WEEKS[[unit]]
  # Six steps at most leave room for the numbers at risk.
  steps <- if (unit == "months") c(3, 6) else c(1, 2, 5, 10)
  n <- last / size
  step <- c(steps[n / steps <= 6 + 1e-8], steps[length(steps)])[1L]
  at <- seq(0, n + 1e-8, by = step)
  return(list(unit = unit, breaks = at * size, labels = .doc_count(at)))
}

# Colours that differ in lightness as well as in hue, so they differ in a grey
# print. No arm has red or blue. The line types differ too.
.ARM_COLOURS <- c(
  "#3F007D",
  "#E69F00",
  "#1B9E77",
  "#8C8C8C",
  "#CC79A7",
  "#66A61E"
)
.ARM_LINES <- c("solid", "42", "12", "4212", "82", "2222")

.arm_values <- function(values, labels) {
  return(stats::setNames(rep_len(values, length(labels)), labels))
}
