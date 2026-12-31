# The counts of clone-censor-weight: the persons who start, who reach each minimum
# and who remain in each arm, and why a person-trial leaves an arm. The engine in
# R/tte_ccw_*.R has the definitions of the weeks.

# Why a person-trial leaves an arm, in the order of the tables.
.TTE_CCW_REASONS <- c(
  stopped = "Stopped treatment before the minimum",
  started = "Started treatment",
  lost = "Lost to follow-up",
  outcome = "Had the outcome",
  death = "Died without the outcome",
  study_end = "Study period ended",
  followed = "Followed to the end"
)

#' The last week and the last event of each person-trial, before any clone
#'
#' @param panel The return of `.tte_ccw_panel()`.
#' @return A data.table with one row for each row of `panel$trials`: `last`, the
#'   last week of its rows, and `why`: `lost`, `outcome`, `death`, `left` (all
#'   arms, by a stop or a start), or `NA` without any of these. `last` is `NA` for
#'   a person-trial without rows.
#' @noRd
.tte_ccw_ends <- function(panel) {
  final <- panel$weeks[!duplicated(panel$weeks$trial, fromLast = TRUE)]
  is <- function(column) return(final[[column]] %in% 1L)
  why <- data.table::fcase(
    is("loss")                            , "lost"    ,
    is("outcome")                         , "outcome" ,
    is("death")                           , "death"   ,
    is("deviates") & is.na(final$outcome) , "left"
  )
  at <- match(seq_len(nrow(panel$trials)), final$trial)
  return(data.table::data.table(last = final$week[at], why = why[at]))
}

#' When and why each person-trial leaves one arm
#'
#' @param trials `panel$trials` with the columns of `.tte_ccw_ends()`.
#' @param min_weeks The minimum of the arm, `NA` for `never`.
#' @return A data.table with one row for each person-trial of the arm: `trial`,
#'   `exit` and `why`, a name of `.TTE_CCW_REASONS`. A stop, a start or a loss in
#'   week k, and an outcome or a death in week k, have `exit` k. The person-trial
#'   is then not there at the end of week k. `study_end` has the planned end.
#' @noRd
.tte_ccw_arm_exits <- function(trials, min_weeks) {
  never <- is.na(min_weeks)
  own <- which(trials$starter != never)
  x <- trials[own]
  exit <- data.table::fcoalesce(x$last, 0L)
  why <- x$why
  why[why %in% "left"] <- if (never) "started" else "stopped"
  # No row at all: lost in week 0, or an entry after the end of the study.
  why[is.na(x$last) & x$planned_end > 0L] <- "lost"
  # A stop that another arm allows comes before the last event.
  early <- which(x$course < min_weeks)
  exit[early] <- (x$course - x$lead)[early]
  why[early] <- "stopped"
  ended <- which(is.na(why))
  exit[ended] <- x$planned_end[ended]
  why[ended] <- "study_end"
  return(data.table::data.table(trial = own, exit = exit, why = why))
}

#' The person-trials that leave each arm, by reason
#'
#' @param trials As for `.tte_ccw_arm_exits()`, for one outcome.
#' @param arms The table of `.tte_ccw_arms()`.
#' @param follow_up The follow-up in weeks.
#' @param person_id_var The column of `trials` with the person.
#' @param keep Logical, the person-trials that count.
#' @return A data.table with one row for each arm: `arm`, `persons`, `trials`, and
#'   one column for each reason. The reasons add up to `trials`. A reason that
#'   the arm cannot have is `NA`.
#' @noRd
.tte_ccw_count_exits <- function(trials, arms, follow_up, person_id_var, keep) {
  rows <- lapply(seq_len(nrow(arms)), function(a) {
    x <- .tte_ccw_arm_exits(trials, arms$min_weeks[a])
    x <- x[keep[x$trial]]
    why <- ifelse(x$exit < follow_up, x$why, "followed")
    n <- table(factor(why, names(.TTE_CCW_REASONS)))
    n <- as.list(stats::setNames(as.numeric(n), names(n)))
    n[[if (arms$reference[a]) "stopped" else "started"]] <- NA_real_
    persons <- data.table::uniqueN(trials[[person_id_var]][x$trial])
    return(data.table::as.data.table(c(
      list(arm = arms$arm[a], persons = persons, trials = nrow(x)),
      n
    )))
  })
  return(data.table::rbindlist(rows))
}

# The effective number of persons: (sum of weights)^2 / sum of squared weights.
# The weights of one person add up first, because the intervals resample persons.
.tte_ccw_effective <- function(weight, person) {
  total <- rowsum(weight, as.character(person))
  return(sum(total)^2 / sum(total^2))
}

#' Count the persons who start, reach each minimum, and remain in each arm
#'
#' The counts need no outcome, and s1 stores them. The effective number uses the
#' treatment weights, until `.tte_ccw_persons_weighted()` has all weights.
#'
#' @param panel The return of `.s1e_ccw_panel()`.
#' @return A list. `counts` has the columns `min_weeks` (`NA` for `never`),
#'   `point`, `year`, `persons`, `trials` and `effective`. `point` is `start`, for
#'   the persons who enter the arm, `minimum`, for those who were seen to reach the
#'   minimum, or `year`, for those who remain at the end of `year`. `periods` has
#'   the `planned_end` of each entry period.
#' @noRd
.tte_ccw_count_persons <- function(panel) {
  trials <- cbind(panel$trials, .tte_ccw_ends(panel))
  person <- trials[[panel$person_id_var]]
  count <- function(rows, min_weeks, point, year = NA_integer_) {
    weight <- trials$ipw[rows]
    return(data.table::data.table(
      min_weeks = min_weeks,
      point = point,
      year = year,
      persons = data.table::uniqueN(person[rows]),
      trials = length(rows),
      effective = if (length(rows) > 0L && point == "year") {
        .tte_ccw_effective(weight, person[rows])
      } else {
        NA_real_
      }
    ))
  }
  # The treated weeks that were seen. Week 0 is treated week `lead` + 1, and a
  # person who is lost in a week was not seen in it.
  seen <- data.table::fcoalesce(
    trials$course,
    trials$last + trials$lead + !trials$why %in% "lost"
  )
  years <- seq_len(max(0L, trials$planned_end) %/% .HORIZON_WINDOW_WEEKS)
  rows <- lapply(c(NA_integer_, panel$min_weeks), function(m) {
    exits <- .tte_ccw_arm_exits(trials, m)
    return(c(
      list(count(exits$trial, m, "start")),
      if (!is.na(m)) {
        list(count(which(trials$starter & seen >= m), m, "minimum"))
      },
      lapply(years, function(y) {
        there <- exits$exit >= y * .HORIZON_WINDOW_WEEKS
        return(count(exits$trial[there], m, "year", y))
      })
    ))
  })
  periods <- unique(trials[, c("enrollment_period_id", "planned_end")])
  return(list(
    counts = data.table::rbindlist(unlist(rows, recursive = FALSE)),
    periods = periods
  ))
}

#' Replace the effective numbers by those of all weights
#'
#' @param persons The return of `.tte_ccw_count_persons()`.
#' @param weights,trials The weights of s2 and the trials of its panel.
#' @param person_id_var As for `.tte_ccw_count_exits()`.
#' @param arms The table of `.tte_ccw_arms()`.
#' @return `persons`, where `counts` has `arm` for `min_weeks`. The effective number
#'   is that of the persons who are at risk in the last week of the year and do not
#'   have an event in it. It is `NA` after the follow-up of the weights.
#' @noRd
.tte_ccw_persons_weighted <- function(
  persons,
  weights = NULL,
  trials = NULL,
  person_id_var = NULL,
  arms
) {
  counts <- data.table::copy(persons$counts)
  arm <- arms$arm[match(counts$min_weeks, arms$min_weeks)]
  if (!is.null(weights)) {
    codes <- c("never", as.character(arms$min_weeks[-1L]))
    for (i in which(counts$point == "year")) {
      last <- counts$year[i] * .HORIZON_WINDOW_WEEKS - 1L
      rows <- which(
        weights$week == last &
          weights$arm == codes[match(arm[i], arms$arm)] &
          weights$outcome == 0L &
          weights$death == 0L
      )
      value <- if (length(rows) > 0L) {
        person <- trials[[person_id_var]][weights$trial[rows]]
        .tte_ccw_effective(weights$weight_trunc[rows], person)
      }
      data.table::set(counts, i, "effective", value %||% NA_real_)
    }
  }
  data.table::set(counts, j = "min_weeks", value = arm)
  data.table::setnames(counts, "min_weeks", "arm")
  persons$counts <- counts
  persons$weights <- if (is.null(weights)) "treatment" else "all"
  return(persons)
}
