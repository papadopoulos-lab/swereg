# The risks of clone-censor-weight, their contrasts, and the bootstrap.

#' Risks and contrasts of clone-censor-weight
#'
#' Each arm is calculated once, so the risk of `never` is one number in all
#' contrasts. The recursion, the percentiles, the risk ratio and the statuses are
#' those of `.tte_rd_curve()`.
#'
#' The bootstrap draws women. A woman brings all her trials in all arms, with
#' their weights. One draw of women serves every arm and both kinds of weight.
#'
#' @param weights The `weights` table of `.tte_ccw_weights()`.
#' @param panel The return of `.tte_ccw_panel()`.
#' @param horizons Integer vector, weeks from time zero.
#' @param n_boot,seed,conf_level As for `$risk_difference()`.
#' @param full_horizon Logical. `TRUE` keeps only the person-trials whose entry
#'   period allows follow-up to the largest horizon. The weights stay.
#' @return A list.
#'   - `risks`: one row for each kind of weight, arm and week up to the largest
#'     horizon, with `risk`, `risk_death`, `persons_at_risk` and
#'     `persons_with_event`.
#'   - `contrasts`: one row for each kind of weight, pair of arms and horizon.
#'     Each minimum is compared with `never`, and with each shorter minimum
#'     (`secondary`). `interval_status`, `rr_status` and `rd_death_status` have
#'     the values of `.tte_rd_curve()`. Two minima can also have `same strategy
#'     until week x`: no woman can reach the shorter minimum before week x. The
#'     risk difference is then 0, without an interval.
#'   - `draws`: the replicates of `risk` and `risk_death`, by kind of weight and
#'     arm, with one row per replicate and one column per week.
#' @noRd
.tte_ccw_risks <- function(
  weights,
  panel,
  horizons,
  n_boot = 500L,
  seed = NULL,
  conf_level = 0.95,
  full_horizon = FALSE
) {
  n_boot <- .tte_rd_check_n_boot(n_boot)
  .tte_rd_check_conf_level(conf_level)
  horizons <- sort(unique(as.integer(horizons)))
  n_week <- max(horizons)
  rows <- .tte_ccw_risk_rows(weights, panel, horizons, full_horizon)
  person <- panel$trials[[panel$person_id_var]][weights$trial[rows]]
  person <- factor(as.character(person))
  code <- as.integer(person)
  arms <- levels(weights$arm)
  arm_code <- as.integer(weights$arm)[rows]

  kinds <- c("weight", "weight_trunc")
  results <- .tte_rd_sg_with_seed(seed, function() {
    counts <- .tte_rd_sg_counts(levels(person))
    return(lapply(seq_along(arms), function(a) {
      own <- which(arm_code == a)
      return(.tte_ccw_arm(
        weights[rows[own]],
        code[own],
        nlevels(person),
        n_week,
        kinds,
        counts,
        n_boot
      ))
    }))
  })
  names(results) <- arms

  risks <- contrasts <- draws <- list()
  for (kind in kinds) {
    by_arm <- lapply(results, function(x) return(x[[kind]]))
    draws[[kind]] <- lapply(by_arm, function(x) return(x$boot))
    for (a in arms) {
      risks[[length(risks) + 1L]] <- data.table::data.table(
        kind = kind,
        arm = a,
        weeks = seq_len(n_week),
        by_arm[[a]]$point,
        results[[a]]$persons
      )
    }
    # Each arm against each earlier one: never first, then the shorter minima.
    for (a in seq_along(arms)[-1L]) {
      for (b in seq_len(a - 1L)) {
        same_until <- if (b == 1L) {
          0L
        } else {
          panel$min_weeks[b - 1L] - panel$period_width
        }
        contrast <- .tte_ccw_contrast(
          by_arm[[a]],
          by_arm[[b]],
          same_until,
          conf_level
        )
        contrasts[[length(contrasts) + 1L]] <- data.table::data.table(
          kind = kind,
          arm = arms[a],
          reference = arms[b],
          secondary = b > 1L,
          contrast
        )[horizons]
      }
    }
  }
  return(list(
    risks = data.table::rbindlist(risks),
    contrasts = data.table::rbindlist(contrasts),
    draws = draws
  ))
}

# The rows of `weights` that the risks need. It stops on a horizon that no entry
# period allows, and on an arm without a row.
.tte_ccw_risk_rows <- function(weights, panel, horizons, full_horizon) {
  planned_end <- panel$trials$planned_end
  n_week <- max(horizons)
  if (min(horizons) < 1L || n_week > max(planned_end)) {
    stop(
      "The horizons MUST be from 1 to ",
      max(planned_end),
      " weeks, the longest follow-up of an entry period.",
      call. = FALSE
    )
  }
  rows <- which(weights$week < n_week)
  if (full_horizon) {
    rows <- rows[planned_end[weights$trial[rows]] >= n_week]
  }
  absent <- setdiff(
    levels(weights$arm),
    as.character(unique(weights$arm[rows]))
  )
  if (length(absent) > 0L) {
    stop(
      "No woman is at risk in the arm(s) ",
      paste(absent, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  return(rows)
}

# The risks and the replicates of one arm, for each kind of weight. `x` has the
# rows of the arm, and `person` the number of the woman of each row.
.tte_ccw_arm <- function(x, person, n_person, n_week, kinds, counts, n_boot) {
  at <- x$week + 1L
  sums <- lapply(stats::setNames(nm = kinds), function(kind) {
    w <- x[[kind]]
    events <- function(indicator) {
      return(.tte_risk_event_list(w * indicator, TRUE, person, at))
    }
    # A woman can have several trials in one arm, so her weights add up.
    total <- data.table::data.table(person, at, w)[,
      list(w = sum(w)),
      by = list(person, at)
    ]
    den <- matrix(0, n_person, n_week)
    den[cbind(total$person, total$at)] <- total$w
    return(list(
      num = events(x$outcome),
      num_death = events(x$death),
      den = den
    ))
  })
  empty <- matrix(NA_real_, n_boot, n_week)
  boot <- lapply(sums, function(s) return(list(risk = empty, death = empty)))
  for (first in seq.int(1L, n_boot, by = .RD_BOOT_BATCH)) {
    index <- seq.int(first, min(first + .RD_BOOT_BATCH - 1L, n_boot))
    mult <- unname(counts(index))
    for (kind in kinds) {
      drawn <- .rd_surv_batch(mult, sums[[kind]])
      boot[[kind]]$risk[index, ] <- drawn$risk
      boot[[kind]]$death[index, ] <- drawn$risk_death
    }
  }
  one <- matrix(1L, 1L, n_person)
  out <- lapply(stats::setNames(nm = kinds), function(kind) {
    point <- .rd_surv_batch(one, sums[[kind]])
    return(list(
      point = data.table::data.table(
        risk = point$risk[1L, ],
        risk_death = point$risk_death[1L, ]
      ),
      boot = list(
        risk = boot[[kind]]$risk,
        risk_death = boot[[kind]]$death
      ),
      num = sums[[kind]]$num,
      num_death = sums[[kind]]$num_death
    ))
  })
  # A woman counts once, at her first event in any of her trials.
  events <- which(x$outcome == 1L)
  events <- events[order(at[events])]
  first_event <- at[events][!duplicated(person[events])]
  present <- unique(data.table::data.table(person, at))
  out$persons <- data.table::data.table(
    persons_at_risk = tabulate(present$at, n_week),
    persons_with_event = cumsum(tabulate(first_event, n_week))
  )
  return(out)
}

# Arm `a` against arm `b`, in each week.
.tte_ccw_contrast <- function(a, b, same_until, conf_level) {
  difference <- function(x, y) {
    d <- x - y
    d[which(abs(d) < .RD_ZERO)] <- 0
    return(d)
  }
  n_week <- nrow(a$point)
  rd <- .tte_rd_bounds(
    difference(a$boot$risk, b$boot$risk),
    conf_level,
    a,
    b,
    n_week
  )
  death <- .tte_rd_bounds(
    difference(a$boot$risk_death, b$boot$risk_death),
    conf_level,
    a,
    b,
    n_week,
    events = "num_death",
    zero_status = "zero-death arm"
  )
  none <- .tte_rd_no_event(a$num, b$num, n_week)
  ratio <- .tte_risk_ratio(
    a$point$risk,
    b$point$risk,
    a$boot$risk,
    b$boot$risk,
    none$intervention,
    none$comparator,
    conf_level
  )
  out <- data.table::data.table(
    weeks = seq_len(n_week),
    risk = a$point$risk,
    risk_reference = b$point$risk,
    rd = difference(a$point$risk, b$point$risk),
    rd_lo = rd$rd_lo,
    rd_hi = rd$rd_hi,
    interval_status = rd$interval_status,
    rr = ratio$rr,
    rr_lo = ratio$rr_lo,
    rr_hi = ratio$rr_hi,
    rr_status = ratio$rr_status,
    rd_death = difference(a$point$risk_death, b$point$risk_death),
    rd_death_lo = death$rd_lo,
    rd_death_hi = death$rd_hi,
    rd_death_status = death$interval_status
  )
  same <- which(out$weeks <= same_until)
  bounds <- c("rd_lo", "rd_hi", "rr_lo", "rr_hi", "rd_death_lo", "rd_death_hi")
  status <- c("interval_status", "rr_status", "rd_death_status")
  data.table::set(out, same, bounds, NA_real_)
  data.table::set(
    out,
    same,
    status,
    paste("same strategy until week", same_until)
  )
  return(out)
}
