```{r setup, message = FALSE}
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
library(swereg)
library(data.table)

PW <- 4L # period_width
FU <- 12L # follow_up_time

# Sixteen consecutive weeks, starting on an enrollment period boundary.
tte_weeks <- function(n = 16L) {
  wk <- cstime::dates_by_isoyearweek$isoyearweek
  idx <- seq_along(wk)
  s <- which(wk >= "2020-01" & (idx - 1L) %% PW == 0L)[1]
  return(wk[s:(s + n - 1L)])
}
weeks <- tte_weeks()

# One woman, one row per week.
#
# `arm_weeks` is the treatment column, week by week. `TRUE` is the
# intervention, `FALSE` is the comparator, and `NA` is neither arm.
# `discordant_fu`, `event_fu` and `absent_fu` name 1-indexed FOLLOW-UP weeks.
# Follow-up week `f` is the interval `[f - 1, f)`, so its right edge is `f`.
tte_person <- function(id, arm_weeks, discordant_fu = integer(0),
                       event_fu = integer(0), event_entry = integer(0),
                       absent_fu = integer(0)) {
  n <- length(weeks)
  fu <- seq_len(n) - PW
  assigned <- any(arm_weeks[seq_len(PW)] %in% TRUE)
  on_tx <- rep(assigned, n)
  on_tx[fu %in% discordant_fu] <- !assigned
  d <- data.table(
    id = id,
    isoyearweek = weeks,
    exposed = arm_weeks,
    eligible = seq_len(n) <= PW,
    outcome = (fu %in% event_fu) | (seq_len(n) %in% event_entry),
    on_tx = on_tx,
    age = 50 + pmin(seq_len(n), PW + 1L)
  )
  .tte_keep <- which(!(fu %in% absent_fu))
  return(d[.tte_keep])
}

# Concordant fillers, so the propensity model has rows to fit.
tte_fillers <- function(ni = 8L, nc = 12L) {
  n <- length(weeks)
  rbindlist(list(
    rbindlist(lapply(seq_len(ni), function(i) {
      tte_person(paste0("FI", i), rep(TRUE, n))
    })),
    rbindlist(lapply(seq_len(nc), function(i) {
      tte_person(paste0("FC", i), rep(FALSE, n))
    }))
  ))
}

tte_design <- function(ik = 0L, ck = 0L, admin = NULL) {
  TTEDesign$new(
    person_id_var = "id",
    treatment_var = "exposed",
    time_treatment_var = "on_tx",
    eligible_var = "eligible",
    observed_var = list(sentinel = "row_presence"),
    outcome_vars = "outcome",
    confounder_vars = "age",
    follow_up_time = FU,
    period_width = PW,
    intervention_tolerance_weeks = ik,
    comparator_tolerance_weeks = ck,
    admin_censor_isoyearweek = admin
  )
}

tte_enroll <- function(d, design, ratio = 2, seed = 4) {
  TTEEnrollment$new(
    data = copy(d), design = design,
    ratio = ratio, seed = seed, extra_cols = "isoyearweek"
  )
}

n <- length(weeks)
```
