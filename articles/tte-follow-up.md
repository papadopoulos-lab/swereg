# Follow-up

Which weeks contribute person-time, and what happens when an outcome,
death or censoring falls in the same week? Follow-up starts at the
[landmark](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#qualification-at-time-zero),
after the enrollment period.

The intention-to-treat analogue compares the arms as assigned,
regardless of subsequent treatment. The per-protocol analysis compares
sustained strategies and uses censoring weights to adjust for selection.

## Follow-up intervals

Each enrolled person-trial is split into follow-up intervals of the same
width as the enrollment period. Their number is the horizon divided by
the width, rounded up. The first interval opens at time zero, and the
last one ends at the horizon. Follow-up time counts weeks from time
zero.

The example uses the [enrollment
skeleton](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#enrollment-periods).
The first four ISO weeks determine the arm. Twelve weeks remain for
follow-up. The initial tolerance is zero in both arms.

``` r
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

The enrollment period ends in ISO week 2020-07. Follow-up starts in ISO
week 2020-08.

![The four-week enrollment period precedes twelve weeks of follow-up.
Neither arm tolerates a week off its
strategy.](tte-follow-up_files/figure-html/timeline-1.png)

Figure 1. Enrollment and follow-up for the first trial. The last ISO
week is included.

### Person-time

A row covers `[tstart, tstop)`. The stop excludes the week that starts
there. The duration `person_weeks = tstop - tstart` MUST NOT include an
extra week.

Follow-up week `f` spans `[f - 1, f)`. WHOLE completes all three
intervals.

``` r
whole <- rbindlist(list(tte_person("WHOLE", rep(TRUE, 16L)), tte_fillers()))
tte_enroll(whole, tte_design())$data[
  id == "WHOLE"
][order(tstart), .(enrollment_period_id, period_id, tstart, tstop, person_weeks)]
#>    enrollment_period_id period_id tstart tstop person_weeks
#>                   <int>     <int>  <int> <int>        <int>
#> 1:                 1566      1567      0     4            4
#> 2:                 1566      1568      4     8            4
#> 3:                 1566      1569      8    12            4
```

The intervals `[0, 4)`, `[4, 8)` and `[8, 12)` contribute four weeks
each. For inclusive week labels 1 through 4, `4 - 1 + 1` gives four.
Adding one to each half-open duration would silently inflate the
denominator of a rate from 12 to 15 person-weeks.

### Confounder changes

Each interval contributes one row until a confounder changes. A change
from the preceding week starts a new row in the week of the change. Both
rows keep the same `period_id`.

Splitting an interval changes no count of outcomes, deaths, losses,
deviations, persons, person-trials or person-weeks. A row `[a, b)` holds
the same values in weeks `a` through `b - 1`.

During follow-up the loss and deviation models use updated confounders,
the start of the row and its calendar period. The time-zero model uses
the last week before time zero from `$confounders_before_time_zero`.

DX receives a diagnosis in follow-up week 3 and stops treatment in week
8.

``` r
dx <- rbindlist(list(tte_person("DX", rep(TRUE, n), discordant_fu = 8:12), tte_fillers()))
data.table::set(dx, j = "sick", value = dx$id == "DX" & dx$isoyearweek >= weeks[PW + 3L])
dx_design <- tte_design()
dx_design$confounder_vars <- c("age", "sick")
split <- tte_enroll(dx, dx_design)
split$data[id == "DX"][order(tstart), .(period_id, tstart, tstop, sick, weeks_to_protocol_deviation)]
#>    period_id tstart tstop   sick weeks_to_protocol_deviation
#>        <int>  <int> <int> <lgcl>                       <int>
#> 1:      1567      0     2  FALSE                           7
#> 2:      1567      2     4   TRUE                           7
#> 3:      1568      4     8   TRUE                           7
#> 4:      1569      8    12   TRUE                           7
split$split_report
#>    confounder rows_before rows_after rows_split splits
#>        <char>       <num>      <num>      <num>  <num>
#> 1:        age          63         64          0      0
#> 2:       sick          63         64          1      1
```

DX contributes `[0, 2)` without the diagnosis and `[2, 4)` with it. The
deviation at boundary 7 uses information through week 7. A new diagnosis
in week 8 would start a row at the stop. The analysis would discard that
row. Even with exact registry dates, the weekly skeleton cannot
establish which came first.

No censoring model includes lagged treatment. Given the same model
inputs, repeated nonadherence over several months looks like a first
lapse. The model uses one row for up to `period_width` weeks. An outcome
late in a row takes the weight at the start of that row. See
[limitations](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#limitations).

## Outcomes

The protocol names a primary outcome. Each outcome is a weekly
indicator. swereg analyses each combination of enrollment, outcome and
horizon separately.

[Qualification](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#outcomes-before-entry)
excludes outcomes during enrollment. Follow-up counts the first
occurrence of the selected outcome from time zero.

The risk of an outcome is its cumulative incidence. Death without the
outcome is a competing event, and loss to follow-up censors follow-up.

## Stops and ties

For each person-trial, compare these exclusive boundaries.

| Boundary | Cause |
|----|----|
| `weeks_to_event` | First outcome at or after time zero |
| `weeks_to_death` | Death without the outcome |
| `weeks_to_loss` | First week without observation after time zero, including a gap or the end of the record |
| `weeks_to_protocol_deviation` | Protocol deviation under the per-protocol estimand only |
| `weeks_to_admin_end` | End of the administrative week |
| `follow_up` | End of the requested follow-up |

The end of the record (`weeks_to_record_end`) and a gap
(`weeks_to_observation_gap`) can both set the loss boundary. The weekly
calculations assume that the design declares `observed_var`. The
specification also requires
[`death_var`](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-death-column).
The skeleton MUST retain the week of death from any cause.

The earliest boundary ends follow-up. If boundaries coincide, apply the
following rules in order.

1.  Count the outcome. The row has no censoring.
2.  Count a death without the outcome as a competing event. The row has
    no censoring.
3.  The administrative end or the horizon completes follow-up. A loss or
    a deviation on the same week does not censor.
4.  Label the stop as loss, because a person who is not observed cannot
    be seen to deviate.

Outcomes and deaths stop follow-up at the end of their week. An outcome
and a death in one week therefore share a boundary.

After qualification, the recorded death still counts if observation ends
at death, even if that week alone lacks observation. If observation
stops earlier, follow-up ends at that loss and the later death does not
count. With all-cause mortality as the outcome, there is no competing
death.

A deviation stops per-protocol follow-up at the start of its week. It
precedes a death in that week and prevents it from counting. This
requires an observed treatment assessment. swereg does not assess
deviation in a week marked unobserved.

`$s4_prepare_for_analysis()` keeps the rows before the stop and drops
later rows. Its private method `s5_prepare_outcome()` shortens the last
contributing row to the exact stop. That row records the event or
censoring and contributes person-time only before the boundary.

The examples check timing only. The helper suppresses warnings from
separation in these small samples.

``` r
# The fixtures are small, so the censoring models separate and warn. That
# warning is about the toy data and not about a boundary.
tte_prepare <- function(trial, estimand = "pp") {
  suppressWarnings({
    trial$s2_ipw(stabilize = TRUE)
    trial$s4_prepare_for_analysis(
      outcome = "outcome", follow_up = FU, estimand = estimand,
      estimate_ipcw_pp_with_gam = FALSE
    )
  })
  trial$data
}
```

### An event near a deviation

SAME_WEEK and WEEK_BEFORE both deviate in week 6 with zero tolerance.
Their outcomes occur in weeks 6 and 5 respectively.

``` r
tie <- rbindlist(list(
  tte_person("SAME_WEEK", rep(TRUE, n), discordant_fu = 6L, event_fu = 6L),
  tte_person("WEEK_BEFORE", rep(TRUE, n), discordant_fu = 6L, event_fu = 5L),
  tte_fillers()
))
events <- tte_prepare(tte_enroll(tie, tte_design(ik = 0L)))
events[
  id %chin% c("SAME_WEEK", "WEEK_BEFORE")
][order(id, tstart), .(id, tstart, tstop, person_weeks, event, censor_this_period)]
#>             id tstart tstop person_weeks event censor_this_period
#>         <char>  <int> <int>        <int> <int>              <int>
#> 1:   SAME_WEEK      0     4            4     0                  0
#> 2:   SAME_WEEK      4     5            1     0                  1
#> 3: WEEK_BEFORE      0     4            4     0                  0
#> 4: WEEK_BEFORE      4     5            1     1                  0
stopifnot(
  events[id == "SAME_WEEK", sum(event)] == 0,
  events[id == "WEEK_BEFORE", sum(event)] == 1
)
```

For SAME_WEEK, the deviation at boundary 5 precedes the event at
boundary 6. The event does not count and `censor_this_period` is 1. For
WEEK_BEFORE both boundaries equal 5. The event counts and
`censor_this_period` is 0.

### The last row

Each stop is exact to the week, even inside an interval. A trial whose
time zero falls after the administrative week contributes no follow-up.

EVENT7 has the outcome in week 7. GONE has records through week 10.

``` r
clip <- rbindlist(list(tte_person("EVENT7", rep(TRUE, n), event_fu = 7L), tte_fillers()))
tte_prepare(tte_enroll(clip, tte_design()))[
  id == "EVENT7"
][order(tstart), .(tstart, tstop, person_weeks, event, weeks_to_event)]
#>    tstart tstop person_weeks event weeks_to_event
#>     <int> <int>        <int> <int>          <int>
#> 1:      0     4            4     0              7
#> 2:      4     7            3     1              7
```

``` r
gone <- rbindlist(list(tte_person("GONE", rep(TRUE, n), absent_fu = 11:12), tte_fillers()))
tte_prepare(tte_enroll(gone, tte_design()))[
  id == "GONE"
][order(tstart), .(tstart, tstop, person_weeks, event, weeks_to_loss)]
#>    tstart tstop person_weeks event weeks_to_loss
#>     <int> <int>        <int> <int>         <int>
#> 1:      0     4            4     0            10
#> 2:      4     8            4     0            10
#> 3:      8    10            2     0            10
```

The event in `[6, 7)` shortens `[4, 8)` to three weeks. EVENT7
contributes seven weeks in total and GONE contributes ten. Rounding to
the end of each interval would give eight and twelve respectively.

### Administrative end

The administrative week counts in full.
[`difftime()`](https://rdrr.io/r/base/difftime.html) counts the weeks
between the ends of the baseline and administrative weeks. Add one to
that difference to obtain the exclusive boundary.

``` r
adm <- rbindlist(list(tte_person("ADM", rep(TRUE, n)), tte_fillers()))
tte_prepare(tte_enroll(adm, tte_design(admin = weeks[10])))[
  id == "ADM"
][order(tstart), .(tstart, tstop, person_weeks, weeks_to_admin_end)]
#>    tstart tstop person_weeks weeks_to_admin_end
#>     <int> <int>        <int>              <int>
#> 1:      0     4            4                  6
#> 2:      4     6            2                  6
```

ADM enters in skeleton week 5 and the administrative week is 10. The
boundary is `10 - 5 + 1 = 6`. The rows contribute four and two weeks. A
six-week horizon also stops at six, even with four-week intervals.

## Protocol deviation

swereg reads `time_treatment_var` each week. A week is discordant if the
treatment differs from the assigned strategy, including a value outside
both arms. `NA` is discordant in both arms.

Each arm allows `k` consecutive discordant weeks. A concordant week
resets the count. Week `k + 1` of a run of consecutive discordant weeks
marks a deviation.

A deviation stops per-protocol follow-up at the start of the first
discordant week beyond the tolerance of the arm. That week is not
per-protocol follow-up, so an outcome in it or later does not count,
even in the same interval.

Only weeks from time zero contribute to the run. An absent week breaks
it. A treatment deviation never stops follow-up under the
intention-to-treat analogue.

A tolerance of zero stops follow-up at the first switch, as in [Danaei
et al. (2013, p. 77)](https://doi.org/10.1177/0962280211403603).
`TrialEmulation` uses `expand_until_switch()` to retain the rows before
the first switch ([Su et al. 2024](https://arxiv.org/abs/2402.12083)).

### Switch and return

The four intervention person-trials differ only in the timing of
discordant weeks. The calendar grid does not alter
`weeks_to_protocol_deviation`.

``` r
dev <- rbindlist(list(
  tte_person("SWITCH_3_4", rep(TRUE, n), discordant_fu = c(3L, 4L)),
  tte_person("RETURN_2", rep(TRUE, n), discordant_fu = 2L),
  tte_person("RETURN_2_3", rep(TRUE, n), discordant_fu = c(2L, 3L)),
  tte_person("LATE_9", rep(TRUE, n), discordant_fu = 9L),
  tte_fillers()
))
boundary <- function(ik) {
  unique(tte_enroll(dev, tte_design(ik = ik))$data[
    id %like% "_",
  ][!id %like% "^F", .(id, weeks_to_protocol_deviation)])
}
merge(boundary(0L), boundary(1L), by = "id", suffixes = c("_tol0", "_tol1"))
#> Key: <id>
#>            id weeks_to_protocol_deviation_tol0 weeks_to_protocol_deviation_tol1
#>        <char>                            <int>                            <int>
#> 1:     LATE_9                                8                               NA
#> 2:   RETURN_2                                1                               NA
#> 3: RETURN_2_3                                1                                2
#> 4: SWITCH_3_4                                2                                3
```

With zero tolerance, RETURN_2 stops at boundary 1, the start of week 2.
Allowing one week keeps RETURN_2 and LATE_9 under follow-up. For
RETURN_2_3 the second discordant week starts at boundary 2. A run that
never reaches `k + 1` weeks causes no deviation, even if follow-up ends
during the run.

### Tolerance by arm

Use the protocol to set `intervention_tolerance_weeks` and
`comparator_tolerance_weeks` independently. Each takes a non-negative
whole number and defaults to zero. A short treatment gap for an
initiator can reflect dispensing practice. For a comparator, initiation
can define entry into the other strategy.

``` r
asym <- rbindlist(list(
  tte_person("INT", rep(TRUE, n), discordant_fu = c(2L, 3L)),
  tte_person("CMP", rep(FALSE, n), discordant_fu = c(2L, 3L)),
  tte_fillers()
))
unique(tte_enroll(asym, tte_design(ik = 0L, ck = 3L))$data[
  id %chin% c("INT", "CMP"), .(id, exposed, weeks_to_protocol_deviation)
])
#>        id exposed weeks_to_protocol_deviation
#>    <char>  <lgcl>                       <int>
#> 1:    CMP   FALSE                          NA
#> 2:    INT    TRUE                           1
```

Both differ from their assigned strategy in weeks 2 and 3. INT stops at
boundary 1 with zero tolerance. CMP stays under follow-up with three
weeks of tolerance.

### Loss to follow-up

A gap is a week without observation between two observed weeks. Both
estimands stop at the start of the first absent week. No tolerance
applies. An outcome in that week or later never counts, even in the same
interval.

GAP lacks week 5 and has the outcome in week 7. The intervention arm
allows three consecutive discordant weeks.

``` r
gap <- rbindlist(list(
  tte_person("GAP", rep(TRUE, n), absent_fu = 5L, event_fu = 7L),
  tte_fillers()
))
gap_trial <- tte_enroll(gap, tte_design(ik = 3L))
unique(gap_trial$data[
  id == "GAP", .(id, weeks_to_observation_gap, weeks_to_protocol_deviation)
])
#>        id weeks_to_observation_gap weeks_to_protocol_deviation
#>    <char>                    <int>                       <int>
#> 1:    GAP                        4                          NA
rbind(
  data.table(estimand = "pp", tte_prepare(tte_enroll(gap, tte_design(ik = 3L)), "pp")[
    id == "GAP", .(tstart, tstop, person_weeks, event)
  ]),
  data.table(estimand = "itt", tte_prepare(tte_enroll(gap, tte_design(ik = 3L)), "itt")[
    id == "GAP", .(tstart, tstop, person_weeks, event)
  ])
)
#>    estimand tstart tstop person_weeks event
#>      <char>  <int> <int>        <int> <int>
#> 1:       pp      0     4            4     0
#> 2:      itt      0     4            4     0
```

Both estimands stop at boundary 4, before the outcome in the same
interval. `weeks_to_protocol_deviation` is missing because loss to
follow-up differs from missing treatment in an observed week. A later
return cannot restore follow-up.

For an enrolled panel in memory with `observed_var` but no
`weeks_to_observation_gap`, `s5_prepare_outcome()` warns that a later
outcome may count. Run `$s1_generate_enrollments_and_ipw()` again to
restore the column.

## Analysis sets

SWITCH stops treatment in week 5 with zero tolerance.

``` r
sw <- rbindlist(list(
  tte_person("SWITCH", rep(TRUE, n), discordant_fu = 5:12), tte_fillers()
))
rbind(
  data.table(estimand = "pp", tte_prepare(tte_enroll(sw, tte_design()), "pp")[
    id == "SWITCH", .(tstart, tstop, person_weeks)
  ]),
  data.table(estimand = "itt", tte_prepare(tte_enroll(sw, tte_design()), "itt")[
    id == "SWITCH", .(tstart, tstop, person_weeks)
  ])
)
#>    estimand tstart tstop person_weeks
#>      <char>  <int> <int>        <int>
#> 1:       pp      0     4            4
#> 2:      itt      0     4            4
#> 3:      itt      4     8            4
#> 4:      itt      8    12            4
```

SWITCH contributes four weeks per protocol and twelve under intention to
treat.

The per-protocol censoring weight accounts for loss, deviation during
follow-up and deviation at time zero. The first two models use the
shortened rows. The third uses `$time_zero_deviation`, including
person-trials that retain no row.

Only zero tolerance permits deviation at time zero. ZERO differs from
the assigned arm from the first follow-up week.

``` r
zs <- rbindlist(list(
  tte_person("ZERO", rep(TRUE, n), discordant_fu = 1:12),
  tte_person("SWITCH", rep(TRUE, n), discordant_fu = 5:12),
  tte_fillers()
))
trial <- tte_enroll(zs, tte_design())
out <- tte_prepare(trial, "pp")
out[id %in% c("ZERO", "SWITCH"), .(id, tstart, tstop, censor_loss, censor_deviation)]
#>        id tstart tstop censor_loss censor_deviation
#>    <char>  <int> <int>       <int>            <int>
#> 1: SWITCH      0     4           0                1
trial$time_zero_deviation[,
  .(person_trials = .N, deviate_at_time_zero = sum(deviation_time_zero)),
  keyby = exposed
]
#> Key: <exposed>
#>    exposed person_trials deviate_at_time_zero
#>     <lgcl>         <int>                <int>
#> 1:   FALSE            12                    0
#> 2:    TRUE            10                    1
```

SWITCH has `censor_deviation = 1` on the last row. Loss would give
`censor_loss = 1`. ZERO remains in the enrolled and intention-to-treat
sets but has no per-protocol row. See [Censoring
weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#censoring-weights)
for the three risk sets.

The attrition sheet and CONSORT diagram report “Deviated from assigned
strategy at time zero” by arm. The diagram puts that box between
enrollment and the per-protocol analysis set. A separate box above it
counts entries with no follow-up because the administrative period
already ended.

Follow-up and outcomes correspond to TARGET items 6d, 7d, 6e and 7e. The
package tests `test-interval-convention.R` and `test-competing-death.R`
check the exclusive boundaries where an inclusive stop gives a different
result.
