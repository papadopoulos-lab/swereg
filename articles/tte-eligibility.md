# Eligibility and enrollment

Who enters each trial, and when does swereg assign treatment? swereg
checks weekly eligibility, assigns an arm and checks observation and
outcomes before it samples comparators. Each enrollment of a person in a
trial is one person-trial.

## Enrollment periods

swereg schedules one trial per enrollment period. The specification MUST
set `period_width` to a whole number of weeks, at least 1.
`TTEDesign$new()` defaults to 4 weeks. The same width sets the planned
follow-up intervals.

Time zero is a landmark: the first week after the end of the enrollment
period. A person enters the trial only if they reach that week under
observation and have no enrollment outcome inside the enrollment period.

Use `period_width = 1` for a decision at a single time point. Consider a
wider period for gradual initiation.

| Width | Maximum wait from recruitment to time zero | Consequence over the same study period |
|----|----|----|
| 1 week | 1 week | More trials and a larger panel |
| 4 weeks | 4 weeks | Fewer trials and less computation |

The example uses a skeleton with one row per person per ISO week. Four
weeks of enrollment precede twelve weeks of follow-up. Only the first
period allows recruitment. The same skeleton illustrates
[follow-up](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.md).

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

### Calendar boundaries

The calendar starts at ISO week `1900-01`. A week index `w` is its
position in
[`cstime::dates_by_isoyearweek`](https://rdrr.io/pkg/cstime/man/dates_by_isoyearweek.html)
minus one. Its period is `w %/% period_width`. Period `b` starts at
`b * period_width` and ends just before `(b + 1) * period_width`. That
next boundary is time zero for trial `b`.

``` r
period_of <- function(w) {
  (match(w, cstime::dates_by_isoyearweek$isoyearweek) - 1L) %/% PW
}
data.table(
  isoyearweek = weeks[1:8],
  study_a_from_week_1 = period_of(weeks[1:8]),
  study_b_from_week_3 = c(NA, NA, period_of(weeks[3:8]))
)
#>    isoyearweek study_a_from_week_1 study_b_from_week_3
#>         <char>               <int>               <int>
#> 1:     2020-04                1566                  NA
#> 2:     2020-05                1566                  NA
#> 3:     2020-06                1566                1566
#> 4:     2020-07                1566                1566
#> 5:     2020-08                1567                1567
#> 6:     2020-09                1567                1567
#> 7:     2020-10                1567                1567
#> 8:     2020-11                1567                1567
```

The example starts at week index 6264 in period 1566. Follow-up begins
at index 6268 in period 1567. Study B starts two weeks later than study
A. Its first period has only two weeks, but the next period starts on
the same date in both studies.

## Eligibility criteria

swereg assesses eligibility each week. It applies the study range of ISO
years, global inclusion criteria, enrollment-specific inclusion
criteria, global exclusions and enrollment-specific exclusions, in that
order.

Each enrollment can add at most one age range and one range of ISO
years. Its years MUST fall within the study range. If an enrollment
period crosses a year boundary, only weeks in range can recruit.
Follow-up can continue beyond that range.

A look-back window ends before the current week. It counts calendar ISO
weeks, including weeks without a record. An annual record covers every
ISO week of its year. A lifetime look-back includes all earlier weeks.

The separate exclusion window `lifetime_before_and_after_baseline` uses
the entire record. A later event can exclude a person from every trial.
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
refuses this window on an outcome variable. See [What each rule
computes](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#what-each-rule-computes).

### Washout

The protocol defines new use. A finite washout excludes a week while the
preceding window contains the specified treatment value. A lifetime
washout checks the entire earlier history for that value. It defines a
never-user at entry. Once treatment starts, that person cannot enter a
later trial.

A 104-week washout approximates the two years in [Danaei et al. (2013,
section 3.2.1)](https://pmc.ncbi.nlm.nih.gov/articles/PMC3613145/). The
exclusion ends when the window no longer includes treatment.

Without a washout, otherwise eligible prevalent users can enter the
intervention arm in successive trials. After they stop treatment, they
can enter as comparators.

That design rarely answers a question about starting treatment.
[`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)
warns if no washout covers the intervention. A prevalent week is an
intervention week after earlier use by the same person. Coverage
requires a rule that excludes every prevalent week.

A parent treatment column can cover a subtype. A rule on the correct
column with the wrong value can fail. The check uses weekly records in
the first batch only and can miss a later counterexample.

## Treatment strategies

The protocol names one intervention value and one comparator value in a
weekly treatment column. Other values belong to neither arm. If two
treatments start in the same week, the protocol MUST specify how to code
that week. One value cannot record both, and a washout sees only earlier
weeks.

## Assignment procedures

swereg first keeps the eligible weeks with an arm value in the
enrollment period. A candidate person-trial with no such week is
ineligible for that trial. One retained week on the intervention assigns
the person to that arm. If all retained weeks have the comparator value,
swereg assigns the person to the comparator arm.

A missing treatment value drops that week from arm assignment. It does
not prevent comparator assignment in another eligible week. Both
`no_prior_value` and `only_prior_value` ignore missing treatment values
in earlier weeks. See [missing treatment during
follow-up](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation)
for the different rule after entry.

Consider a lifetime washout on both A (intervention) and B (comparator).
Neither treatment appears before week 1.

| Week | Treatment | Eligible | Why                          |
|------|-----------|----------|------------------------------|
| 1    | B         | yes      | no earlier week holds A or B |
| 2    | missing   | no       | week 1 holds B               |
| 3    | A         | no       | week 1 holds B               |
| 4    | A         | no       | week 1 holds B               |

Only week 1 qualifies. The first start remains eligible because the
window excludes the current week. Starting A later in the period leaves
the person in the comparator arm. With these washouts, the first start
determines the arm without a separate rule for successive starts.

### Recruiting week

The recruiting week is the first eligible week with an arm value. swereg
reads baseline confounders there in both arms. Recruitment can precede
initiation if an eligible comparator week comes first. A rule based
solely on initiation would give no recruiting week for a non-initiator.

EARLY takes the intervention from week 1. LATE has missing treatment in
weeks 1 and 2 and starts in week 3. The artificial age increases each
week until time zero so the values identify the weeks.

``` r
three <- rbindlist(list(
  tte_person("EARLY", rep(TRUE, n)),
  tte_person("LATE", c(NA, NA, rep(TRUE, n - 2L))),
  tte_person("CMP1", rep(FALSE, n)),
  tte_fillers()
))
tte_enroll(three, tte_design())$data[
  id %chin% c("EARLY", "LATE", "CMP1") & tstart == 0
][order(id), .(id, exposed, enrollment_period_id, period_id, .tte_entry__age, age)]
#> Key: <id, period_id>
#>        id exposed enrollment_period_id period_id .tte_entry__age   age
#>    <char>  <lgcl>                <int>     <int>           <num> <num>
#> 1:   CMP1   FALSE                 1566      1567              51    55
#> 2:  EARLY    TRUE                 1566      1567              51    55
#> 3:   LATE    TRUE                 1566      1567              53    55
```

In this example, recruitment coincides with initiation.
`.tte_entry__age` is 51 for EARLY and 53 for LATE. Both have `age = 55`
at time zero. `$s2_ipw()` and `$table1()` read the entry values. See
[confounder
changes](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#confounder-changes)
for the values used during follow-up.

`enrollment_period_id` identifies the trial and `period_id` identifies
the calendar period during follow-up. At `tstart = 0`, `period_id`
equals `enrollment_period_id + 1`.

## Qualification at time zero

Arm assignment precedes qualification, so the attrition table can show
both arms. Eligibility stays a baseline property. A new-user exclusion
can make an initiator ineligible after initiation. Requiring eligibility
again at time zero could remove the entire intervention arm.

### Observation

Each enrollment MUST declare `observed_var`.
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
refuses a specification without it.

- `observed_var: {column: rd_observed}` names a logical person-week
  column. It MUST be `TRUE` at time zero.
- `observed_var: {sentinel: row_presence}` asserts that a row exists
  exactly when the person was under observation. Use it only after you
  remove every unobserved week.

swereg cannot verify that assertion. A column that is `TRUE` on every
retained row cannot describe absent weeks. If the data end before time
zero, nobody qualifies for that trial.

### Outcomes before entry

The check includes every occurrence of every outcome in
`design$outcome_vars`, even when the analysis concerns only one outcome.
One enrollment supplies the same person-trials for all its outcomes.

An event in week `w` excludes the candidate for period `b` when
`w %/% period_width == b`. The check uses weekly `isoyearweek` values.
An annual `YYYY-**` record before `isoyear_min` has no week index and
cannot exclude anyone at this step.

An outcome before the enrollment period excludes the person only where
an eligibility criterion says so. The window of that criterion sets how
far back it reads. An outcome in the time-zero week is a follow-up
event. Enrollment contributes neither follow-up nor immortal time.

W and K start treatment in week 4. Only W has the outcome in week 2.

``` r
qual <- rbindlist(list(
  tte_person("W", c(NA, NA, NA, rep(TRUE, 13L)), event_entry = 2L),
  tte_person("K", c(NA, NA, NA, rep(TRUE, 13L))),
  tte_fillers()
))
tq <- tte_enroll(qual, tte_design())
qualified <- sort(unique(tq$data[id %chin% c("W", "K")]$id))
stopifnot(identical(qualified, "K"))
qualified
#> [1] "K"
tq$landmark_attrition[is.na(enrollment_period_id)]
#>    enrollment_period_id n_persons n_person_trials n_intervention n_comparator
#>                   <int>     <int>           <int>          <int>        <int>
#> 1:                   NA        22              22             10           12
#> 2:                   NA        22              22             10           12
#> 3:                   NA        21              21              9           12
#>              criterion
#>                 <char>
#> 1: landmark_candidates
#> 2:   landmark_observed
#> 3: landmark_event_free
```

Only K qualifies. If follow-up started at the beginning of the period,
W’s outcome would precede initiation in the intervention arm. The
CONSORT step “Event in the enrollment period” accounts for W. The counts
for `landmark_candidates`, `landmark_observed` and `landmark_event_free`
are cumulative.

If the plan specifies `rare_condition_rule`, s1 then excludes
person-trials with an excluded condition at recruitment.

## Comparator draw

The draw is seeded incidence density sampling without replacement. It is
stratified by the `period_width`-week enrollment period, and not by the
week. The draw reads no other variable. It attaches no comparator to an
intervention person-trial, so it forms no matched set, and no later step
conditions on one.

All intervention person-trials that remain after the eligibility,
landmark and rare-condition checks enter the trial. The draw takes
`comparator_to_intervention_ratio` times that period’s count of
remaining intervention person-trials as its target, rounded to a whole
number. If fewer comparators remain, swereg takes all of them.

The specification MUST supply `comparator_to_intervention_ratio` and
`seed` in `treatment.implementation`.
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
stops if either is absent. The seed makes the draw reproducible.

The target is two comparators for one intervention person-trial (2:1).
CBAD has an outcome in enrollment week 2. Does that leave enough
comparators for I1?

``` r
one_int <- rbindlist(list(
  tte_person("I1", rep(TRUE, n)),
  tte_person("CBAD", rep(FALSE, n), event_entry = 2L),
  tte_fillers(ni = 0L, nc = 2L)
))
m <- tte_enroll(one_int, tte_design(), ratio = 2)
m$data[tstart == 0, .N, by = exposed][order(exposed)]
#>    exposed     N
#>     <lgcl> <int>
#> 1:   FALSE     2
#> 2:    TRUE     1
enrolled <- sort(unique(m$data$id))
stopifnot(identical(enrolled, c("FC1", "FC2", "I1")))
enrolled
#> [1] "FC1" "FC2" "I1"
```

CBAD drops out before sampling. Both remaining comparators enter. The
figure varies the number available for the same target.

![One intervention person-trial calls for two comparators. The draw
takes two of three, or one of
one.](tte-eligibility_files/figure-html/sampling-1.png)

Figure 1. Two draws without replacement. The ratio gives the target
number of comparators per intervention person-trial. Each arrow marks a
selected comparator.

Within one period, recruiting weeks can differ by up to
`period_width - 1` weeks. A person can be an intervention individual in
one trial and a comparator individual in another. A comparator remains
available for later draws while eligible. See [Matched
sets](https://papadopoulos-lab.github.io/swereg/articles/tte-matched-sets.md)
for repeated copies of one person.

Inverse probability of treatment weighting adjusts the drawn sample for
the enrollment period and the confounders at recruitment. Sampling
limits computation on large registries but can cost precision. See
[Treatment
weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#treatment-weights).

An alternative is to keep all eligible non-initiators and use treatment
weights alone for baseline adjustment. Keeping everyone can improve
precision at greater computational cost. Matching on the estimated
propensity score adds complexity and can improve balance.

[Hernan et
al. (2008)](https://pmc.ncbi.nlm.nih.gov/articles/PMC3731075/) and
Danaei et al. (2013, section 4.1) compared initiators with
non-initiators and adjusted outcome models for baseline confounders.
Danaei et al. also adjusted for propensity score categories. In a
separate sensitivity analysis they matched on the propensity score
within each trial (p. 87).

## What the landmark changes

Both the intention-to-treat and per-protocol estimands concern people
who survive to time zero under observation without an outcome during
enrollment. Neither estimates effects for people who die or have such an
outcome during enrollment. [Dafni
(2011)](https://doi.org/10.1161/CIRCOUTCOMES.110.957951) describes
survival conditional on group membership at the landmark.

[Anderson et al. (1983)](https://doi.org/10.1200/JCO.1983.1.11.710)
showed that the usual survival comparison by tumor response favors
responders. This bias can give the false impression that response
prolongs survival. A landmark analysis classifies patients by response
at a fixed time and measures survival from that time.

[Caniglia et al. (2023)](https://doi.org/10.1097/EDE.0000000000001601)
found substantial immortal time bias when later antibiotic initiation
defined exposure. Antibiotics appeared protective against preterm
delivery. Even classification over days 1 to 7 can leave residual bias
when follow-up starts on day 1. A shorter period can reduce that bias in
their design. Here, classification ends before follow-up, so a narrower
period shortens the wait without addressing that source of bias.

The enrollment period allows initiation at different times before
follow-up. A grace period would allow initiation after assignment
without a deviation. The sequential design has neither a grace period
nor cloning.
[Clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.md)
has clones.

[Hernan et al. (2016, section
4.4)](https://doi.org/10.1016/j.jclinepi.2016.04.014) explain how one
person can satisfy both strategies during a grace period. [Hernan
(2018)](https://doi.org/10.1136/bmj.k182) describes three steps. The
analyst clones people across strategies, censors clones at deviation and
applies inverse probability weights to adjust for selection.

[Maringe et al. (2020)](https://doi.org/10.1093/ije/dyaa057) describe
five steps. They specify the trial and eligibility criteria, clone
patients and define censoring and survival times. They then estimate
weights for informative censoring and analyse the weighted data.

swereg also omits dynamic regimes such as starting within a fixed time
after a covariate first crosses a threshold ([Cain et
al. 2010](https://doi.org/10.2202/1557-4679.1212)).

## Reporting and sources

Eligibility, strategies and assignment correspond to TARGET items 6a to
6c and 7a to 7c ([Cashin et
al. 2025](https://doi.org/10.1001/jama.2025.13350)). [Hernan and Robins
(2016)](https://doi.org/10.1093/aje/kwv254) describe how observational
data can emulate the target randomized trial. [Hernan et
al. (2008)](https://doi.org/10.1097/EDE.0b013e3181875e61) classified
eligible women by initiation of hormone therapy in sequential trials.

Danaei G, Garcia Rodriguez LA, Cantero OF, Logan R, Hernan MA.
[Observational data for comparative effectiveness research: an emulation
of randomised trials of statins and primary prevention of coronary heart
disease](https://doi.org/10.1177/0962280211403603). *Stat Methods Med
Res.* 2013;22(1):70-96.

Caniglia EC, Zash R, Fennell C, et al. [Emulating Target Trials to Avoid
Immortal Time Bias – An Application to Antibiotic Initiation and Preterm
Delivery](https://doi.org/10.1097/EDE.0000000000001601). *Epidemiology.*
2023;34(3):430-438.
