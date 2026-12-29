# TTE terms

Use these definitions to interpret the classes, panels and files in a
target trial emulation (TTE).

## Data levels

A skeleton from
[`create_skeleton()`](https://papadopoulos-lab.github.io/swereg/reference/create_skeleton.md)
holds weekly rows during the study. The [skeleton
pipeline](https://papadopoulos-lab.github.io/swereg/articles/skeleton-pipeline.md)
adds registry data and writes batches as `.qs2` files.

| `data_level` | What a row represents |
|:---|:---|
| `"person_week"` | One person in one ISO week before enrollment |
| `"trial"` | One follow-up interval of a person-trial, or a part of it after a split |

`TTEEnrollment$new()` with `ratio` expands person-weeks to trial panels.
The Andersen-Gill counting-process format also supports time-varying Cox
models and weighted Poisson regression.

## Time axes

See [time
terms](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#time-terms)
for the three axes, their relationship and their roles in each model.

- `period_id` identifies a skeleton week’s calendar period before
  enrollment and a follow-up interval’s period afterwards.
  `.assign_period_ids()` uses a fixed calendar origin.
- `enrollment_period_id` identifies the trial for the comparator draw.
  It is a key in the attrition table and in the comparator counts from
  `$get_matching()`.
- `tstart` (`design$tstart_var`) and `tstop` delimit the row. A
  [confounder
  change](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#confounder-changes)
  can start a row within an interval. A stop can shorten the last row.

## Classes

- `TTEDesign$new()` defines the reusable column mapping for person id,
  treatment, outcomes, confounders and time. It holds no trial data.
- `TTEEnrollment` combines a data.table, design and workflow state for
  trials with common eligibility. R6 methods can update the object by
  reference and return `invisible(self)` for chaining.
- `TTEPlan` stores skeleton paths and design parameters and runs the
  stages for the ETT grid.

## ETT grid

TTE names the method and class prefix. An emulated target trial (ETT) is
one row of `plan$ett`. Count ETTs, for example “12 ETTs”. Call the
approach TTE.

| Field | Meaning |
|:---|:---|
| `enrollment_id` | ETTs sharing age group, treatment, eligibility, confounders and enrollment panels. They differ by outcome or follow-up duration. |
| `ett_id` | Unique sequential id from `$add_one_ett()`, for example `ETT00001`. Each enrollment, outcome and horizon combination has separate PP and ITT panels. |

The enrollment workers use `plan$enrollment_spec(i)`, a list including
`design` (`TTEDesign`), `enrollment_id`, `age_range` and `n_threads`.
See [the
stages](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md)
for the two loops.

## Weights

Inverse probability of treatment weighting (IPW) adjusts for baseline
confounding. `$s2_ipw()` computes `ipw` once per enrollment.
Per-protocol inverse probability of censoring weighting (IPCW-PP)
addresses switching and loss to follow-up. `$s4_prepare_for_analysis()`
constructs the time-varying product `ipcw_pp` per ETT and retains its
three factors.

| Factor | Indicator | Risk set |
|:---|:---|:---|
| `ipcw_pp_time_zero` | `deviation_time_zero` | The logistic model uses `$time_zero_deviation`, including every person-trial under follow-up at time zero. Immediate deviation leaves no PP row. |
| `ipcw_pp_loss` | `censor_loss` | Rows without an outcome or competing death. Both precede loss. |
| `ipcw_pp_deviation` | `censor_deviation` | Rows in the loss model without loss, because a person who is not observed cannot be seen to deviate. |

For a cause without censoring in its risk set,
`$ipcw_formulas[[stratum]][[cause]]` records `fitted = FALSE` and the
reason. Its factor is 1. See [censoring
weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#censoring-weights).

A competing death comes from `death_var` in a week without the outcome.
That row has `event_death = 1`, `event = 0` and `censor_loss = 0`.

[Truncation](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#truncation)
winsorises extreme weights to reduce variance. The original remains
intact.

- `$s3_truncate_weights()` writes `ipw_trunc` from `ipw`, by default at
  the 1st and 99th percentiles.
- `$s4_prepare_for_analysis()` writes `analysis_weight_pp` as
  `ipw * ipcw_pp`. It fixes the limits of `analysis_weight_pp_trunc` at
  the 1st and 99th percentiles.

## File naming

The plan directory holds these files by default. The prefix identifies
the project.

| Column in `plan$ett` | Pattern | Contents |
|:---|:---|:---|
| `file_raw` | `{prefix}_raw_{enrollment_id}.qs2` | s1 before imputation |
| `file_imp` | `{prefix}_imp_{enrollment_id}.qs2` | s1 after imputation, fill and IPW |
| `file_analysis` | `{prefix}_analysis_{ett_id}.qs2` | s2 per-protocol (PP) |
| `file_analysis_itt` | `{prefix}_analysis_itt_{ett_id}.qs2` | s2 intention-to-treat (ITT) |

## Variable prefixes

Grid values in generation and analysis loops use `x_`, for example
`x_outcome`, `x_follow_up` and `x_file_analysis`. See [row-dependent and
row-independent
variables](https://papadopoulos-lab.github.io/swereg/articles/skeleton-concept.html#variable-prefixes)
for `rd_` and `ri_`.

## Analysis types

See [Analysis
options](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#analysis-options)
for estimands and weights, including [as-treated
analysis](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#as-treated-analysis).

## Minimum-events rule

See the [minimum-events
rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#minimum-events-rule)
for follow-up years, expected events, reportable horizons and [withheld
estimates](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#withheld-estimates).

## Enrollment period width

See [Enrollment
periods](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#enrollment-periods),
[Qualification at time
zero](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#qualification-at-time-zero)
and [Protocol
deviation](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation).

## The comparator draw

See [Comparator
draw](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#comparator-draw)
and the [comparison with
papers](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#enrollment-and-trial-construction).
