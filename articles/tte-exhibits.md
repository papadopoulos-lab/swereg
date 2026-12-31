# Figures and tables of a study

`$export_tables()` writes `results.qs2`. A study declares its figures
and tables from that file, without the plan. This article lists the
functions and shows the two files that
[writeit](https://github.com/raubreywhite/writeit) reads.

## The exhibits

A data function takes the results object first and then the selection.
It returns raw numbers. A second function draws or formats them. No
function writes a file.

| Exhibit | Data | Figure or table |
|----|----|----|
| Flow of persons and person-trials | [`tteplan_flow_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_data.md) | [`tteplan_flow_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_plot.md) |
| Baseline characteristics | [`tteplan_table1_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1_data.md) | [`tteplan_table1()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1.md) |
| Cumulative risk | [`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md) | [`tteplan_risk_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_plot.md) |
| Forest plot | [`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md) | [`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md) |
| Table of estimates | [`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md) | [`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md) |
| Comparisons that were not estimated | [`tteplan_not_estimated_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_not_estimated_data.md) | [`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md) |
| Protocol adherence | [`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md) | [`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md) |
| Feasibility by year | [`tteplan_feasibility_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_data.md) | [`tteplan_feasibility_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_table.md) |
| Target trial protocol | [`tteplan_protocol_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_data.md) | [`tteplan_protocol_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_table.md) |
| Study variables | [`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md) | [`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md) |

## The selection

The flow, the baseline characteristics, the risk curves, the protocol
and the variables default to `study$primary_result` of the
[specification](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-study-question-and-reporting-choices).
The other defaults are:

- Estimates: the outcomes of `study$reporting`, its comparisons with the
  role `main` or `negative_control`, and the follow-up and estimand of
  the primary result.
- Feasibility: every comparison with the outcome and follow-up of the
  primary result.
- Adherence: every comparison with stored counts, at weeks 13 and 26 and
  each multiple of 52.
- Comparisons that were not estimated: every trial and stored estimand,
  with truncated weights.

Give an argument for another selection.
[`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md)
stops if a requested comparison has no stored estimate, and names it.
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md)
stops if a comparison lacks a requested week, and
[`tteplan_feasibility_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_data.md)
if a trial lacks a requested estimand. If you give `follow_up` without
`enrollments`, the feasibility table says for which comparisons that
follow-up is not planned.

`rows` selects estimates that differ in several choices. This example
puts three analyses of the primary comparison in one forest plot:

``` r
swereg::tteplan_estimates_data(
  results,
  rows = data.frame(
    label = c("Per protocol", "Intention to treat", "Untruncated weights"),
    estimand = c("pp", "itt", "pp"),
    weights = c("truncated", "truncated", "untruncated")
  )
)
```

## The two files of a study

`manuscript/blocks.R` declares each exhibit:

``` r
blocks <- list(
  flow = writeit::block(
    function(results) return(swereg::tteplan_flow_data(results)),
    figure = writeit::figure(
      "fig_1_flow",
      function(x) return(swereg::tteplan_flow_plot(x)),
      width = 7,
      height = 9.3
    )
  ),
  baseline = writeit::block(
    function(results) {
      return(swereg::tteplan_table1_data(
        results,
        weighting = c("before", "after")
      ))
    },
    format = "baseline_table",
    table = writeit::table_sheet("tab_1_baseline")
  )
)
```

`manuscript/formatters.R` holds one function per table. The words for
the levels of a variable belong there:

``` r
baseline_table <- function(x) {
  return(swereg::tteplan_table1(
    x,
    level_labels = list(rd_region = c(north = "North", south = "South"))
  ))
}
```

A forest plot is 10 inches wide, and its height follows from the rows.
Its attribute `figure_size` gives both, for the arguments `width` and
`height` of
[`writeit::figure()`](https://www.rwhite.no/writeit/reference/figure.html).
About 25 rows of one line fit on a landscape page.

## Withheld estimates

The [minimum-events
rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#withheld-estimates)
decides which estimates a study reports. The data hold `NA` for a
withheld estimate, and `status` and `reason` explain it. The events and
rates stay. The risk is missing after the reportable horizon.
`results.qs2` itself holds no withheld number.

An [exempt
comparison](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#exemption)
keeps its estimates. `judge_exempt = TRUE` applies the rule to it and to
each of its subgroup levels. If the rule withholds the comparison, it
withholds every level too. Otherwise each level needs its own stored
decision. The function stops without one, for example on a file from
before swereg 27.3.54.

## Arms

The data have one row per arm, with `arm`, `arm_name`, `reference` and
`arm_order`. Estimates have one row per contrast, with `arm` and
`reference_arm`. The functions accept more than two arms with one
reference, as
[clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.html#how-to-read-the-results)
has. For that design,
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md)
has no rows, and the flow gives the reasons to leave each arm. The
estimates of subgroup levels need a comparison of two arms.

## Before a run

[`tteplan_check_documents()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_documents.md)
writes the planned [study
documents](https://papadopoulos-lab.github.io/swereg/articles/tte-methods-sap.html#the-files-that-swereg-writes)
with invented counts and keeps no file. Call it in s0, so that a text
that cannot be written stops before the computation.
