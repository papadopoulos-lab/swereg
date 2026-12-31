# Draw the flow of persons and person-trials

The diagram shows stored counts after each step. The overall person
count is separate because a person can enter several arms or periods.

## Usage

``` r
tteplan_flow_diagram(data, labels = NULL)
```

## Arguments

- data:

  One row per step in display order, with `step`, `n_persons` and
  `n_person_trials`. For arm A, supply person-trials in `n_A` and
  optional distinct persons in `persons_A`. Use the same prefixes for
  the other arms. The steps `analysis_dataset_itt` and
  `analysis_dataset` use the plan labels for intention-to-treat and
  per-protocol analysis. The rows of
  [`tteplan_flow_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_data.md)
  also work, and they need no `labels`.

- labels:

  A character vector of labels named by arm, in display order. The plan
  supplies a list with `arms` and its study labels for the detailed
  CONSORT diagram.

## Value

A DiagrammeR graph, or `NULL` for an empty flow.

## See also

[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md),
[`vignette("tte-workflow")`](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md).

Other tte_plan:
[`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md),
[`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md),
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md),
[`tteplan_check_documents()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_documents.md),
[`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md),
[`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md),
[`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md),
[`tteplan_risk_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_plot.md),
[`tteplan_table1()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1.md)

## Examples

``` r
if (requireNamespace("DiagrammeR", quietly = TRUE)) {
  arms <- c(C = "Control", A = "First", B = "Second")
  d <- data.frame(
    step = c("Eligible", "Enrolled"),
    n_persons = c(55, 44), n_person_trials = c(90, 60),
    n_C = c(50, 20), n_A = 20, n_B = 20
  )
  g <- tteplan_flow_diagram(d, arms)
}

# Eligible and excluded person-trials form an exhaustive partition.
home <- tempfile()
dir.create(home)
code <- file.path(home, "blocks.R")
writeLines(c(
  "blocks <- list(flow = writeit::block(",
  "  fn = function(x) return(flow_counts(x)), format = 'flow',",
  "  parts = list(n = 'n', total = 'total', part = 'step',",
  "               levels = c('Eligible', 'Excluded'))))"
), code)
analysis <- file.path(home, "analysis.R")
writeLines("flow_counts <- function(x) return(x$flow)", analysis)
counts <- data.frame(step = c("Eligible", "Excluded"), n = c(7, 3), total = 10)
results <- file.path(home, "input.qs2")
writeit::write_results(
  list(flow = counts), results, "v001",
  c(analysis.R = unname(tools::md5sum(analysis)))
)
writeit::make_blocks(results, code, file.path(home, "blocks.qs2"), home)
```
