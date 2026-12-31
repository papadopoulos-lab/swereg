# Draw the flow of persons and person-trials as a grob

The function draws
[`tteplan_flow_diagram()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_diagram.md)
as an image, because
[`writeit::figure()`](https://www.rwhite.no/writeit/reference/figure.html)
accepts no DiagrammeR graph. It needs the packages DiagrammeR,
DiagrammeRsvg and rsvg. The text is made to have 7 points or more in an
image 7 inches wide. Declare the figure with the proportions of
`figure_size`, because another height makes the text smaller.

## Usage

``` r
tteplan_flow_plot(data, label_width = 76, pixels = 3000)
```

## Arguments

- data:

  The data of
  [`tteplan_flow_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_data.md),
  with any number of arms. Rows of the kind `leaving` give the clones
  that left each arm for one reason, in `n_arm`.

- label_width:

  The characters in a line of the box with the exclusions. A larger
  value makes the diagram wider, and its text smaller on the page.

- pixels:

  The width of the image.

## Value

A grob. Its attribute `figure_size` holds the width of 7 inches and the
height that belongs to it.

## See also

[`tteplan_flow_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_data.md),
[`vignette("tte-exhibits")`](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md).

Other tte_exhibits:
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md),
[`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md),
[`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md),
[`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md),
[`tteplan_feasibility_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_data.md),
[`tteplan_feasibility_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_table.md),
[`tteplan_flow_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_data.md),
[`tteplan_not_estimated_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_not_estimated_data.md),
[`tteplan_protocol_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_data.md),
[`tteplan_protocol_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_table.md),
[`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md),
[`tteplan_select_ett()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_select_ett.md),
[`tteplan_table1_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1_data.md),
[`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md),
[`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md)

## Examples

``` r
arms <- data.frame(
  arm = c("a", "b", "c"), arm_name = c("First", "Second", "Control"),
  reference = c(FALSE, FALSE, TRUE), arm_order = 1:3
)
steps <- data.frame(
  step = c("start", "age"), step_order = 1:2, kind = c("start", "exclusion"),
  label = c("Before exclusions", "Outside of age range"),
  detail = c("", "45 - 60 years"), inclusion = c(FALSE, TRUE),
  n_persons = c(600000, 500000), n_person_trials = c(900000, 750000),
  change_persons = c(NA, 100000), change_person_trials = c(NA, 150000)
)
d <- merge(steps, arms)
d$n_arm <- d$n_person_trials / 3
d$change_arm <- d$change_person_trials / 3
if (all(vapply(
  c("DiagrammeR", "DiagrammeRsvg", "rsvg"), requireNamespace, NA,
  quietly = TRUE
))) {
  g <- tteplan_flow_plot(d)
}
```
