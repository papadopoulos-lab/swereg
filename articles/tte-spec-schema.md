# The specification schema

Use this reference to choose YAML keys, check what each rule computes
and diagnose a rejected specification.

## Why the schema exists

[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
rejects undeclared paths. Otherwise, a misplaced restriction could
silently leave a cohort unrestricted. Both the reader and the key tables
use `.TTE_SPEC_SCHEMA` in `R/tteplan_spec_schema.R`.

## How a key path is written

Starting at `$`, append `/<key>` per mapping and `[]` for any sequence
index. One path covers every element. For example,
`$/enrollments[]/treatment` accepts different `implementation` keys from
outcomes or confounders.

## The two key classes

``` r
schema <- swereg:::.TTE_SPEC_SCHEMA

rows <- do.call(rbind, lapply(names(schema), function(context) {
  node <- schema[[context]]
  keys <- list(
    consumed = node[["consumed"]],
    metadata = node[["metadata"]]
  )
  data.frame(
    context = context,
    key = unlist(keys, use.names = FALSE),
    class = rep(names(keys), lengths(keys)),
    stringsAsFactors = FALSE
  )
}))
rows <- rows[order(rows$context, rows$key), ]

# Wrap a path in backticks. A bare `$` opens inline maths in a pipe table, and
# pandoc then merges the cells it spans.
as_code <- function(x) paste0("`", x, "`")

knitr::kable(
  as.data.frame(table(rows$class), stringsAsFactors = FALSE),
  col.names = c("class", "key paths")
)
```

| class    | key paths |
|:---------|----------:|
| consumed |       159 |
| metadata |         9 |

swereg reads `consumed` keys and accepts `metadata` without reading its
values. It rejects other keys, including retired names, without a
separate list.

### Why one class is not enough

Accepting only keys that swereg reads would exclude these decisions for
human readers.

``` r
meta <- rows[rows$class == "metadata", ]
knitr::kable(
  data.frame(context = as_code(meta$context), key = as_code(meta$key)),
  row.names = FALSE
)
```

| context | key |
|:---|:---|
| `$/standing_methods` | `admin_censoring` |
| `$/standing_methods` | `comparator_to_intervention_ratio_default` |
| `$/standing_methods` | `matching_ratio_default` |
| `$/standing_methods/admin_censoring` | `handling` |
| `$/standing_methods/admin_censoring` | `note` |
| `$/standing_methods/comparator_to_intervention_ratio_default` | `handling` |
| `$/standing_methods/comparator_to_intervention_ratio_default` | `note` |
| `$/standing_methods/matching_ratio_default` | `handling` |
| `$/standing_methods/matching_ratio_default` | `note` |

## Every declared key path

The schema covers 168 paths in 43 mapping contexts.

``` r
knitr::kable(
  data.frame(
    context = as_code(rows$context),
    key = as_code(rows$key),
    class = rows$class
  ),
  row.names = FALSE
)
```

| context | key | class |
|:---|:---|:---|
| `$` | `admin_censoring_isoyearweek` | consumed |
| `$` | `confounders` | consumed |
| `$` | `death_var` | consumed |
| `$` | `enrollments` | consumed |
| `$` | `exclusion_criteria` | consumed |
| `$` | `feasibility_follow_up_weeks` | consumed |
| `$` | `follow_up` | consumed |
| `$` | `inclusion_criteria` | consumed |
| `$` | `min_expected_events_per_arm_per_year` | consumed |
| `$` | `open_questions` | consumed |
| `$` | `outcomes` | consumed |
| `$` | `period_width` | consumed |
| `$` | `rare_condition_rule` | consumed |
| `$` | `standing_methods` | consumed |
| `$` | `study` | consumed |
| `$` | `subgroups` | consumed |
| `$` | `target_trial` | consumed |
| `$/confounders[]` | `categories` | consumed |
| `$/confounders[]` | `codes` | consumed |
| `$/confounders[]` | `implementation` | consumed |
| `$/confounders[]` | `name` | consumed |
| `$/confounders[]` | `rationale` | consumed |
| `$/confounders[]/implementation` | `computed` | consumed |
| `$/confounders[]/implementation` | `source_variable` | consumed |
| `$/confounders[]/implementation` | `variable` | consumed |
| `$/confounders[]/implementation` | `window` | consumed |
| `$/enrollments[]` | `additional_exclusion` | consumed |
| `$/enrollments[]` | `additional_inclusion` | consumed |
| `$/enrollments[]` | `comparator_tolerance_weeks` | consumed |
| `$/enrollments[]` | `design` | consumed |
| `$/enrollments[]` | `family` | consumed |
| `$/enrollments[]` | `id` | consumed |
| `$/enrollments[]` | `intervention_tolerance_weeks` | consumed |
| `$/enrollments[]` | `minimum_events_rule_exempt` | consumed |
| `$/enrollments[]` | `name` | consumed |
| `$/enrollments[]` | `observed_var` | consumed |
| `$/enrollments[]` | `treatment` | consumed |
| `$/enrollments[]/additional_exclusion[]` | `implementation` | consumed |
| `$/enrollments[]/additional_exclusion[]` | `name` | consumed |
| `$/enrollments[]/additional_exclusion[]` | `rationale` | consumed |
| `$/enrollments[]/additional_exclusion[]/implementation` | `computed` | consumed |
| `$/enrollments[]/additional_exclusion[]/implementation` | `source_variable` | consumed |
| `$/enrollments[]/additional_exclusion[]/implementation` | `type` | consumed |
| `$/enrollments[]/additional_exclusion[]/implementation` | `value` | consumed |
| `$/enrollments[]/additional_exclusion[]/implementation` | `window` | consumed |
| `$/enrollments[]/additional_inclusion[]` | `implementation` | consumed |
| `$/enrollments[]/additional_inclusion[]` | `max` | consumed |
| `$/enrollments[]/additional_inclusion[]` | `min` | consumed |
| `$/enrollments[]/additional_inclusion[]` | `name` | consumed |
| `$/enrollments[]/additional_inclusion[]` | `rationale` | consumed |
| `$/enrollments[]/additional_inclusion[]` | `type` | consumed |
| `$/enrollments[]/additional_inclusion[]/implementation` | `computed` | consumed |
| `$/enrollments[]/additional_inclusion[]/implementation` | `source_variable` | consumed |
| `$/enrollments[]/additional_inclusion[]/implementation` | `type` | consumed |
| `$/enrollments[]/additional_inclusion[]/implementation` | `value` | consumed |
| `$/enrollments[]/additional_inclusion[]/implementation` | `variable` | consumed |
| `$/enrollments[]/additional_inclusion[]/implementation` | `window` | consumed |
| `$/enrollments[]/observed_var` | `column` | consumed |
| `$/enrollments[]/observed_var` | `sentinel` | consumed |
| `$/enrollments[]/treatment` | `arms` | consumed |
| `$/enrollments[]/treatment` | `description` | consumed |
| `$/enrollments[]/treatment` | `implementation` | consumed |
| `$/enrollments[]/treatment` | `name` | consumed |
| `$/enrollments[]/treatment` | `regimes` | consumed |
| `$/enrollments[]/treatment/arms` | `comparator` | consumed |
| `$/enrollments[]/treatment/arms` | `intervention` | consumed |
| `$/enrollments[]/treatment/implementation` | `comparator_to_intervention_ratio` | consumed |
| `$/enrollments[]/treatment/implementation` | `comparator_value` | consumed |
| `$/enrollments[]/treatment/implementation` | `intervention_value` | consumed |
| `$/enrollments[]/treatment/implementation` | `seed` | consumed |
| `$/enrollments[]/treatment/implementation` | `variable` | consumed |
| `$/enrollments[]/treatment/regimes[]` | `id` | consumed |
| `$/enrollments[]/treatment/regimes[]` | `min_weeks` | consumed |
| `$/enrollments[]/treatment/regimes[]` | `name` | consumed |
| `$/exclusion_criteria[]` | `implementation` | consumed |
| `$/exclusion_criteria[]` | `name` | consumed |
| `$/exclusion_criteria[]` | `rationale` | consumed |
| `$/exclusion_criteria[]/implementation` | `computed` | consumed |
| `$/exclusion_criteria[]/implementation` | `source_variable` | consumed |
| `$/exclusion_criteria[]/implementation` | `type` | consumed |
| `$/exclusion_criteria[]/implementation` | `value` | consumed |
| `$/exclusion_criteria[]/implementation` | `window` | consumed |
| `$/follow_up[]` | `label` | consumed |
| `$/follow_up[]` | `only_enrollments` | consumed |
| `$/follow_up[]` | `weeks` | consumed |
| `$/inclusion_criteria` | `criteria` | consumed |
| `$/inclusion_criteria` | `isoyears` | consumed |
| `$/inclusion_criteria/criteria[]` | `implementation` | consumed |
| `$/inclusion_criteria/criteria[]` | `name` | consumed |
| `$/inclusion_criteria/criteria[]` | `rationale` | consumed |
| `$/inclusion_criteria/criteria[]` | `type` | consumed |
| `$/inclusion_criteria/criteria[]/implementation` | `computed` | consumed |
| `$/inclusion_criteria/criteria[]/implementation` | `source_variable` | consumed |
| `$/inclusion_criteria/criteria[]/implementation` | `type` | consumed |
| `$/inclusion_criteria/criteria[]/implementation` | `value` | consumed |
| `$/inclusion_criteria/criteria[]/implementation` | `window` | consumed |
| `$/outcomes[]` | `description` | consumed |
| `$/outcomes[]` | `implementation` | consumed |
| `$/outcomes[]` | `name` | consumed |
| `$/outcomes[]` | `role` | consumed |
| `$/outcomes[]/implementation` | `variable` | consumed |
| `$/rare_condition_rule` | `candidates` | consumed |
| `$/rare_condition_rule` | `decided_by` | consumed |
| `$/rare_condition_rule` | `min_n` | consumed |
| `$/standing_methods` | `admin_censoring` | metadata |
| `$/standing_methods` | `calendar_time` | consumed |
| `$/standing_methods` | `comparator_to_intervention_ratio_default` | metadata |
| `$/standing_methods` | `matching_ratio_default` | metadata |
| `$/standing_methods/admin_censoring` | `handling` | metadata |
| `$/standing_methods/admin_censoring` | `note` | metadata |
| `$/standing_methods/calendar_time` | `handling` | consumed |
| `$/standing_methods/calendar_time` | `note` | consumed |
| `$/standing_methods/comparator_to_intervention_ratio_default` | `handling` | metadata |
| `$/standing_methods/comparator_to_intervention_ratio_default` | `note` | metadata |
| `$/standing_methods/matching_ratio_default` | `handling` | metadata |
| `$/standing_methods/matching_ratio_default` | `note` | metadata |
| `$/study` | `background` | consumed |
| `$/study` | `description` | consumed |
| `$/study` | `design` | consumed |
| `$/study` | `implementation` | consumed |
| `$/study` | `primary_result` | consumed |
| `$/study` | `principal_investigator` | consumed |
| `$/study` | `registration` | consumed |
| `$/study` | `reporting` | consumed |
| `$/study` | `research_question` | consumed |
| `$/study` | `title` | consumed |
| `$/study/implementation` | `conf_level` | consumed |
| `$/study/implementation` | `date` | consumed |
| `$/study/implementation` | `project_prefix` | consumed |
| `$/study/implementation` | `status` | consumed |
| `$/study/implementation` | `version` | consumed |
| `$/study/primary_result` | `enrollment` | consumed |
| `$/study/primary_result` | `estimand` | consumed |
| `$/study/primary_result` | `outcome` | consumed |
| `$/study/primary_result` | `weeks` | consumed |
| `$/study/registration` | `contributors` | consumed |
| `$/study/registration` | `ethics` | consumed |
| `$/study/registration` | `license` | consumed |
| `$/study/registration` | `osf_form` | consumed |
| `$/study/registration` | `prior_access` | consumed |
| `$/study/registration` | `prior_decisions` | consumed |
| `$/study/registration` | `statement` | consumed |
| `$/study/registration` | `status` | consumed |
| `$/study/registration` | `subjects` | consumed |
| `$/study/registration` | `tags` | consumed |
| `$/study/reporting` | `comparisons` | consumed |
| `$/study/reporting` | `omissions` | consumed |
| `$/study/reporting` | `outcomes` | consumed |
| `$/study/reporting/omissions[]` | `id` | consumed |
| `$/study/reporting/omissions[]` | `reason` | consumed |
| `$/study/reporting/omissions[]` | `type` | consumed |
| `$/subgroups[]` | `implementation` | consumed |
| `$/subgroups[]` | `name` | consumed |
| `$/subgroups[]/implementation` | `variable` | consumed |
| `$/target_trial` | `analysis_plan` | consumed |
| `$/target_trial` | `assignment_procedure` | consumed |
| `$/target_trial` | `causal_contrast` | consumed |
| `$/target_trial` | `eligibility_criteria` | consumed |
| `$/target_trial` | `follow_up_period` | consumed |
| `$/target_trial` | `outcome` | consumed |
| `$/target_trial` | `treatment_strategies` | consumed |
| `$/target_trial/analysis_plan` | `specification` | consumed |
| `$/target_trial/assignment_procedure` | `specification` | consumed |
| `$/target_trial/causal_contrast` | `specification` | consumed |
| `$/target_trial/eligibility_criteria` | `specification` | consumed |
| `$/target_trial/follow_up_period` | `specification` | consumed |
| `$/target_trial/outcome` | `specification` | consumed |
| `$/target_trial/treatment_strategies` | `specification` | consumed |

## The study question and reporting choices

Supply [document
sources](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.html#document-sources)
separately at plan construction. The YAML file cannot establish which
classifier built the exposure data.

You MAY omit the study text and reporting choices for computation. For
study documents, keep `study.title` and `study.implementation.version`
and supply these fields under `study`.

``` yaml
study:
  background: "Two strategies may differ in their effect on event risk."
  research_question: "Which strategy lowers risk at one year?"
  primary_result:
    enrollment: "01"
    outcome: osd_a__osd_b
    weeks: 52
    estimand: pp
  reporting:
    comparisons:
      "01": main
      "02": sensitivity
      "03": negative_control
    outcomes: [osd_a__osd_b, osd_b]
    omissions:
      - type: outcome
        id: osd_b
        reason: "The question concerns the combined outcome."
  registration:
    status: "Unregistered"
    statement: "We did not register this study."
    contributors: ["A. Author", "B. Author"]
    ethics: "Approval does not apply to synthetic data."
    license: "CC BY"
    subjects: ["Epidemiology"]
    tags: ["Synthetic", "Example"]
    prior_access: "No prior access."
    prior_decisions: "No prior decisions."
```

Use plain text without markup. The limits are 150 words for `background`
and 50 for `research_question`. The reader counts words with
[`org::words_per_file()`](https://www.rwhite.no/org/reference/words_per_file.html).
Each registration field MUST give an answer, even when the item does not
apply. For a study that will not be registered on OSF, set
`osf_form: false`. swereg then writes no OSF form, and `license`,
`subjects`, `tags`, `prior_access` and `prior_decisions` are not needed.
Contributors, subjects and tags MAY each list several values.

Supply `primary_result` and `reporting` together. The primary result
MUST use an included `main` comparison, an included outcome and either
`pp` or `itt`. Its weeks MUST match exactly one study horizon assigned
to that comparison. A feasibility horizon alone does not qualify.

Assign each enrollment ID a role of `main`, `sensitivity` or
`negative_control`. Quote IDs with leading zeros. List each outcome once
by its combined variable, the trial grid’s `outcome_var`. For example,
`[osd_a, osd_b]` gives `osd_a__osd_b`, distinct from `osd_b` alone.

The report includes every listed comparison and outcome unless
`omissions` names it. Keep omitted IDs in their lists. Give each
omission a type (`comparison` or `outcome`), an ID and a reason.

## The design keys

The specification MUST set both top-level keys. s0 takes them from YAML
alone and does not check the week against the skeleton.

``` yaml
period_width: 4
admin_censoring_isoyearweek: "2025-01"
```

- `period_width` sets enrollment and follow-up interval width in weeks.
  Use one integer of at least 1.
- `admin_censoring_isoyearweek` includes the named week. Use one
  `YYYY-WW` string with week 01 to 53. Keep any optional
  `$/standing_methods/admin_censoring` note consistent.

For missing or invalid values, the reader stops with both keys, each
problem and the example. The checker
([`tteplan_check_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_spec.md))
reports that message once as `read_error` at `$`.

## The death column

Top-level `death_var` MUST name one logical column, TRUE in the week of
death from any cause. Keep that row. Otherwise swereg misses the death.
Death without the outcome competes with it. See [Stops and
ties](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#stops-and-ties).

``` yaml
death_var: rd_death_any_cause
```

- For missing or invalid names the reader stops and shows the required
  line. The checker repeats it once as `death_var` at `$/death_var`.
- [`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)
  checks the first skeleton file. s1 checks each file and names
  failures. Both reject absent or nonlogical columns and missing values
  outside `is_isoyear == TRUE`.
- Stored stops depend on this key. `$reload_spec()` refuses changes.
  Rebuild from s0 through s3.

## Open questions

Optionally list study GitHub issue numbers (integers 1 to 2147483647).
Record the question, responsible person and answer there.

``` yaml
open_questions: [12, 15]
```

The reader warns `2 open question(s) in spec: #12, #15`. Empty or absent
lists give no warning. Invalid entries stop the read and the message
names them. Write `[12]` for a single issue.

## The global inclusion container

`inclusion_criteria` accepts only `isoyears` and `criteria`. Each
criterion MUST declare one type at the level shown below. The reader
refuses other types or both levels together.

``` yaml
inclusion_criteria:
  isoyears: [2010, 2023]
  criteria:
    - name: "Recorded gender dysphoria diagnosis"
      rationale: "The study population is people with the diagnosis"
      type: has_event
      implementation:
        source_variable: osd_f64
        window: lifetime_before_baseline
```

### How it differs from a per-enrollment `additional_inclusion`

`inclusion_criteria` and `exclusion_criteria` apply globally. Only
enrollments accept `additional_inclusion` and `additional_exclusion`,
each local to that enrollment. The reader rejects
`$/inclusion_criteria/additional_inclusion`.

|  | `inclusion_criteria$criteria` | `enrollments[]$additional_inclusion` |
|:---|:---|:---|
| path | `$/inclusion_criteria/criteria[]` | `$/enrollments[]/additional_inclusion[]` |
| types on the criterion | `has_event` | `has_event`, `age_range`, `isoyear_range` |
| types under `implementation:` | `no_prior_value`, `only_prior_value` | `no_prior_value`, `only_prior_value` |

Duplicate generated names fail even across global and enrollment
criteria. See [The forms](#the-forms) for column names. The reader
rejects a second `age_range` because it would overwrite `eligible_age`.

``` yaml
additional_inclusion:
  - name: "Trial registration 2008-2016"
    type: isoyear_range
    min: 2008
    max: 2016
```

Here `eligible_isoyears_2008_2016` limits registration alongside any age
criterion. For enrollment in a study plan, include an age range. Only
in-range weeks recruit in a four-week period crossing either boundary.
Follow-up continues past `max`.

The reader accepts at most one `isoyear_range` per enrollment. Both
bounds MUST be single integers within `inclusion_criteria$isoyears`,
with `min <= max`.

## An exclusion on an outcome variable

Global and enrollment exclusions MUST NOT apply
`lifetime_before_and_after_baseline` to outcomes. That would exclude
people with follow-up events. The reader stops. The checker reports
`outcome_selecting_exclusion` per criterion and outcome. Use
`lifetime_before_baseline` or another strictly prior window.

## Confounder entries

An entry MAY contain `name`, `rationale`, `codes`, `categories` and
`implementation`. Declare categories outside `implementation` only.
Validation rejects unlisted values. Name an existing column under
`implementation`.

``` yaml
confounders:
  - name: "Education"
    categories: ["primary", "secondary", "tertiary"]
    implementation:
      variable: rd_education
```

For a computed column, set `computed: true`, `source_variable` and
`window` there. The reader derives its name and s1 writes it.

## What each rule computes

`.TTE_SPEC_RULE_FORMS` and `.TTE_SPEC_WINDOW_FORMS` in
`R/tteplan_spec_forms.R` supply these tables. Each build runs the
examples through the reader and
[`tteplan_apply_exclusions()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_exclusions.md)
or
[`tteplan_apply_derived_confounders()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_derived_confounders.md).
`test-tteplan-spec-forms.R` checks results and detects unlisted rule
types.

`eligible` requires every eligibility column to be TRUE for that
person-week.

### The forms

| form | type | accepted in | column written |
|:---|:---|:---|:---|
| Calendar years | (none) | `inclusion_criteria$isoyears` | `eligible_isoyears` |
| An event before baseline | `has_event` | `inclusion_criteria$criteria`, `enrollments[]$additional_inclusion` | `eligible_has_<variable>_<window>` |
| An age band | `age_range` | `enrollments[]$additional_inclusion` | `eligible_age`, one per enrollment |
| A calendar range for one enrollment | `isoyear_range` | `enrollments[]$additional_inclusion` | `eligible_isoyears_<min>_<max>` |
| No earlier week at a value | `no_prior_value` | `inclusion_criteria$criteria`, `enrollments[]$additional_inclusion`, `exclusion_criteria`, `enrollments[]$additional_exclusion` | `eligible_no_<variable>_<window>` |
| Every observed earlier week at a value | `only_prior_value` | `inclusion_criteria$criteria`, `enrollments[]$additional_inclusion`, `exclusion_criteria`, `enrollments[]$additional_exclusion` | `eligible_only_<variable>_<window>` |
| No event before baseline | (none) | `exclusion_criteria`, `enrollments[]$additional_exclusion` | `eligible_no_<variable>_<window>` |
| No event at any time | (none) | `exclusion_criteria`, `enrollments[]$additional_exclusion` | `eligible_no_<variable>_lifetime_before_and_after_baseline` |
| Any of several columns | (none) | `exclusion_criteria`, `enrollments[]$additional_exclusion` | The form’s pattern, with `<variable>` the joined name |
| A computed confounder | (none) | `confounders` | `rd_no_<variable>_<window>` |

#### Calendar years

- **Source:** The skeleton’s `isoyear` column.
- **Computes:** TRUE in a week whose ISO year lies from the first to the
  second year, both included.
- **Unobserved weeks:** A week’s own ISO year decides. No other week is
  read.

``` yaml
isoyears: [2019, 2019]
```

| isoyearweek | eligible_isoyears |
|:------------|:------------------|
| 2018-49     | FALSE             |
| 2018-50     | FALSE             |
| 2018-51     | FALSE             |
| 2018-52     | FALSE             |
| 2019-01     | TRUE              |
| 2019-02     | TRUE              |
| 2019-03     | TRUE              |
| 2019-04     | TRUE              |

#### An event before baseline

- **Source:** A logical column. A list of columns is combined with OR.
- **Computes:** TRUE in a week when at least one earlier week inside the
  window is TRUE. The week itself is never in its own window.
- **Unobserved weeks:** A week with no row is not in the window. An NA
  week follows [`any()`](https://rdrr.io/r/base/any.html): the result is
  NA when the window holds an NA week and no TRUE week.

``` yaml
name: "Recorded diagnosis before baseline"
type: has_event
implementation:
  source_variable: osd_f64
  window: lifetime_before_baseline
```

| isoyearweek | osd_f64 | eligible_has_osd_f64_everbefore |
|:------------|:--------|:--------------------------------|
| 2018-49     | FALSE   | FALSE                           |
| 2018-50     | FALSE   | FALSE                           |
| 2018-51     | TRUE    | FALSE                           |
| 2018-52     | FALSE   | TRUE                            |
| 2019-01     | FALSE   | TRUE                            |
| 2019-02     | FALSE   | TRUE                            |
| 2019-03     | FALSE   | TRUE                            |
| 2019-04     | FALSE   | TRUE                            |

#### An age band

- **Source:** A numeric column, normally `rd_age_continuous`.
- **Computes:** TRUE in a week whose value is from `min` to `max`, both
  included. The value is compared as stored. On a continuous age,
  `max: 54` excludes an age of 54.5.
- **Unobserved weeks:** A week’s own value decides. No other week is
  read.

``` yaml
name: "Age 40-54"
type: age_range
min: 40
max: 54
implementation:
  variable: rd_age_continuous
```

| isoyearweek | rd_age_continuous | eligible_age |
|:------------|------------------:|:-------------|
| 2018-49     |              39.9 | FALSE        |
| 2018-50     |              40.0 | TRUE         |
| 2018-51     |              40.5 | TRUE         |
| 2018-52     |              50.0 | TRUE         |
| 2019-01     |              54.0 | TRUE         |
| 2019-02     |              54.1 | FALSE        |
| 2019-03     |              54.9 | FALSE        |
| 2019-04     |              55.0 | FALSE        |

#### A calendar range for one enrollment

- **Source:** The skeleton’s `isoyear` column.
- **Computes:** TRUE in a week whose ISO year lies from `min` to `max`,
  both included. The range MUST lie inside
  `inclusion_criteria$isoyears`.
- **Unobserved weeks:** A week’s own ISO year decides. No other week is
  read.

``` yaml
name: "Trial registration in 2019"
type: isoyear_range
min: 2019
max: 2019
```

| isoyearweek | eligible_isoyears_2019_2019 |
|:------------|:----------------------------|
| 2018-49     | FALSE                       |
| 2018-50     | FALSE                       |
| 2018-51     | FALSE                       |
| 2018-52     | FALSE                       |
| 2019-01     | TRUE                        |
| 2019-02     | TRUE                        |
| 2019-03     | TRUE                        |
| 2019-04     | TRUE                        |

#### No earlier week at a value

- **Source:** One column, compared with `value`. Normally a character
  column.
- **Computes:** TRUE in a week when no earlier week inside the window
  holds `value`. The week itself is never in its own window.
- **Unobserved weeks:** A week with no row, and an NA week, hold no
  value, so neither breaks the rule.

``` yaml
name: "No earlier treatment"
implementation:
  type: no_prior_value
  source_variable: rd_tx
  value: treated
  window: lifetime_before_baseline
```

| isoyearweek | rd_tx   | eligible_no_rd_tx_everbefore |
|:------------|:--------|:-----------------------------|
| 2018-49     | control | TRUE                         |
| 2018-50     | NA      | TRUE                         |
| 2018-51     | control | TRUE                         |
| 2018-52     | treated | TRUE                         |
| 2019-01     | control | FALSE                        |
| 2019-02     | control | FALSE                        |
| 2019-03     | control | FALSE                        |
| 2019-04     | control | FALSE                        |

#### Every observed earlier week at a value

- **Source:** One column, compared with `value`. Normally a character
  column.
- **Computes:** TRUE in a week when every earlier week inside the window
  that holds a value holds `value`. The week itself is never in its own
  window.
- **Unobserved weeks:** A week with no row, and an NA week, hold no
  value, so neither breaks the rule. A window with no observed week
  therefore passes: the rule does not require any week at `value`.

``` yaml
name: "Treated in every week of the 2 weeks before baseline"
implementation:
  type: only_prior_value
  source_variable: rd_tx
  value: treated
  window: 2
```

| isoyearweek | rd_tx   | eligible_only_rd_tx_2wk |
|:------------|:--------|:------------------------|
| 2018-49     | treated | TRUE                    |
| 2018-50     | treated | TRUE                    |
| 2018-51     | control | TRUE                    |
| 2018-52     | treated | FALSE                   |
| 2019-01     | treated | FALSE                   |
| 2019-02     | treated | TRUE                    |
| 2019-03     | NA      | TRUE                    |
| 2019-04     | treated | TRUE                    |

#### No event before baseline

- **Source:** A logical column. A list of columns is combined with OR.
- **Computes:** TRUE in a week when no earlier week inside the window is
  TRUE. The week itself is never in its own window.
- **Unobserved weeks:** A week with no row is not in the window. An NA
  week follows [`any()`](https://rdrr.io/r/base/any.html): the result is
  NA when the window holds an NA week and no TRUE week.

``` yaml
name: "No cancer in the 2 weeks before baseline"
implementation:
  source_variable: osd_c
  window: 2
```

| isoyearweek | osd_c | eligible_no_osd_c_2wk |
|:------------|:------|:----------------------|
| 2018-49     | FALSE | TRUE                  |
| 2018-50     | FALSE | TRUE                  |
| 2018-51     | TRUE  | TRUE                  |
| 2018-52     | FALSE | FALSE                 |
| 2019-01     | FALSE | FALSE                 |
| 2019-02     | FALSE | TRUE                  |
| 2019-03     | FALSE | TRUE                  |
| 2019-04     | FALSE | TRUE                  |

#### No event at any time

- **Source:** A logical column. It MUST NOT be an outcome variable,
  because this window reads the weeks after time zero.
- **Computes:** FALSE in every week of a person when any of the person’s
  weeks is TRUE, before or after baseline. It removes the whole person.
- **Unobserved weeks:** An NA week is skipped (`any(na.rm = TRUE)`).

``` yaml
name: "Record flagged in the delivery"
implementation:
  source_variable: ri_flagged
  window: lifetime_before_and_after_baseline
```

| isoyearweek | ri_flagged | eligible_no_ri_flagged_lifetime_before_and_after_baseline |
|:---|:---|:---|
| 2018-49 | FALSE | FALSE |
| 2018-50 | FALSE | FALSE |
| 2018-51 | FALSE | FALSE |
| 2018-52 | FALSE | FALSE |
| 2019-01 | FALSE | FALSE |
| 2019-02 | FALSE | FALSE |
| 2019-03 | FALSE | FALSE |
| 2019-04 | TRUE | FALSE |

#### Any of several columns

- **Source:** A list of logical columns. swereg ORs them into one column
  named after all of them, joined by `__`. The same list works in a
  `has_event` rule and in a computed confounder. Do not give a washout a
  list.
  [`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
  accepts it, and the compiler then stops with a data.table error,
  because OR does not apply to a character column.
- **Computes:** As for the form that holds the list, on the combined
  column.
- **Unobserved weeks:** As for the form that holds the list.

``` yaml
name: "No cancer before baseline, in either register"
implementation:
  source_variable: [osd_c, can_c]
  window: lifetime_before_baseline
```

| isoyearweek | osd_c | can_c | eligible_no_osd_c\_\_can_c_everbefore |
|:------------|:------|:------|:--------------------------------------|
| 2018-49     | FALSE | FALSE | TRUE                                  |
| 2018-50     | FALSE | FALSE | TRUE                                  |
| 2018-51     | FALSE | TRUE  | TRUE                                  |
| 2018-52     | FALSE | FALSE | FALSE                                 |
| 2019-01     | FALSE | FALSE | FALSE                                 |
| 2019-02     | FALSE | FALSE | FALSE                                 |
| 2019-03     | FALSE | FALSE | FALSE                                 |
| 2019-04     | FALSE | FALSE | FALSE                                 |

#### A computed confounder

- **Source:** A logical column. A list of columns is combined with OR.
- **Computes:** TRUE in a week when NO earlier week inside the window is
  TRUE. The name says so: `rd_no_`. swereg names the column, and a
  `variable` key on a computed confounder is replaced. `computed: true`
  is what makes it computed. Every rule block accepts the same key, and
  no rule reads it.
- **Unobserved weeks:** A week with no row is not in the window. An NA
  week follows [`any()`](https://rdrr.io/r/base/any.html): the result is
  NA when the window holds an NA week and no TRUE week.

``` yaml
name: "Diabetes in the 2 weeks before baseline"
implementation:
  computed: true
  source_variable: osd_e11
  window: 2
```

| isoyearweek | osd_e11 | rd_no_osd_e11_2wk |
|:------------|:--------|:------------------|
| 2018-49     | FALSE   | TRUE              |
| 2018-50     | FALSE   | TRUE              |
| 2018-51     | TRUE    | TRUE              |
| 2018-52     | FALSE   | FALSE             |
| 2019-01     | FALSE   | FALSE             |
| 2019-02     | FALSE   | TRUE              |
| 2019-03     | FALSE   | TRUE              |
| 2019-04     | FALSE   | TRUE              |

### The windows

Windows span calendar ISO weeks. A missing week occupies time but
contributes no row.

A window is `lifetime_before_baseline`, a number of weeks or
`N year(s)`; an exclusion criterion that is not a washout MAY also use
`lifetime_before_and_after_baseline`. `52 weeks` and `6 months` are
refused.

| written | in the column name | accepted in | meaning |
|:---|:---|:---|:---|
| `lifetime_before_baseline` | `everbefore` | every rule with a window, and every computed confounder | Every earlier week of the person. |
| `12` | `12wk` | every rule with a window, and every computed confounder | The 12 ISO weeks before the week, counted on the calendar and not on the rows. A bare number is weeks. |
| `2 years` | `104wk` | every rule with a window, and every computed confounder | A whole number of years, with `year` or `years`. One year is 52 weeks, so the column name gives the weeks. |
| `lifetime_before_and_after_baseline` | `lifetime_before_and_after_baseline` | `exclusion_criteria` and `additional_exclusion`, on a non-washout | Every week of the person, after baseline included. |
| `12.5` | `12wk` | every rule with a window, with no message | A fraction is truncated to whole weeks: 12.5 reads as 12. Write a whole number. |
| `52 weeks` |  | refused | A unit other than `year` is refused. Write the bare number 52. |
| `6 months` |  | refused | Months are refused. Write the weeks as a bare number. |
| `1.5 years` |  | refused | A fraction of a year is refused. Write the weeks, 78. |

- An inclusion rule MAY leave out `window`. It then reads
  `lifetime_before_baseline`.
- An exclusion rule and a computed confounder MUST state `window`.
  [`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
  stops without one.
- Every window ends at the week before the week it is evaluated in. No
  window ends earlier, and none starts at the week itself.

### What a specification cannot express

- **A count or a duration.** No rule counts weeks, so “at least 12 weeks
  of treatment” has no form. `only_prior_value` over a window of 12
  weeks comes closest, with the limit that its row states. Anything else
  needs a column built in the skeleton.
- **AND across columns.** A list of columns is combined with OR only.
  Two rules give AND, because every eligibility column is combined with
  AND.
- **A threshold on a number.** Only `age_range` compares a number, and
  only against `min` and `max`. Any other threshold needs a logical
  column built in the skeleton.
- **A window that ends before the week before baseline**, such as a lag
  of 4 weeks. Every window ends at the week before.
- **Information after baseline**, except the person-level window, which
  removes the whole person. No inclusion rule reads a week after the
  week it is evaluated in.
- **A derived treatment variable.** `treatment$implementation$variable`
  MUST name a skeleton column, and it is read as it stands.
- **A derived outcome**, other than a list of outcome columns, which is
  combined with OR.

For these cases, derive a skeleton column first.

## The keys every enrollment MUST declare

Each enrollment MUST set `id`,
[`observed_var`](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#observation)
and three keys under `treatment$implementation`. These are `variable`,
`comparator_to_intervention_ratio` and `seed`. The reader stops and
names missing keys.

Older specifications also require `observed_var`. Omitting observation
checks can introduce immortal time bias. Copy a released specification
to a new version and add the key to every enrollment. Keep the release
intact.

Use `column: rd_observed` for an explicit indicator.
[`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)
can check its presence and logical type against data. Use
`sentinel: row_presence` only when presence records observation exactly.
For example, a trimmed skeleton can omit weeks through first
immigration, from emigration onwards and after death. It retains the
week of death. Make that assumption explicit and verify it against your
data.

`intervention_tolerance_weeks` and `comparator_tolerance_weeks` each
accept one nonnegative integer and default to 0.

## Enrollment ids

Quote ids. Each MUST be unique and either one nonempty string or one
number. YAML reads `01` as 1, distinct from `"01"`. Both
`rare_condition_rule$decided_by` and `follow_up[]$only_enrollments`
reject numbers.

## The enrollment family

If one enrollment sets `family`, all MUST supply one nonempty string.
Quote numeric labels like `"2008"`. Violations stop the reader and give
`enrollment_family` findings.

``` yaml
enrollments:
  - id: "01"
    name: "Statin initiation vs none"
    family: "Main"
  - id: "02"
    name: "Statin initiation vs none, age 54-60"
    family: "Sens: age 54-60"
```

`$export_tables()` shows Family on the Results and Sensitivity sheets.
`$reload_spec()` updates labels without changing cohorts, models,
estimates or cache validity.

## The treatment name

Optional `treatment$name` replaces the treatment column name in that
enrollment’s protocol table.

## The design of an enrollment

Optional `design` is `sequential` (the default) or
`clone_censor_weight`. The second compares treatment for at least a
minimum duration with the comparator arm. See
[Clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.md).
It needs one regime for each minimum:

``` yaml
enrollments:
  - id: "01"
    design: clone_censor_weight
    treatment:
      regimes:
        - { id: min52,  name: "At least 52 weeks",  min_weeks: 52 }
        - { id: min260, name: "At least 260 weeks", min_weeks: 260 }
```

`min_weeks` counts from the week in which treatment starts. swereg
orders the arms by it, and fills in a missing `id` or `name`. The
results name each arm by its `id`.

The reader refuses this design when:

- `regimes` is missing, or a `min_weeks` is not one positive whole
  number.
- Two regimes have the same `min_weeks`.
- Two arms have the same `id` or `name`. The comparator arm counts: its
  id is `never`.
- A tolerance is above 0. Bridge short gaps in the exposure column.
- `study$primary_result` asks for `itt` of this enrollment.
- A confounder variable has one of these names: `trial`, `week`,
  `calendar_week`, `treated_week`, `treated_week_level`, `state`,
  `loss`, `deviates`, `outcome`, `death`.

It also refuses regimes in a sequential enrollment.

The checker reports these as `clone_censor_weight`, and the primary
result as `read_error`. `$reload_spec()` updates the name of an arm. It
warns about a new minimum, and stops at a new design. Both need a new
plan and a new s1.

One plan can hold both designs, and s1, s2 and s3 run both.
`$results_ett` holds the clone-censor-weight results in the slots `ccw`
and `horizon_ccw`. The workbooks and study documents describe the design
of each comparison.

## The minimum-events exemption

`minimum_events_rule_exempt` defaults to false. Only a single logical is
valid. Numbers, strings, null, `NA` and sequences stop the reader. The
checker names the id under `enrollment_rule_exempt`.

``` yaml
enrollments:
  - id: "18"
    name: "Statin initiation vs none"
    minimum_events_rule_exempt: true
```

Set true for negative controls, including age subgroups. The check needs
an estimate regardless of precision to assess proximity to the null.
Explain exceptions in the specification.

s3 records each
[verdict](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#exemption)
without withholding exempt estimates. Minimum events and Longest
reportable show it and append `(exempt)` to the comparison. Changes
through `$reload_spec()` preserve s1 and s2. Rerun `$s3_analyze()`
before `$export()`, `$export_tables()` or `$print_target_checklist()`,
which otherwise stop.

## A horizon for some comparisons only

A `follow_up` entry applies to every enrollment unless
`only_enrollments` restricts it.

``` yaml
follow_up:
  - { label: "6 months", weeks: 26 }
  - { label: "1 year",   weeks: 52 }
  - { label: "3 years",  weeks: 156, only_enrollments: [M01] }
```

Only M01 gets 156 weeks. Omitted combinations consume no ETT ids. `M01`
equals `[M01]`. The [26-week
decision](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#part-year-horizons)
comes from 52 weeks for that comparison and outcome.

Empty lists, nonstrings, repeated or unknown ids stop the reader. The
checker reports `follow_up_only_enrollments` with label and offending
value. Changes to either horizon key are structural for
`$reload_spec()`.

### The feasibility horizon

Optional top-level `feasibility_follow_up_weeks` MUST be one positive
integer. Logicals, strings, null, `NA`, nonpositive values, fractions,
infinities and sequences stop the reader. The checker names the key
under `feasibility_follow_up_weeks`.

``` yaml
feasibility_follow_up_weeks: 260
```

Only enrollments with shorter maximum horizons gain one ETT per outcome
for the rule alone. s1 extends enrollment accordingly. Only the two
minimum-events sheets show these ETTs. `only_enrollments` cannot target
this horizon.

## Subgroups

### The `subgroups` key

Each optional top-level list entry names one baseline modifier. `name`
labels workbook results.

``` yaml
subgroups:
  - name: "Sex"
    implementation:
      variable: rd_sex
```

[`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)
requires a skeleton or computed column declared as a confounder.
Within-stratum weighting requires its inclusion in treatment and
censoring models.

s3 runs `$rd_by_subgroup()` per variable and estimand for each ETT of
the sequential design with effects. `$get_subgroups()` returns estimates
and `horizon_status`. The Subgroups sheet shows [risk differences, risk
ratios, ratios of risk ratios and the joint
test](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#heterogeneity-and-subgroups).

Arm sizes, Minimum events and Longest reportable list levels beneath
comparisons as `<comparison> | <subgroup name>: <level>`. Arm sizes
gives enrolled baseline person-trials per arm and `n/a` for eligibility
and ratios. The `missing` level comes last and receives [no
decision](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#subgroup-levels),
hence `n/a` on both horizon sheets.

### A computed lookback as a subgroup

Use the derived `rd_no_<source>_<window>` name. Name the condition.

``` yaml
confounders:
  - name: "Prior atrial fibrillation"
    implementation:
      computed: true
      source_variable: osd_i48
      window: lifetime_before_baseline
subgroups:
  - name: "Prior atrial fibrillation"
    implementation:
      variable: rd_no_osd_i48_everbefore
```

The column is TRUE without earlier atrial fibrillation. The baseline
week never counts. The Results text and the forest plot print the
confounder name without a leading “No”. The Arm sizes, Coverage (ETT),
Minimum events and Longest reportable sheets do the same.
`Prior atrial fibrillation: Yes` means a prior event. The Table 1, Table
1 (filterable), Subgroups and Data checks sheets and `$get_subgroups()`
keep the column name with TRUE and FALSE.

### Results stored before 27.3.21

Older results lack per-level decisions and baseline counts. With
subgroups but no per-level decisions, `$export()`, `$export_tables()`,
`$print_target_checklist()` and `$get_subgroups()` stop. Rerun
`$s3_analyze()`. Missing baseline counts stop feasibility sheets. Rerun
s3 or `$s3_feasibility()`.

## What you see when a key is refused

The reader reports undeclared keys together before reading data. Each
finding lists accepted keys.

``` r
spec_path <- file.path(tempdir(), "spec_v001.yaml")
writeLines(
  c(
    "inclusion_criteria:",
    "  isoyears: [2010, 2023]",
    "  additional_inclusion:",
    "    - name: \"Recorded gender dysphoria diagnosis\"",
    "      type: has_event",
    "      implementation:",
    "        source_variable: osd_f64",
    "        window: lifetime_before_baseline"
  ),
  spec_path
)
msg <- tryCatch(swereg::tteplan_read_spec(spec_path), error = conditionMessage)
cat(sub(tempdir(), "<tempdir>", msg, fixed = TRUE))
#> <tempdir>/spec_v001.yaml carries 1 key swereg does not accept.
#>   $/inclusion_criteria/additional_inclusion
#>     Unknown key 'additional_inclusion'. $/inclusion_criteria accepts: criteria, isoyears.
```

One key fails, because the walk stops there without checking children.
Move the entries into `criteria`. Misspellings give the same message.

``` r
writeLines(
  c("inclusion_criteria:", "  isoyear: 2010"),
  spec_path
)
msg <- tryCatch(swereg::tteplan_read_spec(spec_path), error = conditionMessage)
cat(sub(tempdir(), "<tempdir>", msg, fixed = TRUE))
#> <tempdir>/spec_v001.yaml carries 1 key swereg does not accept.
#>   $/inclusion_criteria/isoyear
#>     Unknown key 'isoyear'. $/inclusion_criteria accepts: criteria, isoyears.
```

## Where the gate runs

The reader checks YAML before deriving `window_weeks`,
`source_variable_combined`, `variable_combined` or normalising
`observed_var`. It checks inputs to
[`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md),
[`tteplan_excel_spec_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_excel_spec_summary.md)
and `$reload_spec()`. The checker also parses YAML and checks paths but
returns only problems.

## Check a specification without stopping

The checker continues past undeclared keys and returns a data.table with
one row per problem. See
[`?tteplan_check_spec`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_spec.md)
for the fifteen problem kinds.

- Missing, invalid or repeated ids also stop the reader. It names
  duplicates. Reload relies on ids.
- Only the checker compares `study$implementation$version` with the
  `spec_vNNN.yaml` filename.
- Invalid issue lists give one reader message at `$/open_questions`,
  even for mappings, without `undeclared_key`. Move questions to issues
  first.

## See also

See the
[workflow](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md)
for a complete specification and
[`?tteplan_read_spec`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
for observation and window conversion.
