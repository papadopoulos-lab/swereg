# Clone-censor-weight

Does five years of treatment lower the risk more than one year?
Clone-censor-weight compares treatment for *at least* a given time with
no treatment. This article shows when to use it, what to write in the
specification and how to read the results.

## When to use it

Use clone-censor-weight when the question is about the **duration** of a
treatment that people start and stop at different times. Each duration
arm has a minimum, for example “at least 52 weeks”. After the minimum,
treatment follows its usual pattern: some people stop and others
continue.

Do not group people by the duration that they reached. If treatment is
counted only until the outcome or death, reaching five years requires
five years without the outcome. Such a comparison favours long
treatment, even if the drug does nothing.

The [sequential
design](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.md)
answers two other questions: the effect of assignment, and the effect of
a strategy that people follow during the whole follow-up. The [decision
chart](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#which-design)
shows all three.

## A small example

Four people start the same drug two weeks before time zero, in an
[enrollment
period](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#enrollment-periods)
of four weeks. Follow-up has six years, or 312 weeks. The study has two
duration arms: at least 52 weeks and at least 260 weeks.

At the start, nobody knows how long a person will continue. So each
person **counts in both arms**. A person leaves every arm whose minimum
they have not completed.

``` r
minima <- c("At least 52 weeks" = 52L, "At least 260 weeks" = 260L)
lead <- 2L # weeks on treatment before time zero
people <- data.frame(
  person = c("Anna", "Berit", "Cecilie", "Dorte"),
  course = c(10L, 55L, 104L, 312L) # weeks from the start to the first stop
)
leaves <- function(minimum) {
  week <- people$course - lead
  return(ifelse(people$course < minimum, paste("leaves in week", week), "stays"))
}
example <- cbind(people, sapply(minima, leaves))
names(example)[1:2] <- c("Person", "First course, weeks")
knitr::kable(example, caption = "Table 1. Follow-up week in which each person leaves each arm.")
```

| Person  | First course, weeks | At least 52 weeks | At least 260 weeks |
|:--------|--------------------:|:------------------|:-------------------|
| Anna    |                  10 | leaves in week 8  | leaves in week 8   |
| Berit   |                  55 | stays             | leaves in week 53  |
| Cecilie |                 104 | stays             | leaves in week 102 |
| Dorte   |                 312 | stays             | stays              |

Table 1. Follow-up week in which each person leaves each arm.

The duration counts from the start of treatment, and follow-up counts
from time zero. Follow-up weeks count from 0, so the first week is week
0. Anna stops after 10 weeks of treatment: two before time zero, and the
follow-up weeks 0 to 7. Week 8 is her first week off treatment, so she
leaves in week 8. Without a
[washout](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#washout)
in the specification, the duration counts from the first eligible
treated week, and treatment may have started earlier.

![In the arm of at least 52 weeks only Anna leaves. In the arm of at
least 260 weeks Anna, Berit and Cecilie leave, and only Dorte
stays.](tte-clone-censor-weight_files/figure-html/timeline-1.png)

Figure 1. The follow-up of the four people in each arm. The thick line
is the first course of treatment, the thin line is follow-up after a
later stop, and the cross marks the week in which a person leaves the
arm. The dashed line is the minimum duration.

- **Berit** completes 52 weeks. Her later stop does not matter for the
  first arm, and her follow-up there continues.
- **Until week 48,** the two arms follow the same strategy. This is the
  earliest possible completion, because treatment starts at most four
  weeks before time zero. swereg reports no interval between the two
  durations up to week 48. The four people in this example would
  complete 52 weeks in week 50 if they continued.
- **People who do not start** are in the comparator arm. They leave it
  in the week in which they start.

An outcome counts if it comes before the week in which the person leaves
the arm. A restart does not bring a person back.

## Why weights are needed

People who stop early can differ from those who continue. They may have
side effects or a worse prognosis. The people who remain in an arm then
no longer represent all who started.

Weights can correct this if the confounders explain both stopping and
the outcome, and some comparable people continue. If people with side
effects often stop, those with side effects who continue get a larger
weight. Weekly weights adjust for stops before the minimum duration, for
starts in the comparator arm, and for loss to follow-up. For each week,
we multiply the weight by the share of people who stayed, divided by the
modelled probability of staying. For continuing treatment, this share is
one before time zero and from the earliest possible completion of the
arm’s minimum. The weight of a week includes every decision up to the
one that set that week, also those before time zero. After the minimum
duration, the weight for stopping stays fixed, but the weight for loss
can still change.

For each comparison and outcome, four logistic models give these
probabilities. They are for the end of the first course, the start of
treatment among comparators, and the loss of starters and of
comparators. Each model includes the confounders of the specification,
calendar time, and the time since the start of treatment or since time
zero. We fit the models before cloning. The loss model for starters uses
the follow-up of the shortest arm. The [treatment
weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#treatment-weights)
are those of the sequential design.

The product of all weights is truncated in each arm and week, at the 1st
and 99th percentiles. The [percentile
interval](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#inference)
keeps the weights fixed while it resamples persons.

## What a study writes

Add `design` and one regime for each minimum to the enrollment. The rest
of the
[specification](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#design)
stays the same.

``` yaml
enrollments:
  - id: "01"
    name: "Drug X by duration"
    design: clone_censor_weight
    intervention_tolerance_weeks: 0
    comparator_tolerance_weeks: 0
    treatment:
      arms:
        intervention: "Start drug X"
        comparator: "Never drug X"
      regimes:
        - { id: min52,  name: "At least 52 weeks",  min_weeks: 52 }
        - { id: min260, name: "At least 260 weeks", min_weeks: 260 }
```

- **Gaps.** One week without treatment ends the first course. Decide in
  the exposure column which gaps between dispensings count as continuous
  treatment. A bridged gap uses knowledge of a later dispensing.
- **Confounders.** Include what makes people start, stop or leave the
  register, if it also affects the outcome. Values that change over
  time, such as side effects, matter most.
- **Follow-up.** Choose a horizon at least as long as the longest
  minimum. A shorter one does not show the effect of the whole duration.

One plan can hold both designs. The
[stages](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md)
have the same calls. After s1, `$s3_feasibility()` counts the people who
start, reach each minimum and remain each year. Read this sheet, Persons
by arm, before you choose the minima.

## How to read the results

`$export_tables()` writes the sheets Flow by arm and Results by arm. The
[figures and
tables](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md)
use the same calls as the sequential design. The numbers below are
invented.

| Contrast | Risk per 10,000, first arm | Risk per 10,000, second arm | Risk difference per 10,000 (95% CI) | Risk ratio (95% CI) |
|:---|:---|:---|:---|:---|
| At least 52 weeks vs Never drug X | 310 | 405 | -95.00 (-160.00 to -30.00) | 0.77 (0.62 to 0.93) |
| At least 260 weeks vs Never drug X | 265 | 405 | -140.00 (-240.00 to -35.00) | 0.65 (0.45 to 0.91) |
| At least 260 weeks vs At least 52 weeks (secondary) | 265 | 310 | -45.00 (-130.00 to +45.00) | 0.85 (0.60 to 1.16) |

Table 2. Risks at six years. Invented numbers.

- **First line.** With at least 52 weeks of treatment, 310 of 10,000
  people have the outcome within six years. Without treatment it is 405.
  The difference is 95 fewer.
- **Two durations.** Contrasts between durations are secondary. They
  show what the longer duration adds.
- **NE.** The [minimum-events
  rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#minimum-events-rule)
  withholds the estimate, or the interval cannot be computed. The rule
  applies to each contrast with its own two arms, separately in each
  analysis. The decision for truncated weights also applies to
  untruncated weights. If a duration arm is withheld against the
  comparator arm, its contrasts with other durations are withheld too.
- **Do not add the arms.** One person who starts is in every duration
  arm.

The analysis is per protocol. It describes the eligible and sampled
people who reached time zero without a study outcome. Starting treatment
means a start within the enrollment period, in the weeks when people
with the same characteristics did start.

**Whom do the late risks describe?** The late risks describe all
enrolled people, but rest on the earlier entry periods, because the last
ones can have a shorter follow-up. A second analysis keeps only the
entry periods that allow the full follow-up. In tables, the heading is
“Entry periods with the full follow-up”. A difference between the two
analyses can mean that early and late entrants had different risks. A
table leaves out the second analysis when it repeats the first.

## What the simulations showed

We simulated studies in which the true risk of each arm is known, and
analysed each of them with swereg.

**Average error.** Seven settings had 600 to 1,900 simulated studies
each. The mean error of a risk difference was at most 26 per 10,000
people, with truncated weights. Without truncation it was at most 11. In
the main setting, an analysis without weights had an error of 132 per
10,000 for the longest arm.

**Another method.** On the same 200 data sets, swereg and the g-formula
of the R package gfoRmula differed by at most 10 per 10,000 on average.

**Coverage.** A 95% interval should hold the true value in about 95% of
studies. Table 3 gives the percentage in each setting, for truncated
weights.

| Setting | Shorter vs never | Longer vs never | Longer vs shorter |
|:---|:---|:---|:---|
| Common outcome, side effect that makes people stop | 95.1 and 94.1 | 94.2 and 94.2 | 93.5 and 93.0 |
| Unequal entry periods, few comparators, study ends early for some | 94.6 and 93.7 | 94.4 and 91.9 | 94.4 and 91.3 |
| Rare outcome, few people on the longest treatment | 92.9 and 93.4 | 87.9 and 82.4 | 88.7 and 81.8 |
| Six years of follow-up, minima of 52 and 260 weeks | 94.5 and 95.7 | 95.7 and 95.0 | 95.3 and 94.5 |

Table 3. Percentage of simulated studies whose 95% interval held the
true risk difference, in the middle and at the end of follow-up. A
missing interval counts as a miss. Shorter and longer are the two
minimum durations.

- In 4 sets of studies, the intervals held the true risk difference in
  91% to 96% of the studies, except for the longest arm with a rare
  outcome.
- Before the simulations we set a lower limit for the coverage: 92%
  without truncation and 90% with truncation. The bootstrap standard
  error (SE) had to be at least 90% of the spread of the estimates. The
  setting with a rare outcome missed all three limits for the longest
  arm. Its bootstrap SE was 72% to 86% of that spread.
- The setting with unequal entry periods missed two limits without
  truncation, each once and by less than one percentage point.

### How many outcomes the longest arm needs

We repeated three of these settings with other risks of the outcome,
after the main simulations. These runs are not part of the limits above.
Table 4 is for the longest arm against never, with truncated weights.

| Setting                            | Outcomes | People | Middle | End  |
|:-----------------------------------|---------:|-------:|:-------|:-----|
| Side effect that makes people stop |        9 |    279 | 89.6   | 90.1 |
| Side effect that makes people stop |       17 |    274 | 91.7   | 90.9 |
| Side effect that makes people stop |       34 |    262 | 93.8   | 92.1 |
| Side effect that makes people stop |       65 |    244 | 93.8   | 94.5 |
| Many people stop, large weights    |        6 |    127 | 87.7   | 85.2 |
| Many people stop, large weights    |       13 |    126 | 90.7   | 86.3 |
| Many people stop, large weights    |       25 |    120 | 90.5   | 91.1 |
| Many people stop, large weights    |       47 |    110 | 91.3   | 90.7 |
| Many people stop, large weights    |       87 |     93 | 93.1   | 92.5 |
| Many people stop, large weights    |      144 |     68 | 93.4   | 94.4 |
| Six years of follow-up             |        8 |    485 | 92.6   | 92.8 |
| Six years of follow-up             |       21 |    480 | 93.4   | 93.8 |
| Six years of follow-up             |       56 |    465 | 94.8   | 94.2 |

Table 4. Percentage of simulated studies whose 95% interval held the
true risk difference, by the mean number of outcomes in the longest arm.
People are those still followed in that arm at the end.

The intervals held the true value in at least 90% of the studies, at
both times, from 25 outcomes in the longest arm and at each larger
number that we ran. With fewer outcomes, a few people with large weights
carry the rare outcomes, and many studies have few or none of these
people.

The [minimum-events
rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#minimum-events-rule)
does not guarantee this coverage. We applied it with a limit of 5
expected outcomes in each arm and year. With large weights and 6
outcomes, 99.9% of the studies passed, and the coverage was 87.7% and
85.2%. In the setting with six years of follow-up the rule was stricter.
No study passed with a mean of 21 outcomes or fewer. With 56 outcomes,
49% passed, and the intervals held the true value in 94.8% and 94.2% of
all studies.

## Limitations

- **Few people in the longest arm.** With a rare outcome, the coverage
  and the bootstrap SE were then below their limits. Read the effective
  numbers in Persons by arm. An effective number far below the count
  means that a few people carry most of the weight.
- **Strong confounding.** In a setting with very large weights,
  truncated weights gave a mean error of up to 87 per 10,000 in a risk
  difference. Compare the results with and without truncation.
- **Changing risks over calendar time.** When people from later entry
  periods had other late risks, a risk had a mean error of up to 156 per
  10,000. No analysis can see the late risks of people who entered late.
- **Unmeasured causes.** The analysis assumes consistency, positivity,
  exchangeability given the measured confounders, the same risk late in
  follow-up whether people entered early or late, and no treatment
  effect on reaching time zero. The measured confounders must explain
  who starts treatment, when they start, who stops and who is lost to
  follow-up.
- **Time zero.** People who had the outcome, died or were lost before
  time zero are not in the study. If treatment changes who reaches time
  zero, the comparison is not causal.
- **What this design leaves out.** It has no intention-to-treat
  analysis, no rates, no number needed to treat and no subgroup
  analysis.

See [Hernán (2018)](https://doi.org/10.1136/bmj.k182) for the method,
and
[Risks](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.md)
for the assumptions that both designs share.
