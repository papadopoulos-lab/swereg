# Which method to use

Use sequential target trial emulation (TTE) to compare treatment
strategies when people can become eligible at different times. First
decide whether you want the effect of assignment, of sustained treatment
or of a minimum duration.

## Which design

![The effect of assignment and the effect of a strategy during the whole
follow-up need the sequential design. The effect of treatment for at
least a given time needs
clone-censor-weight.](tte-choice_files/figure-html/choice-1.png)

Figure 1. The design for each question.

One plan can hold both designs. See
[Clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.md)
for the third question. The rest of this article is about the sequential
design.

Suppose a person starts treatment, stops in week 5 and has the outcome
in week 7. Assume observation continues, no other event occurs and the
intervention arm allows no weeks off treatment.

| Question | Estimand | Does the outcome count? |
|:---|:---|:---|
| What happens after assignment to the intervention versus the comparator? | Intention-to-treat (ITT) analogue | Yes. Follow-up continues through changes in treatment. |
| What happens under sustained intervention versus sustained comparator use? | Per-protocol (PP) effect | No. The deviation ends follow-up at the start of week 5. |

If the arm allows three consecutive weeks off treatment, week 7 still
counts under PP. See [protocol
deviation](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation)
and [stops and
ties](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#stops-and-ties).

## When a trial is infeasible

Valid randomization makes assignment independent of potential outcomes.
With complete follow-up and consistent treatment definitions, the
difference between arm means estimates the assignment effect without
confounding. Randomization can be impractical for an approved drug
already in widespread use. It can be unethical, or a rare outcome can
require an infeasibly large trial.

Specify the trial you would run. Define eligibility, treatment
strategies, assignment, follow-up, outcomes and the analysis plan. Then
emulate that protocol as closely as the observational data allow. State
where the designs differ and how you address each difference ([Hernan
and Robins 2016](https://doi.org/10.1093/aje/kwv254)).

## Sequential trials

In a new-user study, each trial can compare initiators with eligible
non-initiators. A non-initiator can enter successive trials while
eligible ([Hernan et
al. 2008](https://doi.org/10.1097/EDE.0b013e3181875e61), [Danaei et
al. 2013](https://doi.org/10.1177/0962280211403603)). Each entry is one
person-trial.

The following design choices affect what you can estimate.

- **Assignment.** People who choose treatment can differ systematically
  from comparators. Both analyses use inverse probability of treatment
  weighting (IPW) for baseline confounding.
- **Time zero.** A randomized trial can start follow-up at
  randomization. Here each enrollment period of `period_width` weeks
  opens one trial and determines assignment. Follow-up starts after
  [qualification at time
  zero](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#qualification-at-time-zero).
  A question about events during enrollment needs a different design.
- **Loss to follow-up.** Emigration or an early record end can depend on
  baseline or updated characteristics. PP uses inverse probability of
  censoring weighting (IPCW) for loss. ITT assumes independent loss.
  Death without the outcome competes with the outcome. The planned
  administrative end also differs from loss.
- **Adherence.** Even randomized trials can require monitoring or
  adjustment for nonadherence. Here weekly assessments identify
  deviations beyond each arm’s tolerance. PP censors at deviation and
  uses IPCW to adjust for the selection this creates.

Check the [identifying
assumptions](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#identifying-assumptions)
before interpreting either estimate as causal.

## Analysis options

The
[workflow](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md)
builds a longitudinal panel. Weekly intervals give one row per
person-trial per follow-up week. Wider intervals can reduce the size of
the panel. See [enrollment
periods](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#enrollment-periods)
and [confounder
changes](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#confounder-changes).

The pipeline prepares both analyses for each combination of enrollment,
outcome and requested horizon (ETT). Both follow the [minimum-events
rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#minimum-events-rule).

`$export_tables()` writes PP and ITT estimates on separate rows of
Results. Sensitivity shows both estimands with untruncated weights. The
workbook contains no forest plot. In the `$export()` manifest, a
`type = "forest"` request draws only the PP plot by default. Set
`estimands = c("pp", "itt")` in that request to draw a separate plot for
each estimand.

| `TTEEnrollment$s4_prepare_for_analysis()` | Primary weight | Untruncated weight for sensitivity analysis |
|:---|:---|:---|
| `estimand = "pp"` (default) | `analysis_weight_pp_trunc` | `analysis_weight_pp` |
| `estimand = "itt"` | `ipw_trunc` | `ipw` |

See
[Weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.md)
for the models and [Risks, RD and
RR](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.md) for
estimation. Sequential trials can also use pooled logistic or Poisson
regression. swereg estimates the risks directly from the weighted panel.

### As-treated analysis

An as-treated analysis models treatment received over time. Time-varying
IPW requires a different treatment model, for example
$`P(A_t \mid A_{t-1}, L_t)`$ for current treatment given prior treatment
and current covariates. [Danaei et al. (2013, section
4.3)](https://doi.org/10.1177/0962280211403603) used treatment history
in an as-treated analysis. swereg does not implement this approach.
