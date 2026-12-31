# What is reported

Which estimates does swereg report when events are sparse? The
minimum-events rule can withhold the risk difference (RD), risk ratio
(RR) and number needed to treat. The workbook then also marks the arm
risks and the RD for death without the outcome as `NE`. The rule does
not withhold event counts, person-time or rates.

## Minimum-events rule

The rule uses successive 52-week years from time zero.

The windows are $`(0,52]`$, $`(52,104]`$ and so on. In whole weeks these
are weeks 1 to 52, weeks 53 to 104 and so on.

An event at week 52 belongs to the first year. A status such as “weeks
52-104” gives the window boundaries.

The specification MUST set `min_expected_events_per_arm_per_year` to a
nonnegative number. Zero disables withholding by this threshold. The
rule judges outcome events alone.

Under the null of no treatment effect, expected events equal the pooled
weighted rate across both arms times the weighted person-years of the
arm.

In follow-up year $`y`$, let $`\mathrm{PY}_{a,y}`$ denote weighted
person-years and $`D_{a,y}`$ weighted events in arm $`a`$. Each row
contributes only the weeks within that year, multiplied by its weight
and divided by 52.25. Its event counts in the year containing its stop
time.

``` math
E_{a,y} = \mathrm{PY}_{a,y} \,
\frac{D_{0,y} + D_{1,y}}{\mathrm{PY}_{0,y} + \mathrm{PY}_{1,y}}.
```

Without any pooled person-time, both expected counts are zero. A year
passes if $`E_{0,y}`$ and $`E_{1,y}`$ both reach the threshold. The
reportable horizon is the end of the last year before the first year
that fails.

The reportable horizon is zero if the first year fails. If no year
fails, it is the full follow-up of the analysis.

The per-protocol (PP) decision uses the truncated product weight. It
applies to both weights of each estimand. The intention-to-treat (ITT)
analysis thus has the same decision and reportable horizon as PP.
Untruncated weights never determine reporting.

### Part-year horizons

For a horizon $`h`$ that is not a multiple of 52 weeks, the source
analysis covers $`\lceil h/52\rceil\times52`$ weeks. It uses the same
comparison and outcome. The source decision applies even if the events
through $`h`$ alone would give another decision. The reportable horizon
is the smaller of $`h`$ and the source’s reportable horizon.

For example, a 26-week estimate passes the rule exactly when the 52-week
analysis passes. If the enrollment lacks that horizon, swereg adds a
52-week analysis for the rule alone. Enrollment continues through that
year. The added analysis produces no effect estimate.

## Withheld estimates

If either arm fails in any year through the horizon, the rule withholds
the outcome contrasts and subgroup results at that horizon. The workbook
marks the withheld RD, RR, number needed to treat, arm risks and death
contrasts `NE` (not estimable). The forest plot shows the reason without
a point estimate.

The curves in the plan continue to the end of follow-up. After the
reportable horizon, they retain arm risks and the death RD, and
`results.qs2` holds none of these risks. They carry no outcome RD, RR or
number needed to treat. In the risk figure, curves stop at the
reportable horizon. A grey band labelled “Not estimable” covers the
remaining follow-up.

### Subgroup levels

Each non-missing level has its own pooled rate on its own rows. The
`all` result follows the whole comparison. If the comparison passes, a
failing level loses its risks, RD and RR. swereg withholds comparisons
involving that level and the [joint
test](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#heterogeneity-and-subgroups).
Other passing levels keep their estimates.

Each part-year level inherits its source level’s decision. Each ITT
level inherits its PP level’s decision. A missing source level leaves no
decision and swereg withholds the level. The feasibility sheets mark the
missing subgroup category `n/a` for the rule.

### Exemption

A specification MAY [exempt an
enrollment](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-minimum-events-exemption).
swereg still computes and records the verdict and marks the comparison
as exempt. The rule then withholds no estimate for either estimand or
any subgroup level. Other reasons for [missing intervals and
ratios](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#inference)
still apply.

## Planning and feasibility

At s3, the pooled rate uses observed events from both arms. Whether a
year passes therefore depends on the outcomes. The rule is a
prespecified reporting rule.

The rule guarantees neither precision nor interval coverage. The
`Minimum events` sheet shows the largest threshold each PP estimate
passes among 1, 2, 3, 4, 5, 10 and 20. For example, expected counts of
12 and 24 in one year pass a threshold of 12, but the sheet shows 10.

The `Longest reportable` sheet shows the longest horizon at thresholds
5, 10 and 20 and at the study threshold. For the study threshold, it
uses the stored verdict of the rule.

Before enrollment, use an external rate for a planning calculation. Use
the same null hypothesis as for the minimum-events rule, with one
external rate for both arms. Suppose the rate is four events per 1,000
person-years in each arm. Take 3,000 intervention and 6,000 comparator
person-trials over five years. Each contributes at most one person-year
per year. The calculation gives unweighted upper bounds for the planning
example with a threshold of five.

``` r
expected_per_year <- (4 / 1000) * c(intervention = 3000, comparator = 6000)
expected_per_year
```

    ## intervention   comparator 
    ##           12           24

``` r
expected_per_year >= 5
```

    ## intervention   comparator 
    ##         TRUE         TRUE

``` r
stopifnot(
  identical(expected_per_year, c(intervention = 12, comparator = 24)),
  all(expected_per_year >= 5)
)
```

Multiplying person-trials by the horizon ignores early loss, death and
the end of data. The calculation also ignores repeated contributions by
one person. Compare each arm and year with the threshold. A threshold of
15 would already exceed the intervention bound.

The [feasibility
assessment](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.html#feasibility-after-s2-s3_feasibility)
uses the estimated censoring weights before effect estimation. It
reports passing estimands and reportable horizons. Eligibility counts by
arm include exclusions for an outcome during enrollment. It gives no
post-baseline event count, rate, expected count or effect estimate. The
verdict still depends on observed outcomes through the pooled rate.

## Counts and rates

Attrition distinguishes persons from person-trials. The results text
counts observed events, at most one per person-trial. Rates per 10,000
person-years use weighted events and weighted person-years, with 52.25
weeks per year. Divide the stored `rate_per_100000py` by ten for this
scale.

## Protocol adherence

The unweighted counts describe how much per-protocol follow-up each arm
keeps. swereg counts enrolled person-trials before it attaches outcomes.
The counts therefore use no outcome.

A person-trial is observed at week $`t`$ if $`t\leq\min(r,g,m,a)`$. The
boundaries are the record end $`r`$, first observation gap $`g`$, death
$`m`$ and administrative end $`a`$. Ignore absent boundaries. An
observed person-trial is on protocol if it never deviates or
$`t\leq d`$, where $`d`$ is the deviation boundary. Both comparisons
include the boundary. A deviation at time zero gives no week on
protocol.

For each arm $`a`$ and week $`t`$, `N (ITT)` counts observed
person-trials and `N (PP)` counts those still on protocol. The
percentage is $`100\,N^{\mathrm{PP}}_a(t)/N^{\mathrm{ITT}}_a(t)`$. It is
undefined if no person-trial remains observed.

Counts run from week 1 through the last follow-up week in the raw
enrollment panel. An extended [feasibility
horizon](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-feasibility-horizon)
can take counts beyond the longest reported follow-up. The
`Protocol adherence` sheet shows weeks 13 and 26 and each multiple of 52
up to that last week.
