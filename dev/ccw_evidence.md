# Evidence for clone-censor-weight

This file states every criterion before the evidence runs. The criteria are fixed at the start of the runs. The evidence stores the md5 of this file, of the summary and of the check at that time. Do not change a criterion, a cell, a seed or a planned number after the start. A criterion that fails stops the release, unless the maintainer accepts it under "Accepted misses".

A later correction of the check or of the summary is allowed only for an error in the script. The section "Corrections after the start" MUST list each one, and the check script prints every file that changed.

`dev/ccw_evidence_blocks.R` holds the plan and makes each block. `dev/generate_ccw_evidence.R` runs the blocks and makes the summary, and `dev/check_ccw_evidence.R` applies the criteria. The generator and the exact truth are in `tests/testthat/helper-ccw_simulate.R`. They call no swereg function. Cell H is in `dev/ccw_evidence_gformula.R`.

## What was known when these rules were set

The limits come from the contract, and the maintainer approved them. The pilot of cells A, B, S and G was known, with the engine that is tested here. Cells C to F are new. I set them with the known censoring probabilities and estimated treatment weights, in 200 to 400 data sets each. I did not look at the bias of the engine in these cells. I changed E and F once or twice before I fixed them:

- **E:** the first version had a risk of 1%. With 6,000 women, 1 to 2 of 10 intervals were missing at week 30, because an arm had no event. It and a second version with a higher risk had about 87 women in the long arm, and single weights up to 398. The version below has a risk of 2.6% without treatment, and about 215 women.
- **F:** the first version had weights up to 2,188, and the mean error of the known probabilities was -51 (SE 26) per 10,000. The version below still has a median largest weight of 49, against 12 in A. With the known probabilities, the RD of 36 weeks at week 60 was off by -28 (SE 19) in 400 data sets. So F can have a bias from its weights, also with correct models.

## The cells

All probabilities are per week. All cells have an enrollment period of 4 weeks. X is a baseline risk factor. Z is a risk factor that changes every 4 weeks. M is a side effect of treatment that can begin in any treated week. e is the treated week. The minima are durations of the first course in weeks.

| Cell | Women | Enrollment periods | Minima | Follow-up | Purpose |
|---|---:|---:|---|---:|---|
| A | 10,000 | 6 | 12, 36 | 60 | Main case, with a strong side effect |
| B | 10,000 | 6 | 5, 36 | 60 | Early decisions, stops that peak at treated weeks 4 and 8, loss after a restart |
| C | 10,000 | 6 | 12, 36 | 60 | Unequal periods, too few comparators, staggered end of follow-up |
| C_late | 10,000 | 6 | 12, 36 | 60 | As C, but the late risk differs between periods. **Expected to miss, no gate** |
| D | 10,000 | 6 | 12, 36 | 60 | No effect on outcome, death or Z |
| E | 10,000 | 6 | 12, 36 | 60 | Rare outcome, few women in the long arm |
| F | 20,000 | 6 | 12, 36 | 60 | Strong confounding, large weights. **Reported, no gate** |
| S | 10,000 | 6 | 26, 52 | 60 | Stops that peak at each 13th treated week |
| G | 20,000 | 13 | 52, 260 | 312 | Long durations, six years |
| H | 20,000 | 1 of 1 week | 12 | 24 | Comparison with the g-formula of `gfoRmula` |

The equations below are log odds. A cell that is not named has the equation of "all others".

| Decision or event | Cells | Log odds |
|---|---|---|
| Start | A, B, D, E, S | -5 + 0.5 X + 0.8 Z + 0.01 min(week, 24) |
| | C, C_late | -5.2 + 1.8 exp(-((week - 18) / 8)² / 2) + 0.5 X + 0.8 Z |
| | F | -5.3 + 0.8 X + 1.2 Z + 0.01 min(week, 24) |
| | G | -6.5 + 0.5 X + 0.8 Z + 0.005 min(week, 52) |
| Stop of the first course | A | -4.2 + 0.3 X + 0.6 Z + 1.5 M + 0.5 exp(-e / 10) |
| | B | -4.4 + 0.3 X + 0.6 Z + 1.2 M + 2.5 (e is 4 or 8) |
| | C, C_late, D | -4.2 + 0.3 X + 0.6 Z + 1.2 M + 0.5 exp(-e / 10) |
| | E | -3.6 + 0.3 X + 0.6 Z + 1.2 M + 0.5 exp(-e / 10) |
| | F | -4.5 + 0.6 X + 1.0 Z + 1.7 M + 0.5 exp(-e / 10) |
| | S | -5 + 0.3 X + 0.6 Z + 1.2 M + 2.5 (e is 13, 26, 39, ...) |
| | G | -6.2 + 0.3 X + 0.6 Z + 1.2 M + 1.5 exp(-e / 20) |
| Loss | B | -6.5 + 0.3 X + 0.5 Z + 2 (restarted) |
| | G | -8 + 0.3 X + 0.5 Z + 0.3 (restarted) |
| | all others | -6.5 + 0.3 X + 0.5 Z + 0.3 (restarted) |
| Outcome | A | -6.2 + 0.7 X + 0.9 Z + 1.2 M - 0.6 (on treatment) |
| | B, S | -6.2 + 0.7 X + 0.9 Z + 0.8 M - 0.6 (on treatment) |
| | C, C_late | as B, plus 0.4 (1 - min(week, 40) / 40). C_late adds 0.03 max(week - 40, 0) |
| | D | -6.2 + 0.7 X + 0.9 Z |
| | E | -8.7 + 0.7 X + 0.9 Z + 0.8 M - 0.6 (on treatment) |
| | F | -6.6 + 0.9 X + 1.2 Z + 1.2 M - 0.6 (on treatment) |
| | G | -8.4 + 0.7 X + 0.9 Z + 0.8 M - 0.6 (on treatment) |
| Death | G | -9.2 + 0.6 X + 0.8 Z |
| | all others | -7.8 + 0.6 X + 0.8 Z |
| New Z | D | -1.4 + 0.6 X + 2.2 Z |
| | all others | -1.4 + 0.6 X + 2.2 Z - 0.5 (on treatment) |

- **Weeks** in these equations count from the first enrollment period.
- **Side effect:** a treated woman gets M with probability 0.06 and keeps it with 0.9. After a stop she keeps it with 0.6.
- **Restart** has probability 0.03, but 0.08 in B and 0.01 in G. A restarted course stops with probability 0.05.
- **From the fifth week after the start only,** treatment and M change the outcome, and a restart changes the loss. Death has no direct term for treatment or M: they change it through Z. So treatment does not change who reaches time zero.
- **C and C_late** draw 10 comparators for each starter. In one data set, the first two of the 6 periods had that many, and the last four did not. The study ends in calendar week 63. So the first period has 60 weeks of follow-up, and the last one has 40. From calendar week 40 on, the weekly risk in C, given X, Z, M and treatment, is the same for all periods. The marginal risk is not, because the women of the periods differ. See "Late risks in C".
- **All other cells** draw 2 comparators for each starter, and all periods have the full follow-up.

**Cell H** has one entry week and one risk factor L that changes every week. Nobody is lost, because loss that depends on L would make the g-formula model of L slightly wrong. Its equations are in the list `GF` of `dev/ccw_evidence_gformula.R`. The g-formula has correct models for L, treatment, outcome and death. It takes the static strategies "never treated" and "treated in weeks 0 to 11, then the usual pattern".

## The truth

The truth of each data set is the exact mean risk of its sampled woman-trials, by recursion. The sample is read from the enrollment records, before the weekly panel is built. The script stops a replicate when the panel does not hold exactly these woman-trials, with the same arm and time zero. In C and C_late the truth includes all periods, up to week 60. In H it is the exact risk of the population. Bias is the mean of estimate minus truth over the replicates.

**Check of the truth.** The exact risks are compared with forced histories, in which the women follow the strategy.

- Each arm of A, B, D, E, F, S, G and H has 2 million histories, as 20 blocks of 100,000. The start is in the first period.
- Each arm of C and C_late has 2.4 million histories, as 24 blocks. They are spread evenly over the 6 periods, and each period is compared on its own.
- This gives 118 comparisons. Each of them MUST have an absolute difference of at most 4 SE. For correct risks, the chance of one or more misses is below 1%.
- Each block counts its histories once. Every period MUST have exactly the planned number.
- The complete check runs first. When it fails, no replicate is made.
- The check script calculates each ratio again from the stored risks.

### Late risks in C

Follow-up ends at one calendar date. So after week 40, the engine has the early periods only, and their weekly risks stand for all periods. The women of the periods differ, so an exact engine does not reach the truth. It reaches the limit: the value in a very large sample, which the recursion gives exactly.

**In C, the arm risks at week 60 are compared with the limit** in rules 1, 2 and 3. The limit is that of the enrollment population of each replicate, so estimate minus limit gives the bias and its SE. The distance to the truth is reported beside it. All other comparisons in C stay against the truth: week 30, the RDs, the coverage and the log RR. Up to week 40 the limit and the truth are equal.

**This was decided before any evidence run.** The reason is the design of the cell, and not a result of the engine. Against the truth, C would fail with an exact engine: the difference is about the limit of rule 1, and more than 5 of the expected SE of the never risk.

These are the exact values per 10,000 at week 60, for the woman-trials of 2 data sets:

| Cell | Arm | Truth | Limit | Difference |
|---|---|---:|---:|---:|
| C | never | 2,658.9 | 2,679.6 | 20.7 |
| C | 12 | 2,184.8 | 2,204.5 | 19.6 |
| C | 36 | 2,032.7 | 2,052.1 | 19.4 |
| C_late | never | 3,400.5 | 3,253.3 | -147.2 |
| C_late | 12 | 2,866.2 | 2,730.2 | -135.9 |
| C_late | 36 | 2,690.3 | 2,556.8 | -133.5 |

The limits of the RDs in C are within 0.00013 of the truth. The limits of the log RRs are within 0.002 of the truth, and rule 4 allows 0.05.

800 data sets with the known censoring probabilities support this. Their seeds are not in the evidence. The bias against the truth at week 60 was 21.0 (SE 4.8) per 10,000 for never and 14.3 (SE 4.5) for 12 weeks. For 36 weeks it was 5.5 (SE 7.6). At week 30 it was at most 0.4 for each arm.

The evidence also reports the exact risks of each period of C and C_late at weeks 40 and 60.

## Quantities

Each cell has 12 quantities for each kind of weight: the risk of three arms and three risk differences (RDs), at the middle and at the end of follow-up. The three RDs are each minimum against never, and the longer against the shorter minimum. The log risk ratio (RR) against never comes in addition. The two kinds of weight are untruncated, and truncated at the 1st and 99th percentiles in each arm and week. The truncated result is the primary one.

## Criteria

The bias is against the truth, except for the arm risks of C at week 60, which are compared with the limit.

SE is the Monte Carlo standard error: the SD of the errors, divided by the square root of the number of replicates.

| Rule | Cells | A miss is |
|---|---|---|
| 1. Untruncated bias, size | A to E, G, S | an absolute bias of a risk or RD above 0.002 |
| 2. Untruncated bias, chance | A to E, G, S | an absolute bias of a risk or RD above 3.5 SE |
| 3. Truncated bias | A to E, G, S | an absolute bias of a risk or RD above 0.005 |
| 4. Log RR against never | A to D | an absolute bias above 0.05, for either kind of weight |
| 5. Precision | A to E, G, S | an SE above 0.0007 for any untruncated RD |
| 6. Coverage, untruncated | A, C, E, G | an interval of an RD that holds the truth in fewer than 92% of the replicates |
| 7. Coverage, truncated | A, C, E, G | the same, below 90% |
| 8. Fixed weights | A, C, E, G | a mean bootstrap SE of an RD, divided by the SD of its errors, outside 0.90 to 1.10. It applies to both kinds of weight |
| 9. Negative controls | A | an absolute bias of a control of 3.5 SE or less. Only the untruncated RD of the longest arm (36 weeks) against never counts |
| 10. Comparison with the g-formula | H | an absolute mean of the paired difference (RD of the engine minus RD of the g-formula, on the same data) above 0.002, or above 3.5 of its paired SE. Untruncated, at weeks 12 and 24 |
| 11. Truth | all | a comparison above 4 SE |

- **F and C_late are reported without a gate.** The report of F has three parts: the bias against the truth, the paired difference from the analysis with the known censoring probabilities, and the weights. A missing block or an error in F still fails.
- Rules 1 to 8 apply at both horizons and to each risk or RD that they name. One miss fails the evidence.
- **Rule 10** compares RDs, and equal errors in both arms cancel there. So the evidence also reports the arm risks of both methods against the exact truth, without a gate.
- **Rule 9** has two controls: no weights, and models that see the values at entry only. Each of them MUST miss, at both horizons. The control without weights runs in all replicates of A, also those that rule 5 adds. The control with entry values runs in the first 500.
- **Coverage** is of the 95% percentile interval with 500 draws and fixed weights. A bound that equals the truth holds it. In G, all replicates of the cell count, also those that rule 5 adds.

**Nothing may be absent.** The check script lists every expected combination of run, analysis, kind of weight, quantity, arm, reference arm and horizon. A combination that is missing, that occurs twice, or that is not in the list is a miss. Each combination MUST count every replicate of its analysis. The same holds for the comparisons of the truth.

The reports without a gate MUST be complete too: the weights of each analysis and arm, the exact risks by period, the statuses, the versions and the session. A number that is missing in a required field is a miss, also a count. The seeds of a run MUST be one series without a gap.

**Undefined results stay in the denominator.**

- A missing or infinite bound counts as an interval that does not hold the truth.
- An undefined risk or RD in any replicate fails the cell. This holds for F and C_late too.
- A replicate that stops with an error fails the cell, also in F and C_late. The script keeps the message.
- In A to D, an undefined log RR may occur in at most 5% of the replicates. The bias uses the others.
- A mean of the log RR needs one replicate with a defined value, and an SD needs two. With fewer, the summary has no number there, and that alone is no miss.
- In E, an undefined log RR MUST have a status that names the reason. The statuses are counted and reported.
- In rule 8, a replicate without a bootstrap SE fails the rule.

**False alarms.** An SE of 0.00065 puts the limit of 0.002 at 3.1 SE. A method without any bias then misses rule 1 with a probability of about 0.2% for each of the least precise RDs. Over all cells and quantities, the chance of at least one false miss in rules 1 and 2 is a few percent. A miss is not rerun with new seeds. It is examined on the same seeds and reported.

This chance does not include rules 3 to 11. **The limits of coverage apply to the observed percentage.** A method with a true coverage of exactly 92% (or 90%) fails that rule about half the time, for each RD and horizon.

## Replicates and seeds

The planned number gives an expected SE of 0.00065 for the least precise RD. It comes from the SD in the pilot, or in the 200 to 400 data sets with the known probabilities.

| Run | SD of the least precise RD | Replicates | Seeds |
|---|---:|---:|---|
| A | 0.0280 | 1,900 | 100001 to 101900 |
| B | 0.0233 | 1,300 | 200001 to 201300 |
| C | 0.0236 | 1,400 | 300001 to 301400 |
| C_late | 0.0350 | 300 | 350001 to 350300 |
| D | 0.0219 | 1,200 | 400001 to 401200 |
| E | 0.0143 | 700 | 500001 to 500700 |
| F | 0.0378 | 3,500 | 600001 to 603500 |
| S | 0.0197 | 1,000 | 700001 to 701000 |
| G, bias and coverage | 0.0154 | 600 | 800001 to 800600 |
| A, coverage, 6,000 women | n/a | 1,000 | 150001 to 151000 |
| C, coverage, 6,000 women | n/a | 1,000 | 370001 to 371000 |
| E, coverage, 6,000 women | n/a | 1,000 | 550001 to 551000 |
| H | 0.0056 (difference) | 200 | 900001 to 900200 |

- **More replicates.** When rule 5 fails after the planned number, the script adds blocks of 100 seeds, up to twice the planned number. It looks at the SE only, and not at the bias. The next seeds follow directly. When rule 5 still fails at twice the number, it is a miss.
- **C_late, F, H and the three separate coverage runs** (A, C and E with 6,000 women) never get more replicates. G extends for precision, and its coverage uses every extension.
- **The SE of a coverage of 92%** is 0.9 points with 1,000 replicates, and 1.1 points with 600. 
- **The SD of rule 8** has a relative SE of about 2% with 1,000 replicates and 3% with 600. In E it is larger, because single weights can be large.
- **Seeds of H:** the seed of a replicate generates the data, and it is also the `seed` argument of `gformula()`.
- **Seeds of the forced histories:** 2,000,000 + 10,000 c + 1,000 a + b. c is the number of the cell in the order A, B, C, C_late, D, E, F, S, G, H. a is 1 for never, 2 for the shorter and 3 for the longer minimum. b is the block, from 1 to 20 or 24.
- **Seeds used before,** and not used here: 1 to 2000, 5001 to 9031, 1,010,001 to 1,056,002 (the earlier truth check) and 20,000,001 to 20,100,800. The tiny run, which tests every step, uses the seeds of this plan plus 10,000,000.

## Cost

Measured with 10 processes at the same time, one thread each, on a machine with other work. The table takes the slower measurement when there are two.

| Run | Seconds per replicate | Hours on 10 cores |
|---|---:|---:|
| A, with both controls for 500 | 20 | 1.1 |
| B | 13 | 0.5 |
| C and C_late | 14 | 0.7 |
| D | 9 | 0.3 |
| E | 11 | 0.2 |
| F, with the known probabilities | 16 | 1.6 |
| S | 10 | 0.3 |
| G, with 500 draws | 64 | 1.1 |
| Coverage: A, C, E, with 500 draws | 9, 13, 7 | 0.8 |
| H | 35 | 0.2 |
| Truth: 60 blocks of G at 15 s, 40 of H at 1.4 s, 504 others at 3 s | n/a | 0.1 |
| **Total** | | **6.7** |

With twice the replicates in A to E, G and S, the total is about 10.7 hours. G needs 2.3 GB for each process, that is 23 GB for 10. The other cells need about 1 GB or less for each process.

## Files

- Each run and block of 10 seeds is one file, and so is each block of forced histories. A call that stops goes on at the next missing block.
- Each file holds its own name, its seeds, and the md5 values of the code that made it. The script stops at a file with another name, other seeds or other code.
- `vignettes/tte-ccw-evidence.rds` holds the summary, the record of each run, the truth check, the reports, the md5 values, the versions and the session information.
- The script prints no estimate while it runs. When it adds replicates it looks at the SE only.

**The code of a block** is the engine, the estimator files of `.VAL_ESTIMATOR_FILES`, the generator of the histories, cell H and `dev/ccw_evidence_blocks.R`. A change of one of them voids the finished blocks. The evidence takes the md5 values from the start of the runs. The script compares them with the files before it saves, and the check compares them again.

**The report files** are this document, `dev/generate_ccw_evidence.R` and `dev/check_ccw_evidence.R`. A correction there does not void a block. The evidence holds their md5 values at the start and when the summary was made.

The md5 of an R file is that of its parsed code, so a comment or a new line break does not change it. This document has its plain md5. `Rscript dev/check_ccw_evidence.R --md5` prints all values. These are the values of the files that belong to clone-censor-weight, at the start:

| File | md5 of the parsed code |
|---|---|
| `R/tte_ccw_panel.R` | `cf6afa915a87d325a5a096c23d8350a8` |
| `R/tte_ccw_weights.R` | `3ffaecbc0ec2ded4875db795c280b47f` |
| `R/tte_ccw_risks.R` | `192e1b46adb2bf4f987fd0022fff9e77` |
| `tests/testthat/helper-ccw_simulate.R` | `5ebcc9b05c6aef22684dd684f8a7348d` |
| `dev/ccw_evidence_gformula.R` | `64ff8f841c476c2bcd71bca084a834aa` |
| `dev/ccw_evidence_blocks.R` | `0a46c63ff7d8a7e165c4d79255f679cf` |
| `dev/generate_ccw_evidence.R` | `f6a3c14f74344f223d08d528d230842e` |
| `dev/check_ccw_evidence.R` | `b8dd94edb65878995edba5d8253772a4` |

`dev/check_ccw_evidence.R` prints every miss, and stops with an error unless the misses are exactly those under "Accepted misses". `tests/testthat/fixtures/ccw-evidence-faulty.rds` is a stored faulty example. `test-ccw-evidence.R` runs the script on it, and also gives the rules one fault for each criterion.

## Corrections after the start

The runs started on 2026-12-31 at 08:18. Nobody had looked at a bias, a coverage or a risk of the engine when these corrections were made. No criterion, cell, seed or number of replicates changed, and no block is void.

**2026-12-31, after a review of the scripts:**

1. **Summary:** the evidence now has the md5 values that the summary took at its own start. Before, it read them again when it saved, so a later version of a script could appear as the one that was used.
2. **Summary:** `--summarise` makes the summary of finished blocks and makes no block. The final evidence comes from such a call after the runs, because the running process has the script from before these corrections.
3. **Check:** it requires every named field of the run records, a label for each status, and the versions of R, mgcv and gfoRmula. Before, a field that was absent could pass.
4. **Check:** an undefined log RR that this document permits no longer needs a mean or an SD that cannot exist. The limit of 5% in A to D stays.
5. **Check:** the SE of each truth comparison MUST be above 0.
6. **This document:** it now says which coverage runs extend, and when the log RR has no mean or SD.

**2026-12-31, after the runs:**

7. **Check:** it holds the list of accepted misses. It passes only when the misses are exactly that list. No criterion changed.
8. **This document:** it has the section "Accepted misses", and says when the check stops.

## Accepted misses

The evidence misses its criteria 18 times. Richard White, the maintainer, accepted these misses on 2026-12-31. The criteria stay as they are, and the release does not claim that they are met.

All 18 are for the RD of the arm of 36 weeks, in the coverage runs with 6,000 women. The numbers are for weeks 30 and 60. Coverage is in percent, and the ratio is the mean bootstrap SE divided by the SD of the errors. "Met" means that the rule holds there.

| Run | Rule | Weights | 36 against never | 36 against 12 |
|---|---|---|---:|---:|
| E | 6. Coverage, at least 92% | untruncated | 87.8, 82.2 | 88.7, 81.9 |
| E | 7. Coverage, at least 90% | truncated | 87.9, 82.4 | 88.7, 81.8 |
| E | 8. Ratio, 0.90 to 1.10 | untruncated | 0.801, 0.777 | 0.745, 0.721 |
| E | 8. Ratio, 0.90 to 1.10 | truncated | 0.856, 0.846 | 0.810, 0.804 |
| C | 6. Coverage, at least 92% | untruncated | met, 91.6 | met, met |
| C | 8. Ratio, 0.90 to 1.10 | untruncated | met, met | met, 0.897 |

**Why they were accepted:**

- **E has few outcomes in the long arm:** a mean of 6.5 in the later runs of the same design. A mean of 127 women are in the arm, and their effective number is 59 without truncation. A few people with large weights carry the rare outcomes, so many data sets have few or none of these people. The interval is then too narrow.
- **C misses by less than one percentage point**, once for each rule, and only without truncation. Its long arm has a mean of 44 women. The primary result, with truncated weights, meets the rules.
- **The article states the limit.** Table 4 of `vignettes/tte-clone-censor-weight.Rmd` shows the coverage by the number of outcomes in the longest arm, from the later runs in `dev/ccw_evidence_scale_plan.md`.

`CCW_ACCEPTED` in `dev/check_ccw_evidence.R` holds the list by rule, run, contrast, week and kind of weight. A new miss fails the check, and so does an accepted miss that is gone.
