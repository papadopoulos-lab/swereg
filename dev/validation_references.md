# References of the validation, and the claim that each supports

An AI agent (Claude) made this list on 2026-12-25. It retrieved the full text of each paper from PubMed Central or arXiv. It did not read each paper from start to end. It searched each text for the claim and read the passages that it found, and it read the simulation section of Keogh 2023. A verdict below covers the named passage only. No supplement was opened.

The list covers the ten papers of the plan. Later on 2026-12-25 the agent searched each full text for its quotation again. All quotations are there, under the section that is named. No paper was seen only as an abstract.

Each claim links to its section in the swereg articles. Each quotation is copied from the paper and has at most 25 words.

| Paper | Verdict |
|---|---|
| Cole and Hernán 2008 | supports |
| DeMonte 2024 (arXiv 2403.18115v1) | supports |
| Danaei 2013 | supports the design. It gives no support for death as a competing event |
| Young 2020 | supports |
| Austin 2016 (Circulation) | supports |
| Austin 2016 (Statistics in Medicine) | supports a bootstrap. It does not support a bootstrap with fixed weights |
| Hernán 2008 | supports |
| Keogh 2023 | supports nested trials with weights. Its bootstrap refits the weights |
| Knol and VanderWeele 2012 | supports in part. swereg does not report one of the four items |
| Limozin 2025 | supports persons as the unit. Its interval is not the one of swereg |

## Cole and Hernán 2008

*Am J Epidemiol* 168(6):656-664, PMC2732954.

- Claim: truncation at the 1st and 99th percentiles can lower variance and increase bias ([Truncation](../vignettes/tte-weights.Rmd#truncation)).
- Section: "Weight truncation as a means to tradeoff bias and variance", with table 4.
- Quotation: "one can see the growing bias as the weights are progressively truncated. Simultaneously, one can see the increasing precision as the weights are progressively truncated."
- Verdict: supports. The paper shows the two effects in one data set.

## DeMonte 2024

arXiv 2403.18115v1.

- Claim: the treatment model holds a term for the trial, which is the enrollment period ([Treatment weights](../vignettes/tte-weights.Rmd#treatment-weights)).
- Section: appendix A.2, "Inverse probability weight estimation".
- Quotation: "is a column vector of functions of trial number and covariates"
- Verdict: supports. The model of the paper is one pooled logistic model of treatment, as in swereg.
- Note: section 1 warns about pooled estimates, which "may lack a clear interpretation when the treatment effect is heterogeneous across trials".

## Danaei 2013

*Stat Methods Med Res* 22(1):70-96, PMC3613145.

- Claim: one trial starts in each enrollment period, and the variance is clustered on the person ([Assignment procedures](../vignettes/tte-eligibility.Rmd#assignment-procedures) and [Inference](../vignettes/tte-risks.Rmd#inference)).
- Sections: 3.2.3, "Creating a sequence of non-randomised 'trials'", and 4.1, "Intention-to-treat analysis".
- Quotation: "we used a robust variance estimator to estimate conservative 95% confidence intervals"
- Verdict: supports.
- Finding: section 3.2.2 ends follow-up at death. A search of the text found no competing event. The paper therefore gives no support for the cumulative incidence of swereg. Young 2020 and Austin 2016 (Circulation) do.

## Young 2020

*Stat Med* 39(8):1199-1236, PMC7811594.

- Claim: the risk difference with death as a competing event is a total effect, which includes an effect through death ([Causal contrasts](../vignettes/tte-risks.Rmd#causal-contrasts)).
- Section: "Total effects" under "Counterfactual estimands when competing events exist".
- Quotation: "quantifies the total effect of treatment on the event of interest through all causal pathways between treatment and the event of interest"
- Claim: a weighted Aalen-Johansen estimator estimates that risk ([Weighted risks](../vignettes/tte-risks.Rmd#weighted-risks)).
- Section: "Total effects" under "Estimation of direct and total effects", equation 40.
- Quotation: "coincides with a weighted Aalen-Johansen estimator"
- Verdict: supports both.
- Note: the paper puts death before the outcome in each interval, and swereg puts the outcome before death. `SEQTaRget` uses a product of the same form as equations 38 and 40.

## Austin 2016, Circulation

*Circulation* 133(6):601-609, PMC4741409.

- Claim: the complement of the Kaplan-Meier curve is too high when death competes, so swereg uses the cumulative incidence ([Weighted risks](../vignettes/tte-risks.Rmd#weighted-risks)).
- Section: the abstract, and "Estimating Crude Incidence".
- Quotation: "analysts should use the cumulative incidence function, rather than the complement of the Kaplan-Meier survival function"
- Verdict: supports.

## Austin 2016, Statistics in Medicine

*Stat Med* 35(30):5642-5655, PMC5157758.

- Claim: a bootstrap gives the interval of a weighted analysis ([Inference](../vignettes/tte-risks.Rmd#inference)).
- Section: "Discussion".
- Quotation: "we recommend that the bootstrap estimator be used in all settings"
- Finding: the paper does not support a bootstrap that keeps the weights fixed, as swereg does. Its bootstrap estimates the propensity score again: "the propensity score is estimated within each bootstrap sample".
- Verdict: supports the bootstrap, and not the fixed weights. The paper studies a hazard ratio with one treatment weight for each person, and not a risk difference.

## Hernán 2008

*Epidemiology* 19(6):766-779, PMC3731075.

- Claim: an observational study can be analysed as a sequence of nested trials, pooled in one analysis ([Assignment procedures](../vignettes/tte-eligibility.Rmd#assignment-procedures)). The variance allows for repeated persons ([Inference](../vignettes/tte-risks.Rmd#inference)).
- Section: "The observational cohort as a sequence of nonrandomized 'nested trials'".
- Quotation: "we used the robust variance estimator to account for within-person correlation"
- Verdict: supports.

## Keogh 2023

*Stat Med* 42(13):2191-2225, PMC7614580.

- Claim: nested trials with weights for artificial censoring recover the marginal risk difference of sustained treatment, under time-dependent confounding. See the [simulation](../vignettes/articles/tte-comparison.Rmd#treatment-confounder-feedback-across-packages).
- Sections: 6.1.2, "Data generating mechanisms", with Table 2, and 6.2, "Results", with Table 3.
- Quotation: "In scenario 1 both methods give unbiased estimates of the risk difference at all time points."
- Verdict: supports.
- Finding: the bootstrap of the paper fits the weight models again: "The weights models and the MSM are fitted in each bootstrap sample".

The simulation was built again from the paper:

| Parameter | Value | Source |
|---|---|---|
| Visits | 5, at times 0 to 4, end at time 5 | section 6.1.2 |
| U | normal, mean 0 and standard deviation 0.1 | Table 2 says N(0, 0.1). The code of the authors (`dat_sim.R` in their GitHub repository) has 0.1 as the standard deviation |
| L at visit 0 | normal, mean U and standard deviation 1 | Table 2 |
| L at visit k | normal, mean 0.8 L - 1 A + 0.1 k + U, with L and A of visit k - 1 | Table 2, scenario 1 |
| Treatment | logit P = -1 + 0.5 L, and nobody stops | Table 2, scenario 1 |
| Hazard | 0.2 - 0.04 A + 0.015 L + 0.015 U | Table 2, scenario 1 |
| Persons | 5,000 | section 6.1.2. The code of the authors has 1,000 |
| Data sets | 1,000 | section 6.1.2 |
| Time | one interval for each visit | our choice. The paper has continuous time and an additive hazards model |
| Models of the packages | pooled logistic, with treatment by time and time squared | our choice |

- Note: the heading of Table 3 gives a factor of 10,000 for the bias. A factor of 100 fits the estimates and our simulated truth, so the comparison uses 100.

## Knol and VanderWeele 2012

*Int J Epidemiol* 41(2):514-520, PMC3324457.

- Claim: a study reports the effect in each level, and effect modification on the additive and the multiplicative scale ([Heterogeneity and subgroups](../vignettes/tte-risks.Rmd#heterogeneity-and-subgroups)).
- Section: the abstract, and "Effect modification".
- Quotation: "RRs, ORs or RDs for A within strata of X; (iii) interaction measures on additive and multiplicative scales"
- Verdict: supports in part.
- Finding: the first of the four items of the paper is the effect of each combination of treatment and level against one reference category. swereg reports the risks of each arm and level, and it does not report those contrasts.

## Limozin 2025

*Stat Methods Med Res* 34(10):2011-2033, PMC12541114.

- Claim: a bootstrap of persons gives the interval of the risk difference in nested trials ([Inference](../vignettes/tte-risks.Rmd#inference)).
- Section: 4.2, "Nonparametric bootstrap with the pivot method".
- Quotation: "patients as the resampling units"
- Verdict: supports persons as the unit.
- Finding: the interval of the paper is not the one of swereg. Its bootstrap estimates the weights in each sample, and its interval is a pivot interval. swereg keeps the weights and uses percentiles.
- Finding: the summary of the results warns about sparse data: "The performance of nonparametric bootstrap CIs was considerably affected by treatment arm imbalance and data sparsity".
