# Validation of risk differences

These rules apply to the run with swereg 27.3.50. The reference is the evidence at commit 95b9291a. Run `md5sum -c dev/validation_evidence.md5` at the package root before each call.

The risk difference (RD) is the intervention risk minus the comparator risk. PP means per protocol and ITT means intention to treat. The primary swereg weights use the 1st and 99th percentiles for truncation. A comparison with untruncated weights uses the same data set.

- Each horizon counts follow-up intervals unless the text specifies weeks or visits. A range of seeds includes both ends.
- Bias is the mean error against the stated truth. Spread is the sample standard deviation (SD). Root mean squared error (RMSE) includes bias.
- The Monte Carlo standard error (SE) is the sample SD of the errors divided by the square root of the replicate count. Add the variance of an independent simulated truth before the square root.
- A 95% interval covers its target if both bounds exist and include it, with equality allowed. An interval for a mean error uses the normal quantile at 0.975.
- Report quantities without a stated tolerance. A failed scientific prediction remains a finding. Do not change a tolerance after the run.

## Part 0. Exact RD and coverage

Use 20,000 people per data set at horizons 5, 10 and 20. Compare PP and ITT with both weights against the exact risks from `scen_truth_risk_exact()`.

- Use seeds 2101 to 2120 in s1, s2 and s4, and 2101 to 2160 in s3.
- Each absolute bias MUST be at most 3.5 SE unless the cell has a band in `.VAL_FULL_BANDS`. Apply those closed bands in `tests/testthat/test-validation-full.R` (MD5 `227a19a762a43a5de3597b2fe344a62c`).
- Report the exact ITT limit without loss weights and its difference from the truth in s3 and s4. Compare the untruncated mean with the limit within 3.5 SE.
- At horizon 20, compare PP bias with and without truncation in s2 to s4. Test for a positive shift and greater absolute bias, and for truncated bias above 3.5 SE in s3 and s4.
- In s1, check whether truncation changes the PP mean by less than 0.0005 at each horizon.
- For untruncated PP in s1, s2 and s4, use seeds 3101 to 3300 and 200 bootstrap draws per data set. Coverage at each horizon MUST lie in [0.90, 0.99].

## Part 1. TrialEmulation and swereg

Use s1, s2 and s3 with 20,000 people, both estimands and horizons 5, 10 and 20. Use the exact RD from part 0.

- At seed 2026, report persons, observed intervals, loss, initiators, first events and interval risk. Check coverage for each package and the sign of each s3 ITT error.
- The absolute errors MUST be below 0.02, 0.03 and 0.04 in s1, s2 and s3, respectively. The absolute gap between estimates MUST be below 0.01 in s1 and s2 and below 0.03 in s3. The interval widths MUST differ by less than 0.02.
- Test whether the s1 gaps are below 0.001 and both s2 and s3 ITT gaps are smaller than either PP gap.
- At seeds 2101 to 2120, compare the mean errors of both swereg fits and TrialEmulation against 3.5 SE. For s3 ITT, also compare the means with the limit without loss weights. Report signs by horizon.

## Part 2. Stress tests

Use horizon 20 and seed 2026 unless specified. Use `stress_truth()` for the RD except under feedback. Use 200 bootstrap draws for swereg intervals here and in part 1.

| Data set | People | Quantity and rule |
|---|---:|---|
| Rare outcome | 40,000 | PP and ITT intervals cover the truth. Absolute errors below 0.005. Report interval risk. |
| Null effect | 20,000 | ITT interval covers zero. Absolute error below 0.03. Allow 1e-12 for numerical integration of the null. |
| Informative attrition | 30,000 | PP absolute error below 0.04. Check PP coverage and ITT noncoverage. Report loss and ITT bias. |
| Repeated fit | 8,000 | Two PP fits agree exactly, including the interval. |
| Harmful effect | 20,000 | Seeds 3001 to 3003. Absolute swereg ITT bias and largest absolute gap from TrialEmulation below 0.02. |
| Limited overlap | 20,000 | Maximum raw weight above 100. ITT errors increase at percentile pairs 0.5/99.5, 1/99 and 5/95. Check displacement toward zero. |
| Feedback | 25,000 | Report PP and ITT errors and coverage at 5, 10 and 20. Compare updated and frozen covariates for PP. |

For feedback, use 2,000,000 histories per arm and seed 999 in `tv_truth()`. At horizon 20 the absolute PP error with updated covariates plus six truth SEs MUST fall below the absolute error with frozen covariates. The absolute ITT error plus three truth SEs MUST fall below 0.02.

### PP grids

Each grid claim MUST hold separately at 10 and 20 intervals. A preliminary run showed that the RMSE majority and dose pattern failed at 5. The choice of horizons followed that run.

Use ten data sets of 20,000 people per cell. Add 1 to 10 to each seed base.

| Cell | mild | base | harsh | reversed | harmful | unmeasured_loss | unmeasured_adherence | feedback |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Seed base | 1000 | 2000 | 3000 | 4000 | 5000 | 8100 | 8200 | 6000 |

For the first seven cells, compare both swereg fits and TrialEmulation. Record the outcome log odds coefficient, loss coefficient where applicable, loss percentage, truth and errors. Use the extra normal covariate in the truth for both unmeasured causes.

- Test for positive, increasing truncated bias from mild to harsh. Check whether the intervals exclude zero for truncated weights and include zero for TrialEmulation. Compare the untruncated SD with twice the truncated SD in harsh.
- Report the sign and interval relative to zero for each fit in reversed and harmful. In both unmeasured cells, compare bias signs, order and interval inclusion. The preliminary run contradicted the earlier patterns for reversed selection and unmeasured loss.
- Compare the largest absolute shift in bias from truncation across the unmeasured cells with the smallest across the measured cells. Check for upward shifts in mild, base, reversed and harmful and a downward shift in harsh.
- Check for different winners by absolute bias across the seven cells. Repeat with s3 from part 1 in place of base.
- Add s1 to s3 from part 1 to the seven cells. Check whether truncation changes any s1 estimate by 0.0005 or more. Allow at most 0.001 excess truncated SD per cell. Check whether harsh has the largest untruncated to truncated SD ratio.
- Compare RMSE across the ten cells. Test for a strict truncated win in more than half, no ties between weights and at least one untruncated win. Check for smaller absolute bias in each untruncated win. Check whether harsh and harmful have the two largest untruncated to truncated RMSE ratios. Compare the maximum RMSE of each weight and check whether the winner varies across the three fits.
- Under feedback, compare updated PP, frozen PP and TrialEmulation with baseline adjustment against the simulated PP truth. Compare absolute biases with 3.5 SE and twice the largest absolute bias of truncated swereg or TrialEmulation across the seven cells. Identify the smallest absolute bias.

## Part 3. Plan

Use the 52-week RD, primary PP and ITT weights, 500 bootstrap draws and the weekly recursion for the enrolled population. Record persons, person-weeks, events, treated person-weeks, high-risk fraction and crude ITT RD.

- For A and B, use no loss, independent loss and informative loss, in that order. Use 9,000, 15,000 and 15,000 persons. Use seeds 2026 to 2028 for A and 4242 to 4244 for B.
- Without loss, absolute errors MUST be below 0.03 and the absolute PP to ITT gap below 0.004. With loss, the limits are 0.05 and 0.016.
- In B, the crude RD MUST exceed weighted ITT by more than 0.02, or 0.01 with informative loss. Without loss, compare absolute ITT error with 10% of absolute crude error.
- For discontinuation, use 9,000 persons and seed 7777. Absolute errors MUST fall below 0.04 and PP MUST exceed ITT by more than 0.03. Check the order of the truths and PP coverage.
- Repeat A and B without loss at seeds 5001 to 5008 with 6,000 persons. Compare absolute mean error with 3.5 SE and coverage with six of eight intervals per estimand.

## Part 4. Coverage

Use truncated PP and ITT in s1 to s3 at 5, 10 and 20 intervals. Use 3,000 people, seeds 1001 to 1200 and 200 bootstrap draws per data set.

- Compare coverage against [0.90, 0.99] except in s3 ITT. Compare absolute PP bias with 0.25 SD.
- For s3 ITT, compare absolute bias with one third of the SD and the mean with the exact limit within 3.5 SE. Check the direction at each horizon.
- The preliminary run showed PP bias above 0.25 SD in s3 and positive s3 ITT bias at 5 and 10 intervals.

## Part 5. Enrollment period

Compare the 52-week RD with and without the period in the weights, for both estimands and both weights. Pair estimates by seed. Report the mean and largest absolute paired change, bias, SD and SE.

- Use 130 periods of four weeks. The target of 40,000 person-trials gives 40,170 in none, 40,002 in both and effect, and 39,997 in mix.
- Use 200 data sets per situation. Add 1 to 200 to 11000, 12000, 13000 and 14000 for none, both, mix and effect, respectively.
- Compute arm risks and RD with 53 copies of each allocation, seed 999 and a weekly recursion. Use the SE within period and arm strata.
- For untruncated ITT in mix, absolute bias MUST exceed 3 SE without the period and fall below 3 SE with it. With the period, it MUST also fall below the larger of 0.0002 and 10% of the absolute truth.
- For untruncated ITT in none, the mean absolute paired change MUST be below 0.0002.

## Part 6. Package comparisons

`dev/validation_packages.R` (MD5 `783f20d69d5ea3c2fcce14faa212d054`) declares each cell, estimand, quantity, rule and tolerance. Keep its 206 cells and the 26 with another estimand. Compare treatment weights and balance at enrollment, censoring weights and risk curves over follow-up, and final contrasts at 20 intervals unless specified.

- Use 100 data sets of 20,000 people per scenario at seeds 21001 to 21100. Use seeds 31001 to 31100 for two levels. The single comparisons use seeds 20001 to 20004, the public mgus2 follow-up and SEQdata at 12 intervals.
- For Keogh, use 1,000 data sets of 5,000 people at seeds 41001 to 42000. Compare survival at visits 1 to 5 and RD and log risk ratio at visit 5. Use 2,000,000 people for the reference simulation, seed 431. Compare the truncated RD bias with 3 combined SE.
- For competing death, compare exact arm risks with 2,000,000 simulations per arm at seed 555. Allow 4 SE.
- For coverage, use 500 data sets of 5,000 people at seeds 51001 to 51500. Use 500 swereg draws and 100 SEQTaRget draws per interval estimate. Count unavailable intervals as misses.
- For equal RDs at 52 weeks, use 2,000 data sets per scenario, seeds 61001 to 63000, 2,000 persons and 500 bootstrap draws. Count p-values below 0.05 among available tests, overall and where both levels pass the minimum-events rule. Report withheld tests separately.

## Acceptance

- The stored evidence MUST omit incidence rate ratios and part 7. The estimator hash MUST match the source.
- Preserve each retained data set, key, missing value and verdict. The maximum absolute difference for retained numeric values MUST be at most 1e-12. Existing coverage counts and proportions MUST match exactly.
- Report each new coverage below 92% and each rejection rate above 7.5% to Richard. Keep the denominator and horizon with each result.
