# Coverage by the number of outcomes: the plan of the runs

The plan was fixed on 2026-12-31, before these runs and after the main evidence of `dev/ccw_evidence.md`. The runs have no gate there.

**Question.** From how many outcomes in the longest arm can the intervals be trusted?

**Designs.** Three cells of `dev/ccw_evidence.md`, with the same engine. Only the baseline risk of the outcome changes, by a constant on the log odds.

| Design | Women | Follow-up, weeks | Data sets for each run | Change of the log odds |
|---|---:|---:|---:|---|
| E, many stops and large weights | 6,000 | 60 | 1,000 | 0, 0.7, 1.4, 2.1, 2.8, 3.5 |
| A, strong side effect | 6,000 | 60 | 1,000 | -0.7, -1.4, -2.1, -2.8 |
| G, six years, minima of 52 and 260 weeks | 20,000 | 312 | 500 | -1, -2, -3 |

**Result.** The RD of the longest arm against never, with truncated weights, in the middle and at the end of follow-up. The interval is the 95% percentile interval from 500 draws.

**Trusted** means a coverage of at least 90% at both times, at that number of outcomes and at every larger number in the design. The answer is the largest of the three numbers. It makes no claim between two runs.

**Also recorded:** the outcomes in the longest arm, their effective number, the women at the end, and the smallest expected number of outcomes of the minimum-events rule.

**To repeat a run,** for example the first of E with 10 processes:

```
Rscript dev/ccw_evidence_scale_runs.R <run directory> E 0 1000 10
```

When all 13 files are there, `Rscript dev/ccw_evidence_scale.R <run directory>` writes `vignettes/tte-ccw-evidence-scale.rds`, which the article reads.
