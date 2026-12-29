# Create and analyse a skeleton

Use a skeleton to align registry data by person and time. This example
builds one by hand, then compares weekly, yearly and person-level
summaries. A second example uses changing income in a survival model.

## Choose the time unit

A wide table with one record per person can suffice for static
summaries. Consider estimating the effect of X on Y with adjustment for
education, income, sex, birth country, comorbidity and time since
diagnosis.

- Education updates annually, but you need its value at diagnosis.
- Income can require inflation adjustment and household weighting.
- A Charlson index can require ten or more years of inpatient and
  outpatient ICD codes.
- Time since diagnosis requires a first occurrence and alignment of
  other records to it.

A change to calendar-year strata, a time-varying covariate or an
exposure lag can require rebuilding that wide table. Keep a long grid
instead. Start with one row per person and period, without exposures,
outcomes or covariates.

| id     | isoyearweek | isoyear |
|--------|-------------|---------|
| 100001 | 2010-01     | 2010    |
| 100001 | 2010-02     | 2010    |
| 100001 | 2010-03     | 2010    |
| 100002 | 2009-52     | 2009    |
| 100002 | 2010-01     | 2010    |

Attach data in separate steps. Inspect the joins, filters, dates and
aggregations for each variable. A change to one definition then leaves
the grid and unrelated definitions intact. Missing weeks can reveal gaps
or the end of follow-up. One skeleton can support several outcomes.

| Source | Where the value belongs |
|:---|:---|
| Fixed characteristics such as sex at birth, birth country or genetic markers | Every row of the person |
| Annual tax income, education, employment, marital status or family composition | Every row in the relevant year |
| Admissions, diagnoses, surgery, dispensings and causes of death | The period of the event. Use treatment duration for active prescriptions. |

For example, to study sickness absence after COVID-19, follow
person-weeks from March 2020 through December 2022. Add positive
laboratory tests, inpatient diagnoses, sickness benefits, income and
education. Derive age at each date and a weekly binary absence outcome.
Other weekly exposures could represent vaccination, hospitalisation or
benefit receipt. Aggregation and coding determine whether to use
survival models, generalised estimating equations, fixed effects or
conditional logistic regression.

## Create the skeleton

Use the synthetic data that come with swereg. The grid runs weekly from
week 01 of `isoyear_min` through `isoyearweek_max`. Each earlier ISO
year from 1900 has one annual row. swereg supports neither daily nor
monthly grids.

``` r
library(data.table)
d <- swereg::create_skeleton(swereg::fake_person_ids, 2015, "2020-53")
d[, .N, by = is_isoyear]
#>    is_isoyear      N
#>        <lgcl>  <int>
#> 1:       TRUE 115000
#> 2:      FALSE 314000
d[id == 1 & isoyearweek %in% c("2014-**", "2015-01")]
#>       id isoyear isoyearweek is_isoyear isoyearweeksun personyears
#>    <int>   <int>      <char>     <lgcl>         <Date>       <num>
#> 1:     1    2014     2014-**       TRUE     2014-06-29  1.00000000
#> 2:     1    2015     2015-01      FALSE     2015-01-04  0.01913876
```

`id` identifies people. `isoyear` gives the ISO year. For annual rows
`is_isoyear` is TRUE and `isoyearweek` ends in `-**`. The date
`isoyearweeksun` is the Sunday of week 26 for annual rows and of the
specified week otherwise. `personyears` records the time contribution.

### Add registry data

After each import, use
[`make_lowercase_names()`](https://papadopoulos-lab.github.io/swereg/reference/make_lowercase_names.md)
with the date columns in lowercase. Work on copies because the functions
modify data by reference. Add demographics once per person and family
status for 2015 only.

``` r
demo <- swereg::make_lowercase_names(
  copy(swereg::fake_demographics), date_columns = c("fodelseman", "doddatum")
)
family <- swereg::make_lowercase_names(copy(swereg::fake_annual_family))
d <- swereg::add_onetime(d, demo, "lopnr")
d <- swereg::add_annual(d, family, "lopnr", isoyear = 2015)
d[isoyear >= 2015, .(family_weeks = sum(!is.na(famtyp))), by = isoyear]
#>    isoyear family_weeks
#>      <int>        <int>
#> 1:    2015        53000
#> 2:    2016            0
#> 3:    2017            0
#> 4:    2018            0
#> 5:    2019            0
#> 6:    2020            0
```

Use literal ICD and ATC prefixes. `F32` matches every code starting with
F32. `^F32` matches none. Add hospital diagnoses, prescriptions with
treatment durations, the default gender-affirming surgery codes and
selected causes of death.

``` r
diagnoses <- swereg::make_lowercase_names(
  copy(swereg::fake_diagnoses), date_columns = c("indatum", "utdatum")
)
drugs <- swereg::make_lowercase_names(
  copy(swereg::fake_prescriptions), date_columns = "edatum"
)
deaths <- swereg::make_lowercase_names(
  copy(swereg::fake_cod), date_columns = "dodsdat"
)
conditions <- list(
  depression = c("F32", "F33"), anxiety = c("F40", "F41"),
  gender_dysphoria = "F64", diabetes = c("E10", "E11"),
  cardiovascular = c("I10", "I20", "I21")
)
treatments <- list(
  antidepressants = "N06A", lipid_lowering = "C10AA",
  hormones = "G03", cardiovascular_drugs = c("C07", "C08", "C09")
)
causes <- list(cardiovascular_death = c("I21", "I22"),
               external_causes = c("X60", "X70"))
d <- swereg::add_diagnoses(d, diagnoses, "lopnr", codes = conditions)
d <- swereg::add_rx(d, drugs, "p444_lopnr_personnr", codes = treatments)
d <- swereg::add_operations(d, diagnoses, "lopnr")
d <- swereg::add_cods(d, deaths, "lopnr", codes = causes)
operations <- grep("^op_", names(d), value = TRUE)
columns <- c(names(conditions), names(treatments), operations, names(causes))
d[, lapply(.SD, sum, na.rm = TRUE), .SDcols = columns]
#>    depression anxiety gender_dysphoria diabetes cardiovascular antidepressants
#>         <int>   <int>            <int>    <int>          <int>           <int>
#> 1:        338     318              472      210            218            4328
#>    lipid_lowering hormones cardiovascular_drugs op_afab_mastectomy
#>             <int>    <int>                <int>              <int>
#> 1:           3466    16681                 2397                253
#>    op_afab_breast_reconst_and_other_breast_ops op_afab_penis_test_prosth
#>                                          <int>                     <int>
#> 1:                                           0                         0
#>    op_afab_internal_genital op_afab_colpectomy
#>                       <int>              <int>
#> 1:                        0                  0
#>    op_amab_breast_reconst_and_other_breast_ops op_amab_reconst_vag
#>                                          <int>               <int>
#> 1:                                           0                   0
#>    op_amab_penis_amp op_amab_larynx cardiovascular_death external_causes
#>                <int>          <int>                <int>           <int>
#> 1:                 0              0                    9              12
```

These totals count positive rows. Multiple diagnoses in a week can give
one positive week. A prescription can cover several weeks.

### Derive variables

Use only data already on the skeleton. Approximate age by year
difference. Combine indicators for mental health, cardiometabolic
disease, concurrent treatment and selected deaths. The two death groups
do not cover all causes.

``` r
d[, birth_year := as.numeric(substr(fodelseman, 1, 4))]
d[, age := isoyear - birth_year]
d[, any_mental_health := depression | anxiety]
d[, cardiometabolic := diabetes | cardiovascular]
d[, depression_treated := depression & antidepressants]
d[, cardiovascular_treated := cardiovascular & lipid_lowering]
d[, selected_death := external_causes | cardiovascular_death]
d[, life_stage := fcase(
  age < 18, "child", age < 65, "adult", age >= 65, "elderly",
  default = "unknown"
)]
d[, .N, by = life_stage]
#>    life_stage      N
#>        <char>  <int>
#> 1:      child 121642
#> 2:      adult 285283
#> 3:    elderly  22075
```

### Variable prefixes

- Row-dependent (`rd_`, rowdep) variables can change within a person.
  Examples include `rd_education`, `rd_income_inflation_adjusted`,
  `rd_age_continuous`, `rd_intervention`, `rd_civil_status` and
  `rd_region`. A move can change region. Marriage, divorce or
  bereavement can change civil status.
- Code indicators like `e11_diag` also vary by period. Keep source
  prefixes such as `ov_`, `sv_`, `os_`, `osd_`, `rx_` and `op_`.
- Row-independent (`ri_`, rowind) values stay fixed across a person’s
  rows. Examples include `ri_age_first_dx`, `ri_isoyear_first_dx`,
  `ri_age_death`, `ri_sex`, `ri_birthcountry` and `ri_register_tag`
  (case, control or sibling).

For an already constant variable, rename `dob` to `ri_dob` or
`birth_country` to `ri_birthcountry` with
[`setnames()`](https://rdrr.io/pkg/data.table/man/setattr.html). If
values differ, fix the join first.

### First occurrences

Sort chronologically within person.
[`make_rowind_first_occurrence()`](https://papadopoulos-lab.github.io/swereg/reference/make_rowind_first_occurrence.md)
records the first nonmissing value on rows satisfying a condition. For
example, capture age and year at first depression or the first
prescription date. The helper removes its temporary column.

``` r
setorder(d, id, isoyearweek)
d <- swereg::make_rowind_first_occurrence(
  d, "depression == TRUE", "isoyear", "ri_isoyear_first_depression"
)
d <- swereg::make_rowind_first_occurrence(
  d, "depression == TRUE", "age", "ri_age_first_depression"
)
d <- swereg::make_rowind_first_occurrence(
  d, "gender_dysphoria == TRUE", "isoyear", "ri_isoyear_first_f64"
)
d <- swereg::make_rowind_first_occurrence(
  d, "gender_dysphoria == TRUE", "isoyearweek", "ri_isoyearweek_first_f64"
)
check <- d[, .(values = uniqueN(ri_isoyear_first_f64)), by = id]
stopifnot(all(check$values == 1L))
d[gender_dysphoria == TRUE, .(id, isoyearweek, ri_isoyearweek_first_f64)][1:5]
#>       id isoyearweek ri_isoyearweek_first_f64
#>    <int>      <char>                   <char>
#> 1:     1     2000-**                  2000-**
#> 2:     1     2010-**                  2000-**
#> 3:     3     2017-16                  2017-16
#> 4:     4     1997-**                  1997-**
#> 5:     6     2008-**                  2008-**
```

An annual diagnosis identifies a year only. For a weekly example, take a
person first diagnosed in week 2. Which education value applies if
education changes in week 3?

``` r
visits <- data.table(
  id = 1L, isoyearweek = c("2020-01", "2020-02", "2020-03"),
  f64_diag = c(FALSE, TRUE, TRUE), ri_is_amab = FALSE,
  rd_age_continuous = c(20, 20.02, 20.04),
  rd_education = c("secondary", "secondary", "tertiary"),
  ri_isoyearweek_first_dx = "2020-02"
)
visits <- swereg::make_rowind_first_occurrence(
  visits, "isoyearweek == ri_isoyearweek_first_dx",
  "rd_education", "ri_education_at_first_dx"
)
visits <- swereg::make_rowind_first_occurrence(
  visits, "f64_diag == TRUE & ri_is_amab == FALSE",
  "rd_age_continuous", "ri_age_first_f64_afab"
)
visits[, .(isoyearweek, rd_education, ri_education_at_first_dx,
           ri_age_first_f64_afab)]
#>    isoyearweek rd_education ri_education_at_first_dx ri_age_first_f64_afab
#>         <char>       <char>                   <char>                 <num>
#> 1:     2020-01    secondary                secondary                 20.02
#> 2:     2020-02    secondary                secondary                 20.02
#> 3:     2020-03     tertiary                secondary                 20.02
stopifnot(all(visits$ri_education_at_first_dx == "secondary"))
```

The education value stays secondary. The age condition combines
diagnosis with assignment as female at birth. Check the manual
equivalent and remove temporary columns.

``` r
visits[f64_diag == TRUE & ri_is_amab == FALSE, temp := rd_age_continuous]
visits[, manual := swereg::first_non_na(temp), by = id]
stopifnot(all(visits$manual == 20.02), identical(visits$manual, visits$ri_age_first_f64_afab))
visits[, c("temp", "manual") := NULL]
```

## Analyse the skeleton

Apply the age and year filters and remove temporary columns. Use weekly
rows for lags and event timing.

``` r
nrow(d)
#> [1] 429000
d <- d[age >= 0 & age <= 100 & isoyear >= 2015]
d[, c("fodelseman", "birth_year") := NULL]
dim(d)
#> [1] 314000     39
names(d)
#>  [1] "id"                                         
#>  [2] "isoyear"                                    
#>  [3] "isoyearweek"                                
#>  [4] "is_isoyear"                                 
#>  [5] "isoyearweeksun"                             
#>  [6] "personyears"                                
#>  [7] "doddatum"                                   
#>  [8] "famtyp"                                     
#>  [9] "depression"                                 
#> [10] "anxiety"                                    
#> [11] "gender_dysphoria"                           
#> [12] "diabetes"                                   
#> [13] "cardiovascular"                             
#> [14] "antidepressants"                            
#> [15] "lipid_lowering"                             
#> [16] "hormones"                                   
#> [17] "cardiovascular_drugs"                       
#> [18] "op_afab_mastectomy"                         
#> [19] "op_afab_breast_reconst_and_other_breast_ops"
#> [20] "op_afab_penis_test_prosth"                  
#> [21] "op_afab_internal_genital"                   
#> [22] "op_afab_colpectomy"                         
#> [23] "op_amab_breast_reconst_and_other_breast_ops"
#> [24] "op_amab_reconst_vag"                        
#> [25] "op_amab_penis_amp"                          
#> [26] "op_amab_larynx"                             
#> [27] "cardiovascular_death"                       
#> [28] "external_causes"                            
#> [29] "age"                                        
#> [30] "any_mental_health"                          
#> [31] "cardiometabolic"                            
#> [32] "depression_treated"                         
#> [33] "cardiovascular_treated"                     
#> [34] "selected_death"                             
#> [35] "life_stage"                                 
#> [36] "ri_isoyear_first_depression"                
#> [37] "ri_age_first_depression"                    
#> [38] "ri_isoyear_first_f64"                       
#> [39] "ri_isoyearweek_first_f64"
d[is_isoyear == FALSE, .(weeks = .N, treated = sum(antidepressants, na.rm = TRUE))]
#>     weeks treated
#>     <int>   <int>
#> 1: 314000    3774
```

### Person-years

No annual rows remain because the weekly grid begins in 2015. To
estimate annual prevalence, collapse weekly indicators by person and ISO
year.
[`max_with_infinite_as_na()`](https://papadopoulos-lab.github.io/swereg/reference/max_with_infinite_as_na.md)
gives 1 for any TRUE, 0 for all FALSE and NA for all missing. A year
with depression and medication in different weeks need not contain
concurrent treatment. Aggregate the weekly conjunction for that
question.

``` r
indicators <- c(names(conditions), names(treatments), "any_mental_health",
                "depression_treated", "selected_death")
years <- d[, c(
  list(age = swereg::first_non_na(age), life_stage = swereg::first_non_na(life_stage)),
  lapply(.SD, swereg::max_with_infinite_as_na)
), by = .(id, isoyear), .SDcols = indicators]
years[1:5, .(id, isoyear, age, depression, antidepressants, depression_treated)]
#>       id isoyear   age depression antidepressants depression_treated
#>    <int>   <int> <num>      <int>           <int>              <int>
#> 1:     1    2015    59          0               0                  0
#> 2:     1    2016    60          0               0                  0
#> 3:     1    2017    61          0               0                  0
#> 4:     1    2018    62          0               0                  0
#> 5:     1    2019    63          0               0                  0
stopifnot(nrow(years) == uniqueN(d, by = c("id", "isoyear")))
```

Compare annual diagnosis and treatment prevalence by year and life
stage. For medication use among people with mental health diagnoses,
select affected person-years first.

``` r
years[, .(
  n = .N,
  depression_prev = mean(depression, na.rm = TRUE),
  anxiety_prev = mean(anxiety, na.rm = TRUE),
  treated = if (any(depression == 1, na.rm = TRUE)) {
    mean(depression_treated[depression == 1], na.rm = TRUE)
  } else NA_real_
), by = isoyear][order(isoyear)]
#>    isoyear     n depression_prev anxiety_prev treated
#>      <int> <int>           <num>        <num>   <num>
#> 1:    2015  1000           0.010        0.009       0
#> 2:    2016  1000           0.010        0.007       0
#> 3:    2017  1000           0.004        0.009       0
#> 4:    2018  1000           0.010        0.003       0
#> 5:    2019  1000           0.008        0.007       0
#> 6:    2020  1000           0.004        0.007       0
years[, .(
  n = .N,
  depression_prev = mean(depression, na.rm = TRUE),
  antidepressant_use = mean(antidepressants, na.rm = TRUE),
  treated = if (any(depression == 1, na.rm = TRUE)) {
    mean(depression_treated[depression == 1], na.rm = TRUE)
  } else NA_real_,
  mean_age = mean(age, na.rm = TRUE)
), by = life_stage]
#>    life_stage     n depression_prev antidepressant_use treated mean_age
#>        <char> <int>           <num>              <num>   <num>    <num>
#> 1:      adult  5062     0.008297116         0.07506914       0 40.70802
#> 2:    elderly   422     0.000000000         0.06161137      NA 66.76303
#> 3:      child   516     0.007751938         0.09108527       0 14.70155
years[any_mental_health == 1, .(
  antidepressant_use = mean(antidepressants, na.rm = TRUE),
  lipid_lowering_use = mean(lipid_lowering, na.rm = TRUE),
  hormone_use = mean(hormones, na.rm = TRUE),
  mean_age = mean(age, na.rm = TRUE),
  n = .N
), by = isoyear][order(isoyear)]
#>    isoyear antidepressant_use lipid_lowering_use hormone_use mean_age     n
#>      <int>              <num>              <num>       <num>    <num> <int>
#> 1:    2015         0.16666667          0.0000000   0.2222222 38.88889    18
#> 2:    2016         0.00000000          0.0625000   0.1250000 34.68750    16
#> 3:    2017         0.07692308          0.0000000   0.2307692 36.92308    13
#> 4:    2018         0.23076923          0.0000000   0.1538462 40.76923    13
#> 5:    2019         0.00000000          0.0000000   0.3571429 43.92857    14
#> 6:    2020         0.09090909          0.2727273   0.2727273 38.45455    11
```

### One row per person

For logistic regression or a baseline table, collapse last. Keep
baseline values separate from later outcomes. These ever indicators use
the whole observation period.

``` r
people <- years[, .(
  first_year = min(isoyear), last_year = max(isoyear), follow_up_years = .N,
  ever_depression = any(depression == 1, na.rm = TRUE),
  ever_anxiety = any(anxiety == 1, na.rm = TRUE),
  ever_gd = any(gender_dysphoria == 1, na.rm = TRUE),
  died_selected = any(selected_death == 1, na.rm = TRUE)
), by = id]
people[1:5]
#>       id first_year last_year follow_up_years ever_depression ever_anxiety
#>    <int>      <int>     <int>           <int>          <lgcl>       <lgcl>
#> 1:     1       2015      2020               6           FALSE        FALSE
#> 2:     2       2015      2020               6           FALSE        FALSE
#> 3:     3       2015      2020               6           FALSE        FALSE
#> 4:     4       2015      2020               6           FALSE        FALSE
#> 5:     5       2015      2020               6           FALSE        FALSE
#>    ever_gd died_selected
#>     <lgcl>        <lgcl>
#> 1:   FALSE         FALSE
#> 2:   FALSE         FALSE
#> 3:    TRUE         FALSE
#> 4:   FALSE         FALSE
#> 5:   FALSE         FALSE
```

## Survival analysis with changing income

Estimate the association of annual income with first heart attack during
1995 to 2005. Baseline income alone can misclassify later exposure and
lose power by ignoring within-person variation. Assigning later exposure
retrospectively can introduce immortal time bias.

Use the first 500 synthetic ids and the cleaned inputs from [Add
registry data](#add-registry-data). Simulate annual income in Swedish
kronor (SEK) using the same family file each year. The model assumes
income for the year is available at its start. In a study use the tax
file for each year.

``` r
library(survival)
ids <- swereg::fake_person_ids[1:500]
sk <- swereg::create_skeleton(ids, 1995, "2005-52")
sk <- swereg::add_onetime(sk, demo, "lopnr")
sk[, age := lubridate::year(isoyearweeksun) - as.integer(substr(fodelseman, 1, 4))]
set.seed(4)
for (yr in 1995:2005) {
  annual <- copy(family)
  set(annual, j = "income", value = round(runif(nrow(annual), 150000, 600000) * (yr - 1994) / 11))
  sk <- swereg::add_annual(sk, annual, "lopnr", isoyear = yr)
}
sk <- swereg::add_diagnoses(
  sk, diagnoses, "lopnr", diag_type = "both",
  codes = list(heart_attack = c("I21", "I22"), stroke = c("I63", "I64"),
               diabetes = c("E10", "E11"))
)
sk[is_isoyear == FALSE, .(weeks = .N, positive = sum(heart_attack, na.rm = TRUE))]
#>     weeks positive
#>     <int>    <int>
#> 1: 287000       20
```

Assume no prevalent cases. For an incident cohort check pre-1995 history
and exclude previous heart attacks. Use left truncation when entry into
observation occurs after the risk period begins.

Assess ages 18 through 90 over weekly records only. Annual history would
wrongly disqualify participants. Keep people within bounds throughout,
then remove weeks with missing income.

``` r
income_data <- sk[is_isoyear == FALSE, .(id, isoyear, isoyearweek, income)]
weekly <- sk[is_isoyear == FALSE]
eligible <- weekly[, .(keep = all(age >= 18 & age <= 90)), by = id]
cohort <- weekly[id %in% eligible[keep == TRUE, id] & !is.na(income)]
cohort[, group := fcase(
  income < 300000, "Low", income < 500000, "Medium",
  income >= 500000, "High", default = "Unknown"
)]
setorder(cohort, id, isoyearweeksun)
baseline <- cohort[, .SD[1L], by = id]
stopifnot(nrow(baseline) == 242L, all(baseline$group == "Low"))
baseline[, .(n = .N, age = mean(age), income = mean(income),
             diabetes = mean(diabetes, na.rm = TRUE)), by = group]
#>     group     n      age   income diabetes
#>    <char> <int>    <num>    <num>    <num>
#> 1:    Low   242 31.65289 34956.78        0
```

### First event and person-time

Use Sunday dates through 31 December 2005. Stop at the first heart
attack or competing stroke. Count heart attack first in a tied week. The
cause-specific model censors stroke.

``` r
first_date <- function(date, flag) {
  if (any(flag, na.rm = TRUE)) min(date[flag %in% TRUE]) else as.Date(NA)
}
cohort[, attack := first_date(isoyearweeksun, heart_attack), by = id]
cohort[, competing := first_date(isoyearweeksun, stroke), by = id]
panel <- cohort[isoyearweeksun <= pmin(attack, competing, as.Date("2005-12-31"), na.rm = TRUE)]
panel[, event := fcase(isoyearweeksun == attack, 1L,
                       isoyearweeksun == competing, 2L, default = 0L)]
panel[, end := as.numeric(isoyearweeksun - as.Date("1995-01-01")) / 365.25]
panel[, start := end - 7 / 365.25]
stopifnot(sum(panel$event == 1) == 12L, sum(panel$event == 2) == 0L)
panel[, .(weeks = .N, attacks = sum(event == 1), strokes = sum(event == 2))]
#>     weeks attacks strokes
#>     <int>   <int>   <int>
#> 1: 135698      12       0
panel[, .(person_years = sum(personyears), attacks = sum(event == 1),
          per_1000 = 1000 * sum(event == 1) / sum(personyears)), by = group]
#>     group person_years attacks per_1000
#>    <char>        <num>   <int>    <num>
#> 1:    Low   1944.91866      10 5.141603
#> 2: Medium    588.89952       2 3.396165
#> 3:   High     63.27273       0 0.000000
```

### Cox model

Use complete weeks, update log income, age and diabetes, and cluster by
person. With insufficient events, check completeness, sample size and
follow-up. The sample cannot estimate the diabetes coefficient. Read the
missing coefficient as a limitation of this illustration.

``` r
analysis <- na.omit(panel, cols = c("id", "start", "end", "event", "income", "age", "diabetes"))
analysis[, .(weeks = .N, attacks = sum(event == 1), people = uniqueN(id))]
#>     weeks attacks people
#>     <int>   <int>  <int>
#> 1: 135698      12    242
fit <- coxph(Surv(start, end, event == 1) ~ log(income) + age + diabetes,
             cluster = id, data = analysis)
summary(fit)
#> Call:
#> coxph(formula = Surv(start, end, event == 1) ~ log(income) + 
#>     age + diabetes, data = analysis, cluster = id)
#> 
#>   n= 135698, number of events= 12 
#> 
#>                  coef exp(coef) se(coef) robust se      z Pr(>|z|)  
#> log(income)  -0.01666   0.98348  0.75730   0.70896 -0.023   0.9813  
#> age           0.07097   1.07355  0.03886   0.03996  1.776   0.0757 .
#> diabetesTRUE       NA        NA  0.00000   0.00000     NA       NA  
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> 
#>              exp(coef) exp(-coef) lower .95 upper .95
#> log(income)     0.9835     1.0168    0.2451     3.947
#> age             1.0735     0.9315    0.9927     1.161
#> diabetesTRUE        NA         NA        NA        NA
#> 
#> Concordance= 0.657  (se = 0.08 )
#> Likelihood ratio test= 3.67  on 2 df,   p=0.2
#> Wald test            = 3.17  on 2 df,   p=0.2
#> Score (logrank) test = 3.56  on 2 df,   p=0.2,   Robust = 3.01  p=0.2
#> 
#>   (Note: the likelihood ratio and score tests assume independence of
#>      observations within a cluster, the Wald and robust score tests do not).
exp(cbind(coef(fit), confint(fit)))
#>                            2.5 %   97.5 %
#> log(income)  0.9834806 0.2450742 3.946699
#> age          1.0735454 0.9926735 1.161006
#> diabetesTRUE        NA        NA       NA
```

The rates use the skeleton convention of 52.25 weeks per person-year.
Cox model times use elapsed days divided by 365.25.

A 10% income increase changes log income by $`\log(1.1)`$. Scale the
coefficient and both 95% confidence limits before exponentiation.
Inspect the proportional hazards test for departures, including p-values
below 0.05.

``` r
limits <- c(coef(fit)[1], confint(fit)[1, ])
exp(limits * log(1.1))
#> log(income)       2.5 %      97.5 % 
#>   0.9984136   0.8745685   1.1397961
cox.zph(fit)
#>             chisq df    p
#> log(income) 1.846  1 0.17
#> age         0.109  1 0.74
#> GLOBAL      1.920  2 0.38
```

Baseline groups stay fixed for Kaplan-Meier curves. The simulation puts
everyone in the low group at entry, so only one curve can appear. The
dashed lines show its confidence interval.

``` r
analysis[, baseline_group := first(group), by = id]
km <- survfit(Surv(start, end, event == 1) ~ baseline_group, data = analysis)
plot(km, conf.int = TRUE, xlab = "Years since 1 January 1995",
     ylab = "Heart attack-free survival")
```

![One Kaplan-Meier curve with confidence limits for the low baseline
income group. No participant enters with higher
income.](skeleton-concept_files/figure-html/curve-1.png)

Figure 1. Heart attack-free survival for baseline income below SEK
300,000, with stroke censored.

### Missing income and repeated events

Before filtering, remove income from 10% of person-years. Compare
missing person-weeks by year. Carry values forward within person, then
backfill remaining gaps. Backfilling uses future information. This
illustration does not enter the model.

``` r
set.seed(4)
records <- unique(income_data[, .(id, isoyear)])
missing <- records[sample(.N, round(0.1 * .N))]
income_data[missing, income := NA_real_, on = .(id, isoyear)]
income_data[, .(weeks = .N, missing = sum(is.na(income)),
                percent = 100 * mean(is.na(income))), by = isoyear]
#>     isoyear weeks missing percent
#>       <int> <int>   <int>   <num>
#>  1:    1995 26000    2132     8.2
#>  2:    1996 26000    2496     9.6
#>  3:    1997 26000    2756    10.6
#>  4:    1998 26500    2968    11.2
#>  5:    1999 26000    2964    11.4
#>  6:    2000 26000    2652    10.2
#>  7:    2001 26000    2340     9.0
#>  8:    2002 26000    2600    10.0
#>  9:    2003 26000    1976     7.6
#> 10:    2004 26500    3021    11.4
#> 11:    2005 26000    2808    10.8
setorder(income_data, id, isoyearweek)
income_data[, filled := zoo::na.locf(income, na.rm = FALSE), by = id]
income_data[, filled := zoo::na.locf(filled, fromLast = TRUE, na.rm = FALSE), by = id]
income_data[, .(before = sum(is.na(income)), after = sum(is.na(filled)))]
#>    before after
#>     <int> <int>
#> 1:  28713     0
```

Count repeated positive weeks before the first-event restriction. For
recurrent events, define distinct episodes and use a recurrent-event
model.

``` r
events <- cohort[, .(positive_weeks = sum(heart_attack, na.rm = TRUE)), by = id]
events[, .N, by = .(frequency = fcase(
  positive_weeks == 0, "None", positive_weeks == 1, "One", default = "Multiple"
))]
#>    frequency     N
#>       <char> <int>
#> 1:      None   230
#> 2:       One    11
#> 3:  Multiple     1
```

## Production studies

For hundreds of thousands of people, use the [skeleton
pipeline](https://papadopoulos-lab.github.io/swereg/articles/skeleton-pipeline.md)
for batching and incremental rebuilds.
`RegistryStudy$process_skeletons()` uses four phases.

1.  Framework builds the grid and can derive `rd_age_continuous` from
    `isoyearweeksun` and birth date.
2.  Only trim (1b) MAY delete rows.
3.  Codes adds indicators such as `os_e11`, `osd_i21_to_i24` and
    `rx_c10aa`.
4.  Randvars adds annual LISA variables and fixed first-occurrence
    values.

The [TTE
workflow](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md)
can use fixed characteristics available at baseline. It reads
time-varying baseline confounders at recruitment for each trial. Do not
use a later diagnosis as a baseline characteristic.
