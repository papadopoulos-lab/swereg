# Matched sets

How does target trial emulation (TTE) count a person who appears in
several matched sets? The enrollment stage (s1) keeps one copy before it
checks eligibility. A person can enter once per enrollment period and
can return in later periods. All their person-trials belong to one
cluster.

The same rule applies when `$set_batches()` puts one ID in two batches.

## Memberships and copies

A **matched set** is one case and the controls matched to it. The
**roster** is the table you give to `$set_matched_sets()`. It has one
row per **membership**, which is one person in one matched set. A person
who is a control in two sets has two memberships.

Within a batch, each membership has its own **skeleton ID**.
`$save_rawbatch()` writes the person’s whole registry history once per
skeleton ID, with the skeleton ID in the ID column. So a person with two
memberships has two **copies** in the skeleton files. A copy consists of
the rows with one (batch, skeleton ID) combination.

The memberships can occur in the same batch or in different batches.

- Two memberships in one batch. The person has two skeleton IDs in one
  skeleton file.
- Two memberships in two batches. The person has a copy in each of the
  two skeleton files, under the same skeleton ID or under two.

`$set_batches()` gives the second way when an ID is in two batches.

Every copy of a person holds the same registry history, because each one
is written from the same rawbatch rows.

## How the TTE enrolls

The [assignment
rule](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#assignment-procedures)
and [comparator
draw](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#comparator-draw)
apply to people, independent of the original matched sets. The bootstrap
resamples people and keeps all person-trials of one ID together.

Keeping an extra copy would distort enrollment or clustering.

- An eligible person could enter a trial twice or appear twice in its
  comparator pool.
- Two skeleton IDs of one person are two clusters, so the analysis
  treats one person as two independent persons.

## One copy per person

s1 keeps the first copy of each person by (batch, skeleton ID), among
the skeleton files the run reads. After loading each skeleton, s1a drops
all other copies before it applies the eligibility rules.

- The attrition counts, tuples, rare-condition counts, comparator draw
  and panels use only the retained copy.
- Each person is left with one skeleton ID, the one of the kept copy. A
  skeleton ID belongs to one person, so the clustering on `id` is a
  clustering on the person. The kept ID need not equal the person ID.

A copy that is dropped is not an exclusion. The person is still there,
as the kept copy. So no attrition or CONSORT step counts the dropped
copies. The s1 log prints their number.

If each person has one copy, s1 drops none.

## A worked example

The study below has 24 persons in two batches. Persons 1 to 4 start the
intervention in different periods. Everyone else has the comparator
value in every week.

``` r
library(swereg)
#> swereg 27.3.52
#> https://papadopoulos-lab.github.io/swereg/
library(data.table)
#> 
#> Attaching package: 'data.table'
#> The following object is masked from 'package:base':
#> 
#>     %notin%

set.seed(1)
sk <- create_skeleton(1:24, isoyear_min = 2019, isoyearweek_max = "2019-52")
sk <- sk[is_isoyear == FALSE]
weeks <- sort(unique(sk$isoyearweek))
start <- c(5L, 13L, 21L, 29L)
set(sk, j = "week", value = match(sk$isoyearweek, weeks))
sk[, rd_tx := "control"]
for (p in 1:4) {
  .tte_rows <- which(sk$id == p)
  tx <- fifelse(sk$week[.tte_rows] >= start[p], "treated", "none")
  set(sk, i = .tte_rows, j = "rd_tx", value = tx)
}
sk[, rd_age_continuous := 50 + id / 2]
sk[, osd_a := rbinom(.N, 1L, 0.005)]
sk[, rd_death_any_cause := FALSE]
sk[, week := NULL]
setkey(sk, id, isoyearweek)
```

Three people have a second copy.

- Person 1, who starts the intervention, has a second membership in
  batch 1, under skeleton ID 101.
- Person 5, a comparator, has a second membership in batch 1, under
  skeleton ID 105.
- Person 6, a comparator, has a second membership in batch 2, under the
  same skeleton ID 6.

``` r
roster <- list(
  data.table(lopnr = c(1:12, 1L, 5L), skeleton_id = c(1:12, 101L, 105L)),
  data.table(lopnr = c(13:24, 6L), skeleton_id = c(13:24, 6L))
)
roster[[1]][, `:=`(set_id = 1L, role = "member")]
roster[[2]][, `:=`(set_id = 2L, role = "member")]
roster[[1]][lopnr %in% c(1L, 5L)]
#>    lopnr skeleton_id set_id   role
#>    <int>       <int>  <int> <char>
#> 1:     1           1      1 member
#> 2:     5           5      1 member
#> 3:     1         101      1 member
#> 4:     5         105      1 member
```

`$save_rawbatch()` writes one copy per skeleton ID. The code below
writes the same skeleton files by hand. The second study holds the same
24 persons once each.

``` r
copy_of <- function(p, sid) {
  .tte_rows <- which(sk$id == p)
  x <- copy(sk[.tte_rows])
  set(x, j = "id", value = sid)
  return(x)
}
write_study <- function(dir, with_copies) {
  for (d in c("spec", "tteplan", "results", "meta")) {
    dir.create(file.path(dir, d), recursive = TRUE, showWarnings = FALSE)
  }
  b1 <- sk[id <= 12]
  b2 <- sk[id > 12]
  if (with_copies) {
    b1 <- rbind(b1, copy_of(1L, 101L), copy_of(5L, 105L))
    b2 <- rbind(b2, copy_of(6L, 6L))
  }
  setkey(b1, id, isoyearweek)
  setkey(b2, id, isoyearweek)
  files <- file.path(dir, "tteplan", sprintf("skeleton_%05d.qs2", 1:2))
  qs2::qs_save(b1, files[1])
  qs2::qs_save(b2, files[2])
  study <- list(
    skeleton_files = files,
    data_meta_dir = file.path(dir, "meta"),
    load_skeleton = function(b) list(data = qs2_read(files[b]))
  )
  if (with_copies) {
    study$matched_set_roster <- roster
    study$id_col <- "lopnr"
  } else {
    study$batch_id_list <- list(1:12, 13:24)
  }
  return(study)
}
```

A real study is a `RegistryStudy`. The example uses a list with
`skeleton_files`, `matched_set_roster` and `id_col` to represent the
study with copies.

The spec has one enrollment, treated against control, with a new-user
rule and an age range.

``` r
run_s1 <- function(with_copies) {
  dir <- tempfile("ms_")
  study <- write_study(dir, with_copies)
  write_spec(file.path(dir, "spec", "spec_v001.yaml"))
  invisible(capture.output(suppressMessages(
    plan <- tteplan_from_spec_and_registrystudy(
      study = study,
      candidate_dir_spec = file.path(dir, "spec"),
      candidate_dir_tteplan = file.path(dir, "tteplan"),
      candidate_dir_results = file.path(dir, "results"),
      spec_version = "v001",
      check_skeletons = FALSE
    )
  )))
  log <- capture.output(suppressWarnings(
    plan$s1_generate_enrollments_and_ipw(
      n_workers = 1L,
      swereg_dev_path = swereg:::.swereg_dev_path(),
      check_skeletons = FALSE
    )
  ))
  raw <- qs2_read(file.path(plan$dir_tteplan, plan$ett$file_raw[1]))
  return(list(plan = plan, log = log, panel = raw$data))
}
with_copies <- run_s1(TRUE)
without <- run_s1(FALSE)
```

### Which copies s1 drops

``` r
files <- with_copies$plan$skeleton_files
swereg:::.tte_copies_to_drop(with_copies$plan$registrystudy, files)
#> $drop
#> $drop$skeleton_00001.qs2
#> [1] 101 105
#> 
#> $drop$skeleton_00002.qs2
#> [1] 6
#> 
#> 
#> $n_dropped
#> [1] 3
grep("copies of a person", with_copies$log, value = TRUE)
#> [1] "      copies of a person dropped before eligibility: 3"
```

s1 drops skeleton IDs 101 and 105 from batch 1, and ID 6 from batch 2.
Person 6 keeps the copy in batch 1, because batch 1 comes first.

### One enrollment per person per period

Compare attrition, the comparator draw and the panels. Each comparison
returns `TRUE`.

``` r
same <- c(
  attrition = identical(with_copies$plan$get_attrition(), without$plan$get_attrition()),
  draw = identical(with_copies$plan$get_matching(), without$plan$get_matching()),
  panel = identical(with_copies$panel, without$panel)
)
stopifnot(all(same))
same
#> attrition      draw     panel 
#>      TRUE      TRUE      TRUE
```

IDs 101 and 105 belong only to dropped copies. ID 6 still identifies the
retained copy in batch 1.

``` r
intersect(c(101L, 105L), with_copies$panel$id)
#> integer(0)
```

The first attrition step counts 24 people across 27 memberships.

``` r
att <- with_copies$plan$get_attrition()
att[is.na(enrollment_period_id), .(step_name, n_persons, n_person_trials)][1:3]
#>                   step_name n_persons n_person_trials
#>                      <char>     <num>           <num>
#> 1:        before_exclusions        24             336
#> 2: eligible_valid_treatment        24             320
#> 3:        eligible_isoyears        24             320
```

### Several periods, one cluster

Person 5 is a comparator in every week, so the draw can pick them in
more than one period. Each person-trial for this person carries ID 5.

``` r
trials <- unique(with_copies$panel[,
  .(id, enrollment_period_id, enrollment_person_trial_id, baseline_intervention)
])
trials[id == 5L]
#>       id enrollment_period_id enrollment_person_trial_id baseline_intervention
#>    <int>                <int>                     <char>                <lgcl>
#> 1:     5                 1555                  01.5.1555                 FALSE
```

Count distinct IDs to get the number of clusters and enrolled persons.

``` r
trials[, .(person_trials = .N, clusters = uniqueN(id))]
#>    person_trials clusters
#>            <int>    <int>
#> 1:            12       12
```

Person 1 starts the intervention once and enters the intervention arm
once.

``` r
trials[id == 1L]
#>       id enrollment_period_id enrollment_person_trial_id baseline_intervention
#>    <int>                <int>                     <char>                <lgcl>
#> 1:     1                 1553                  01.1.1553                  TRUE
```

## The s0 check

Dropping a copy is safe only when the copies agree on everything the
spec reads. They do when every column comes from the rawbatch rows. A
phase function can break that, because it reads `batch_data[["roster"]]`
and can give each membership its own values.

[`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md)
checks the copies before s1.

- It loads the skeleton files that hold the first person with more than
  one copy.
- For every person whose copies are all in those files, every copy MUST
  hold the same weeks.
- Every column the spec reads MUST hold the same value in every copy,
  week by week.

If the values disagree, the check stops and names the column. Change the
age of the second copy of person 5. The specification uses age.

``` r
dir <- tempfile("ms_bad_")
study <- write_study(dir, TRUE)
b1 <- qs2_read(study$skeleton_files[1])
b1[id == 105L, rd_age_continuous := rd_age_continuous + 1]
qs2::qs_save(b1, study$skeleton_files[1])
write_spec(file.path(dir, "spec", "spec_v001.yaml"))
msg <- tryCatch(
  suppressMessages(capture.output(tteplan_from_spec_and_registrystudy(
    study = study,
    candidate_dir_spec = file.path(dir, "spec"),
    candidate_dir_tteplan = file.path(dir, "tteplan"),
    candidate_dir_results = file.path(dir, "results"),
    spec_version = "v001",
    check_skeletons = FALSE
  ))),
  error = conditionMessage
)
writeLines(strwrap(msg, 60))
#> tteplan_from_spec_and_registrystudy(): the spec reads
#> column 'rd_age_continuous', and the copies of person 5 hold
#> different values in it. s1 reads one copy per person, so a
#> column the spec reads MUST be the same in every copy.
```

The check has two limits.

- It reads only the files that hold the first person with two copies.
  Copies in other batches are not compared.
- A column the spec does not read MAY differ between copies. The TTE
  never sees it, because s1a keeps only the columns the spec reads.

The check runs in s0 because it can finish in seconds. Stages s1 to s3
can take days and do not check for disagreements between copies.

## Counts

- `plan$expected_n_ids`, printed as “Individuals” in the spec summary,
  counts distinct persons. On a matched-set study it counts the persons
  of the roster.
- `study$n_ids` counts distinct IDs across the batches. After
  `$set_matched_sets()` these are skeleton IDs, so a person with two
  memberships counts twice there.
- The CONSORT diagram and the attrition tables count the kept copy only,
  so each person once.

``` r
with_copies$plan$expected_n_ids
#> [1] 24
```
