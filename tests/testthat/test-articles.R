article_dir <- file.path(val_package_root(), "vignettes")

tte_articles <- c(
  "tte-eligibility" = "Eligibility and enrollment",
  "tte-follow-up" = "Follow-up",
  "tte-matched-sets" = "Matched sets",
  "tte-choice" = "Which method to use",
  "tte-clone-censor-weight" = "Clone-censor-weight",
  "tte-weights" = "Weights",
  "tte-risks" = "Risks, RD and RR",
  "tte-reporting" = "What is reported",
  "tte-workflow" = "TTE workflow",
  "tte-nomenclature" = "TTE terms",
  "tte-spec-schema" = "The specification schema",
  "tte-methods-sap" = "SAP, OSF form and manuscript methods",
  "tte-exhibits" = "Figures and tables of a study",
  "skeleton-concept" = "Create and analyse a skeleton"
)

article_lines <- function(name) {
  return(readLines(
    file.path(article_dir, paste0(name, ".Rmd")),
    encoding = "UTF-8"
  ))
}

test_that("the design and method articles have distinct names and topics", {
  for (name in names(tte_articles)) {
    path <- file.path(article_dir, paste0(name, ".Rmd"))
    title <- tte_articles[[name]]
    expect_true(file.exists(path), info = name)
    expect_identical(rmarkdown::yaml_front_matter(path)$title, title)
    expect_true(any(
      trimws(article_lines(name)) ==
        paste0("%\\VignetteIndexEntry{", title, "}")
    ))
  }
})

test_that("linked design and method headings name the intended sections", {
  headings <- list(
    "tte-workflow" = c(
      "# The spec YAML",
      "# s0. Build the plan",
      "# s1. Enroll and estimate treatment weights",
      "# s2. Prepare both panels",
      "## Feasibility after s2: `$s3_feasibility()`",
      "# s3. Analyse and export",
      "## Running a stage under Slurm: `tte_stage()`",
      "## Stored enrollments and plans"
    ),
    "tte-spec-schema" = c(
      "# Why the schema exists",
      "# How a key path is written",
      "# The two key classes",
      "## Why one class is not enough",
      "# Every declared key path",
      "# The design keys",
      "# The death column",
      "# Open questions",
      "# The global inclusion container",
      "## How it differs from a per-enrollment `additional_inclusion`",
      "# An exclusion on an outcome variable",
      "# Confounder entries",
      "# What each rule computes",
      "## The forms",
      "## The windows",
      "## What a specification cannot express",
      "# The keys every enrollment MUST declare",
      "# Enrollment ids",
      "# The enrollment family",
      "# The treatment name",
      "# The minimum-events exemption",
      "# A horizon for some comparisons only",
      "## The feasibility horizon",
      "# Subgroups",
      "## The `subgroups` key",
      "## A computed lookback as a subgroup",
      "## Results stored before 27.3.21",
      "# What you see when a key is refused",
      "# Where the gate runs",
      "# Check a specification without stopping",
      "# See also"
    ),
    "tte-nomenclature" = c(
      "# Data levels",
      "# Time axes",
      "# ETT grid",
      "# File naming"
    ),
    "tte-methods-sap" = c(
      "# When to register",
      "# The files that swereg writes",
      "# The OSF sections, field by field",
      "# The rare-condition rule",
      "## Values your protocol must state",
      "## What each study SAP states",
      "# Manuscript methods"
    ),
    "skeleton-concept" = c(
      "# Create the skeleton",
      "## Add registry data",
      "## Variable prefixes",
      "# Analyse the skeleton",
      "# Survival analysis with changing income"
    ),
    "tte-clone-censor-weight" = c(
      "# When to use it",
      "# Why weights are needed",
      "# What a study writes",
      "# How to read the results",
      "# What the simulations showed",
      "# Limitations"
    ),
    "tte-choice" = c(
      "# Which design",
      "# Sequential trials",
      "# Analysis options",
      "## As-treated analysis"
    ),
    "tte-weights" = c(
      "# Treatment weights",
      "# Censoring weights",
      "## Deviation at time zero",
      "# Time terms",
      "## Which axes enter each model",
      "## Form of the time terms",
      "# Truncation",
      "# Sensitivity analyses",
      "# Missing data",
      "# Baseline characteristics",
      "# Software"
    ),
    "tte-risks" = c(
      "# Causal contrasts",
      "# Identifying assumptions",
      "# Weighted risks",
      "# Inference",
      "## Number needed to treat",
      "# Heterogeneity and subgroups",
      "# Limitations",
      "# Negative control exposures"
    ),
    "tte-reporting" = c(
      "# Minimum-events rule",
      "## Part-year horizons",
      "# Withheld estimates",
      "## Subgroup levels",
      "# Planning and feasibility",
      "# Protocol adherence"
    ),
    "tte-eligibility" = c(
      "# Enrollment periods",
      "# Eligibility criteria",
      "## Washout",
      "# Treatment strategies",
      "# Assignment procedures",
      "# Qualification at time zero",
      "## Observation",
      "## Outcomes before entry",
      "# Comparator draw",
      "# What the landmark changes"
    ),
    "tte-follow-up" = c(
      "# Follow-up intervals",
      "## Confounder changes",
      "# Outcomes",
      "# Stops and ties",
      "## Administrative end",
      "# Protocol deviation",
      "## Tolerance by arm"
    ),
    "tte-matched-sets" = c(
      "# Memberships and copies",
      "# One copy per person",
      "# The s0 check"
    )
  )
  for (name in names(headings)) {
    text <- article_lines(name)
    for (heading in headings[[name]]) {
      expect_identical(sum(text == heading), 1L, info = paste(name, heading))
    }
  }
})

test_that("readers reach the design and method rules from the referring articles", {
  links <- list(
    "tte-clone-censor-weight" = c(
      "tte-choice.html#which-design",
      "tte-eligibility.html#enrollment-periods",
      "tte-exhibits.html",
      "tte-reporting.html#minimum-events-rule",
      "tte-risks.html",
      "tte-risks.html#inference",
      "tte-spec-schema.html#design",
      "tte-weights.html#treatment-weights",
      "tte-workflow.html"
    ),
    "tte-exhibits" = "tte-clone-censor-weight.html#how-to-read-the-results",
    "tte-choice" = c(
      "tte-clone-censor-weight.html",
      "tte-follow-up.html#protocol-deviation",
      "tte-follow-up.html#stops-and-ties",
      "tte-eligibility.html#qualification-at-time-zero",
      "tte-risks.html#identifying-assumptions",
      "tte-reporting.html#minimum-events-rule",
      "tte-weights.html",
      "tte-risks.html"
    ),
    "tte-risks" = c(
      "tte-clone-censor-weight.html#how-to-read-the-results",
      "tte-choice.html",
      "tte-choice.html#as-treated-analysis",
      "tte-weights.html#truncation",
      "tte-weights.html#censoring-weights",
      "tte-weights.html#sensitivity-analyses",
      "tte-weights.html#time-terms",
      "tte-follow-up.html#stops-and-ties",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#risk-differences-against-exact-truths",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#stress-matrix",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#truncation-bias-and-spread",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#coverage-calibration",
      "tte-reporting.html#withheld-estimates",
      "tte-reporting.html#subgroup-levels",
      "tte-spec-schema.html#the-minimum-events-exemption"
    ),
    "tte-weights" = c(
      "tte-clone-censor-weight.html#why-weights-are-needed",
      "tte-choice.html",
      "tte-eligibility.html#assignment-procedures",
      "tte-follow-up.html#protocol-deviation",
      "tte-follow-up.html#loss-to-follow-up",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#weighting-methods",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#stress-matrix",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#truncation-bias-and-spread",
      "#form-of-the-time-terms",
      "tte-risks.html#inference",
      "tte-risks.html#heterogeneity-and-subgroups",
      "tte-reporting.html#minimum-events-rule"
    ),
    "tte-reporting" = c(
      "tte-risks.html#heterogeneity-and-subgroups",
      "tte-risks.html#inference",
      "tte-spec-schema.html#the-minimum-events-exemption",
      "tte-spec-schema.html#the-feasibility-horizon",
      "tte-workflow.html#feasibility-after-s2-s3_feasibility"
    ),
    "skeleton-concept" = c(
      "skeleton-pipeline.html",
      "tte-workflow.html",
      "#add-registry-data"
    ),
    "skeleton-pipeline" = c(
      "skeleton-concept.html#create-the-skeleton",
      "skeleton-concept.html#variable-prefixes"
    ),
    "tte-methods-sap" = c(
      "tte-workflow.html#s0--build-the-plan",
      "tte-spec-schema.html#every-declared-key-path",
      "tte-reporting.html#planning-and-feasibility",
      "#values-your-protocol-must-state",
      "#when-to-register",
      "tte-weights.html#treatment-weights",
      "tte-weights.html#censoring-weights",
      "tte-weights.html#time-terms",
      "tte-weights.html#truncation",
      "tte-weights.html#missing-data",
      "tte-weights.html#sensitivity-analyses",
      "tte-weights.html#software",
      "tte-risks.html#causal-contrasts",
      "tte-risks.html#weighted-risks",
      "tte-risks.html#inference",
      "tte-risks.html#heterogeneity-and-subgroups",
      "tte-risks.html#negative-control-exposures",
      "tte-reporting.html#minimum-events-rule",
      "tte-eligibility.html#washout",
      "tte-eligibility.html#eligibility-criteria",
      "tte-eligibility.html#treatment-strategies",
      "tte-eligibility.html#assignment-procedures",
      "tte-eligibility.html#comparator-draw",
      "tte-follow-up.html#follow-up-intervals",
      "tte-follow-up.html#administrative-end",
      "tte-follow-up.html#tolerance-by-arm",
      "tte-follow-up.html#stops-and-ties",
      "tte-follow-up.html#outcomes"
    ),
    "tte-eligibility" = c(
      "tte-spec-schema.html#what-each-rule-computes",
      "tte-follow-up.html",
      "tte-follow-up.html#protocol-deviation",
      "tte-follow-up.html#confounder-changes",
      "tte-matched-sets.html",
      "tte-weights.html#treatment-weights"
    ),
    "tte-follow-up" = c(
      "tte-eligibility.html#qualification-at-time-zero",
      "tte-eligibility.html#enrollment-periods",
      "tte-eligibility.html#outcomes-before-entry",
      "tte-spec-schema.html#the-death-column",
      "tte-risks.html#limitations",
      "tte-weights.html#censoring-weights"
    ),
    "tte-spec-schema" = c(
      "tte-clone-censor-weight.html",
      "tte-eligibility.html#observation",
      "tte-follow-up.html#stops-and-ties",
      "tte-reporting.html#part-year-horizons",
      "tte-reporting.html#subgroup-levels",
      "tte-risks.html#heterogeneity-and-subgroups"
    ),
    "tte-matched-sets" = c(
      "tte-eligibility.html#assignment-procedures",
      "tte-eligibility.html#comparator-draw"
    ),
    "r6-class-overview" = c(
      "https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html"
    ),
    "tte-workflow" = c(
      "tte-clone-censor-weight.html#what-a-study-writes",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#the-papers",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#enrollment-and-trial-construction",
      "tte-eligibility.html#washout",
      "tte-methods-sap.html#when-to-register",
      "tte-methods-sap.html#the-rare-condition-rule",
      "tte-methods-sap.html#the-files-that-swereg-writes",
      "tte-spec-schema.html#the-keys-every-enrollment-must-declare",
      "tte-spec-schema.html#the-enrollment-family",
      "tte-spec-schema.html#an-exclusion-on-an-outcome-variable",
      "tte-spec-schema.html#the-subgroups-key",
      "tte-weights.html#time-terms",
      "tte-choice.html",
      "tte-reporting.html#protocol-adherence",
      "tte-reporting.html#minimum-events-rule",
      "tte-risks.html#heterogeneity-and-subgroups",
      "tte-eligibility.html#eligibility-criteria",
      "tte-eligibility.html#qualification-at-time-zero",
      "tte-eligibility.html#assignment-procedures",
      "tte-eligibility.html#comparator-draw"
    ),
    "tte-nomenclature" = c(
      "skeleton-concept.html#variable-prefixes",
      "https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#enrollment-and-trial-construction",
      "tte-choice.html#as-treated-analysis",
      "tte-choice.html#analysis-options",
      "tte-reporting.html#minimum-events-rule",
      "tte-reporting.html#withheld-estimates",
      "tte-weights.html#time-terms",
      "tte-eligibility.html#enrollment-periods",
      "tte-eligibility.html#qualification-at-time-zero",
      "tte-follow-up.html#protocol-deviation",
      "tte-eligibility.html#comparator-draw"
    )
  )
  for (name in names(links)) {
    text <- article_lines(name)
    for (link in links[[name]]) {
      expect_true(
        any(grepl(paste0("](", link, ")"), text, fixed = TRUE)),
        info = paste(name, link)
      )
    }
  }
})

if (file.exists(file.path(val_package_root(), ".Rbuildignore"))) {
  test_that("the website publishes validation and comparison as distinct topics", {
    titles <- c(
      "tte-validation" = "Validation",
      "tte-comparison" = "Comparison with papers and packages"
    )
    for (name in names(titles)) {
      path <- file.path(article_dir, "articles", paste0(name, ".Rmd"))
      expect_true(file.exists(path), info = name)
      front <- rmarkdown::yaml_front_matter(path)
      expect_identical(front$title, titles[[name]])
      expect_null(front$vignette)
    }
  })

  test_that("the evidence articles retain the linked headings and destinations", {
    headings <- list(
      "tte-validation" = c(
        "# Simulation design",
        "# Enrollment scenarios",
        "# Stress matrix",
        "# Plan results",
        "# Coverage calibration",
        "# Truncation, bias and spread",
        "# Risk differences against exact truths"
      ),
      "tte-comparison" = c(
        "# The papers",
        "# Enrollment and trial construction",
        "# Weighting methods",
        "# Cross-package validation matrix",
        "## Repeated comparisons",
        "# Treatment-confounder feedback across packages"
      )
    )
    links <- list(
      "tte-validation" = c(
        "https://github.com/papadopoulos-lab/swereg/blob/main/CLAUDE.md#validation-evidence",
        "tte-comparison.html#cross-package-validation-matrix",
        "tte-comparison.html#repeated-comparisons",
        "tte-comparison.html#treatment-confounder-feedback-across-packages",
        "tte-follow-up.html#protocol-deviation",
        "tte-weights.html#deviation-at-time-zero",
        "tte-weights.html#sensitivity-analyses",
        "tte-risks.html#identifying-assumptions",
        "#risk-differences-against-exact-truths",
        "#plan-results",
        "#enrollment-scenarios",
        "#truncation-bias-and-spread"
      ),
      "tte-comparison" = c(
        "tte-choice.html",
        "tte-eligibility.html",
        "tte-follow-up.html",
        "tte-validation.html",
        "tte-validation.html#simulation-design",
        "tte-validation.html#enrollment-scenarios",
        "tte-validation.html#truncation-bias-and-spread",
        "tte-validation.html#risk-differences-against-exact-truths",
        "tte-matched-sets.html",
        "tte-weights.html#missing-data",
        "tte-weights.html#time-terms",
        "tte-weights.html#treatment-weights",
        "tte-weights.html#censoring-weights",
        "tte-weights.html#truncation",
        "tte-weights.html#sensitivity-analyses",
        "tte-weights.html#software",
        "tte-risks.html#causal-contrasts",
        "tte-risks.html#weighted-risks",
        "tte-risks.html#inference",
        "tte-risks.html#heterogeneity-and-subgroups",
        "tte-risks.html#limitations",
        "tte-risks.html#negative-control-exposures",
        "tte-methods-sap.html",
        "#the-papers",
        "#cross-package-validation-matrix",
        "tte-choice.html#sequential-trials",
        "tte-choice.html#analysis-options",
        "tte-choice.html#as-treated-analysis",
        "tte-weights.html#which-axes-enter-each-model",
        "tte-weights.html#deviation-at-time-zero",
        "tte-weights.html#baseline-characteristics",
        "tte-risks.html#identifying-assumptions",
        "tte-risks.html#number-needed-to-treat",
        "tte-reporting.html#protocol-adherence",
        "tte-reporting.html#minimum-events-rule",
        "tte-eligibility.html#eligibility-criteria",
        "tte-eligibility.html#qualification-at-time-zero",
        "tte-eligibility.html#treatment-strategies",
        "tte-eligibility.html#assignment-procedures",
        "tte-eligibility.html#comparator-draw",
        "tte-eligibility.html#what-the-landmark-changes",
        "tte-follow-up.html#follow-up-intervals",
        "tte-follow-up.html#protocol-deviation",
        "tte-follow-up.html#stops-and-ties",
        "tte-follow-up.html#outcomes"
      )
    )
    for (name in names(headings)) {
      text <- article_lines(file.path("articles", name))
      for (heading in headings[[name]]) {
        expect_identical(sum(text == heading), 1L, info = paste(name, heading))
      }
      for (link in links[[name]]) {
        expect_true(
          any(grepl(paste0("](", link, ")"), text, fixed = TRUE)),
          info = paste(name, link)
        )
      }
    }
  })
}

test_that("the method articles use loss to follow-up consistently", {
  texts <- list(
    follow_up = article_lines("tte-follow-up"),
    weights = article_lines("tte-weights"),
    article_death = swereg:::.doc_paragraph("article_death")
  )
  for (name in names(texts)) {
    expect_false(
      any(grepl("loss of observation", texts[[name]], ignore.case = TRUE)),
      info = name
    )
  }
})

test_that("the as-treated example conditions on history and current covariates", {
  expect_true(any(grepl(
    "$P(A_t \\mid A_{t-1}, L_t)$",
    article_lines("tte-choice"),
    fixed = TRUE
  )))
})

test_that("the workflow excludes earlier statin use and repeated initiation", {
  lines <- article_lines("tte-workflow")
  start <- which(lines == "```yaml")
  expect_length(start, 1L)
  end <- min(which(lines == "```" & seq_along(lines) > start))
  path <- file.path(withr::local_tempdir(), "spec_v001.yaml")
  writeLines(lines[seq.int(start + 1L, end - 1L)], path)
  spec <- tteplan_read_spec(path)

  # Person 1 initiates twice without a recorded dispensing. Person 2 has a
  # dispensing before the first initiation. Both have an earlier LDL test.
  d <- data.table::data.table(
    id = rep(1:2, each = 3L),
    isoyear = 2020L,
    isoyearweek = rep(c("2020-01", "2020-02", "2020-06"), 2L),
    lab_ldl = c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE),
    rd_statin_status = c(
      "not_initiated",
      "initiated",
      "initiated",
      "not_initiated",
      "not_initiated",
      "initiated"
    ),
    rx_c10aa = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE),
    rd_age_continuous = 50,
    ri_sex = "female",
    osd_i21_to_i24 = FALSE,
    osd_i60_i61_i63 = FALSE,
    osd_e10_to_e14 = FALSE,
    osd_hypertension = FALSE,
    rd_death_any_cause = FALSE
  )
  withr::local_options(swereg.warn_prevalent_user = TRUE)
  expect_no_warning(tteplan_validate_spec(spec, d))
  panel <- tteplan_apply_exclusions(d, spec, list(enrollment_id = "01"))
  expect_identical(panel$eligible, c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
  look_back <- swereg:::.methods_look_back(spec, spec$enrollments[[1]])
  expect_identical(look_back, Inf)
})

test_that("a missing earlier treatment does not break either washout", {
  forms <- swereg:::.TTE_SPEC_RULE_FORMS
  ids <- vapply(forms, `[[`, character(1), "id")
  for (id in c("no_prior_value", "only_prior_value")) {
    f <- forms[[match(id, ids)]]
    f$case$columns$rd_tx <- c(
      "control",
      NA,
      "control",
      "treated",
      rep("control", 4L)
    )
    if (id == "only_prior_value") {
      f$yaml <- sub("value: treated", "value: control", f$yaml, fixed = TRUE)
    }
    actual <- swereg:::.tte_spec_form_run(f, "exclusion_criteria")
    expected <- if (id == "no_prior_value") {
      c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
    } else {
      c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE)
    }
    expect_identical(actual[[f$written]], expected, info = id)
  }
})

test_that("enrollment inclusion precedes global exclusion in attrition", {
  # Person 1 fails both rules. Person 2 fails only the global exclusion.
  d <- data.table::data.table(
    id = 1:4,
    isoyear = 2020L,
    period_id = 1L,
    rd_intervention = FALSE,
    age = c(35, 50, 55, 60),
    flagged = c(TRUE, TRUE, FALSE, FALSE)
  )
  age <- list(
    type = "age_range",
    min = 40L,
    max = 69L,
    implementation = list(variable = "age")
  )
  flag <- list(
    implementation = list(
      source_variable = "flagged",
      source_variable_combined = "flagged",
      window = "lifetime_before_and_after_baseline"
    )
  )
  spec <- list(
    inclusion_criteria = list(isoyears = c(2020L, 2020L)),
    enrollments = list(list(id = "01", additional_inclusion = list(age))),
    exclusion_criteria = list(flag)
  )
  out <- tteplan_apply_exclusions(d, spec, list(enrollment_id = "01"))
  counts <- swereg:::.s1_compute_attrition(
    out,
    attr(out, "eligible_cols"),
    "id"
  )
  .tte_overall <- which(is.na(counts$enrollment_period_id))
  total <- counts[.tte_overall]
  expect_identical(total$n_persons, c(4L, 4L, 3L, 2L))
  expect_identical(
    total$criterion,
    c(
      "before_exclusions",
      "eligible_isoyears",
      "eligible_age",
      "eligible_no_flagged_lifetime_before_and_after_baseline"
    )
  )
  expect_identical(out$eligible, c(FALSE, FALSE, TRUE, TRUE))
})

# ---- the names of workbook sheets -------------------------------------------

# The words before "sheet" that name no sheet: "the two sheets", "each sheet",
# "the feasibility sheets" and "both horizon sheets" (the pair with the two
# horizon grids). "cheat sheet" is no workbook sheet.
SHEET_WORDS <- c(
  "a",
  "an",
  "the",
  "this",
  "that",
  "these",
  "each",
  "every",
  "no",
  "any",
  "one",
  "two",
  "both",
  "first",
  "last",
  "same",
  "required",
  "conditional",
  "workbook",
  "feasibility",
  "horizon",
  "cheat"
)

# The words before "sheet" or "sheets" that name neither a sheet nor one of
# SHEET_WORDS. `known` holds the sheet names. A list, "the Results and Flow
# sheets", is read name by name.
unknown_sheets <- function(lines, known) {
  plain <- function(x) return(tolower(gsub("-", " ", x, fixed = TRUE)))
  text <- gsub("[`*_]", "", paste(lines, collapse = " "))
  text <- gsub("[[:space:]]+", " ", text)
  # A full stop, a semicolon, a colon or a table border ends the phrase.
  parts <- unlist(strsplit(text, "[;:|]|[.!?] "))
  known <- plain(known[order(-nchar(known))])
  ending <- function(x, words) {
    hit <- words[endsWith(x, words)]
    if (length(hit) == 0L) {
      return(NA_character_)
    }
    at <- nchar(x) - nchar(hit)
    return(hit[at == 0L | !grepl("[[:alnum:]]", substr(x, at, at))][1L])
  }
  bad <- character()
  for (part in parts) {
    for (end in gregexpr("\\bsheets?\\b", part, ignore.case = TRUE)[[1L]]) {
      before <- trimws(substr(part, 1L, end - 1L))
      if (end < 1L || !nzchar(before)) {
        next
      }
      rest <- plain(before)
      repeat {
        name <- ending(rest, known)
        if (is.na(name)) {
          if (is.na(ending(rest, SHEET_WORDS))) {
            bad <- c(bad, paste(before, "sheet"))
          }
          break
        }
        rest <- trimws(substr(rest, 1L, nchar(rest) - nchar(name)))
        if (!grepl("(,| and| or)$", rest)) {
          break
        }
        rest <- trimws(sub("(,|,? and|,? or)$", "", rest))
      }
    }
  }
  return(bad)
}

# The text of a file without its fenced code.
sheet_text <- function(path) {
  x <- readLines(path, encoding = "UTF-8", warn = FALSE)
  fence <- grepl("^\\s*```", x)
  # A blank line ends a paragraph, and with it a phrase.
  x[!nzchar(trimws(x))] <- "|"
  return(x[cumsum(fence) %% 2L == 0L & !fence])
}

test_that("the reader of sheet names finds an unknown name", {
  known <- c("Results", "Table 1", "Coverage (ETT)", "Minimum events")
  expect_identical(
    unknown_sheets(
      c(
        "See the `Results` sheet and the Results and Table 1 sheets.",
        "The Coverage (ETT) sheet and the two minimum-events sheets agree.",
        "Both sheets, and the eight required sheets, stay."
      ),
      known
    ),
    character()
  )
  for (text in c(
    "The Summary sheet lists it.",
    "The weight truncation sheets leave it blank.",
    "Read the Summary and Results sheets."
  )) {
    expect_length(unknown_sheets(text, known), 1L)
  }
})

test_that("each sheet that an article or a template names is one that swereg writes", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("qs2")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  # A study with the rare-condition rule and a real s1, so both conditional
  # feasibility sheets and the Rare conditions sheet are written.
  run <- spr_report_pipeline()
  withr::defer(unlink(run$root, recursive = TRUE))
  dir <- withr::local_tempdir()
  suppressMessages(suppressWarnings(utils::capture.output({
    run$plan$export_tables(path = file.path(dir, "tables.xlsx"))
    run$plan$excel_spec_summary(path = file.path(dir, "spec.xlsx"))
  })))
  books <- list.files(dir, pattern = "[.]xlsx$", full.names = TRUE)
  expect_setequal(
    basename(books),
    c("tables.xlsx", "feasibility.xlsx", "spec.xlsx")
  )
  known <- unique(unlist(lapply(books, openxlsx::getSheetNames)))
  files <- c(
    list.files(
      article_dir,
      "[.](Rmd|inc)$",
      full.names = TRUE,
      recursive = TRUE
    ),
    list.files(
      system.file("templates", package = "swereg"),
      "[.]md$",
      full.names = TRUE
    )
  )
  expect_gt(length(files), 20L)
  for (path in files) {
    expect_identical(
      unknown_sheets(sheet_text(path), known),
      character(),
      info = paste0(
        basename(path),
        ": write the name that the workbook shows directly before \"sheet\". ",
        "The sheets are ",
        paste(known, collapse = ", "),
        "."
      )
    )
  }
})

test_that("Figure 1 of the follow-up article names death as an end of follow-up", {
  text <- article_lines("tte-follow-up")
  from <- grep("^```\\{r timeline", text)
  to <- grep("^```$", text)
  code <- text[(from + 1L):(to[to > from][1L] - 1L)]
  env <- new.env()
  weeks <- cstime::dates_by_isoyearweek$isoyearweek
  env$weeks <- weeks[startsWith(weeks, "2020-")]
  env$PW <- 4L
  env$FU <- 12L
  q <- eval(parse(text = code), env)
  labels <- unlist(lapply(ggplot2::ggplot_build(q)$data, function(d) d$label))
  expect_true(any(grepl(
    "Outcome, death, loss to follow-up",
    gsub("\n", " ", labels, fixed = TRUE),
    fixed = TRUE
  )))
})

test_that("the Risks article says that the interval of a ratio of risk ratios can be absent", {
  expect_match(
    swereg:::.doc_paragraph("article_ratio"),
    "It has a percentile interval if one can be computed, and no test.",
    fixed = TRUE
  )
})

test_that("the articles state the corrected facts", {
  read <- function(...) {
    path <- file.path(val_package_root(), "vignettes", ...)
    skip_if_not(file.exists(path))
    return(paste(readLines(path, encoding = "UTF-8"), collapse = "\n"))
  }
  risks <- read("tte-risks.Rmd")
  expect_match(risks, "One row per week avoids most of both.", fixed = TRUE)
  expect_match(
    risks,
    "An outcome in the week of time zero counts.",
    fixed = TRUE
  )
  expect_no_match(risks, "There is no grace period, cloning", fixed = TRUE)
  duration <- read("tte-clone-censor-weight.Rmd")
  expect_match(duration, "Follow-up weeks count from 0", fixed = TRUE)
  expect_match(duration, "treatment may have started earlier", fixed = TRUE)
  expect_match(
    read("tte-spec-schema.Rmd"),
    "each ETT of the sequential design with effects",
    fixed = TRUE
  )
  validation <- read("articles", "tte-validation.Rmd")
  expect_no_match(validation, "swereg has none", fixed = TRUE)
  expect_no_match(validation, "hold only because", fixed = TRUE)
})
