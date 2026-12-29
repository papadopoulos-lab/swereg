article_dir <- file.path(val_package_root(), "vignettes")

design_articles <- c(
  "tte-eligibility" = "Eligibility and enrollment",
  "tte-follow-up" = "Follow-up",
  "tte-matched-sets" = "Matched sets"
)

article_lines <- function(name) {
  return(readLines(
    file.path(article_dir, paste0(name, ".Rmd")),
    encoding = "UTF-8"
  ))
}

test_that("the design articles have distinct names and topics", {
  for (name in names(design_articles)) {
    path <- file.path(article_dir, paste0(name, ".Rmd"))
    title <- design_articles[[name]]
    expect_true(file.exists(path), info = name)
    expect_identical(rmarkdown::yaml_front_matter(path)$title, title)
    expect_true(any(
      trimws(article_lines(name)) ==
        paste0("%\\VignetteIndexEntry{", title, "}")
    ))
  }
})

test_that("linked design headings name the intended sections", {
  headings <- list(
    "tte-eligibility" = c(
      "# Enrollment periods",
      "# Eligibility criteria",
      "## Washout",
      "# Treatment strategies",
      "# Assignment procedures",
      "# Qualification at time zero",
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

test_that("readers reach the design rules from the referring articles", {
  links <- list(
    "tte-methods-sap" = c(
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
      "tte-methodology.html#treatment-weights"
    ),
    "tte-follow-up" = c(
      "tte-eligibility.html#qualification-at-time-zero",
      "tte-eligibility.html#enrollment-periods",
      "tte-eligibility.html#outcomes-before-entry",
      "tte-spec-schema.html#the-death-column",
      "tte-methodology.html#limitations",
      "tte-methodology.html#censoring-weights"
    ),
    "tte-spec-schema" = "tte-follow-up.html#stops-and-ties",
    "tte-matched-sets" = c(
      "tte-eligibility.html#assignment-procedures",
      "tte-eligibility.html#comparator-draw"
    ),
    "tte-workflow" = c(
      "tte-eligibility.html#eligibility-criteria",
      "tte-eligibility.html#qualification-at-time-zero",
      "tte-eligibility.html#assignment-procedures",
      "tte-eligibility.html#comparator-draw"
    ),
    "tte-nomenclature" = c(
      "tte-eligibility.html#enrollment-periods",
      "tte-eligibility.html#qualification-at-time-zero",
      "tte-follow-up.html#protocol-deviation",
      "tte-eligibility.html#comparator-draw"
    ),
    "tte-timing" = c(
      "tte-eligibility.html",
      "tte-follow-up.html",
      "tte-matched-sets.html"
    ),
    "tte-methodology" = c(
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
