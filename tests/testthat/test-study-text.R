study_path <- function(s, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".yaml", .local_envir = env)
  yaml::write_yaml(s, path)
  return(path)
}

study_read <- function(s) {
  return(tteplan_read_spec(study_path(s)))
}

study_omit <- function(id, type = "outcome", reason = "Outside the question.") {
  return(list(type = type, id = id, reason = reason))
}

test_that("the YAML reader retains study fields and comparison IDs", {
  s <- doc_spec(doc_study)
  s$study$reporting$omissions <- list(
    study_omit("02", "comparison"),
    study_omit("osd_b")
  )
  path <- study_path(s)
  expect_identical(tteplan_read_spec(path)$study, s$study)
  expect_equal(nrow(tteplan_check_spec(path)), 0L)
  s$study$registration <- NULL
  expect_identical(study_read(s)$study, s$study)
  s$study$registration <- list(typo = "unrecognised")
  expect_error(study_read(s), "$/study/registration/typo", fixed = TRUE)
})

test_that("reporting covers every ID once with a defined comparison role", {
  s <- doc_spec(doc_study)
  for (bad in list(
    list("01" = "main", "02" = "main"),
    list("01" = "main", "02" = "main", "04" = "sensitivity"),
    list("01" = "main", "02" = "extra", "03" = "main"),
    list("01" = "main", "02" = c("main", "sensitivity"), "03" = "main"),
    "main"
  )) {
    s$study$reporting$comparisons <- bad
    expect_error(study_read(s), "study.reporting.comparisons", fixed = TRUE)
  }
  s <- doc_spec(doc_study)
  s$study$reporting$omissions <- list(study_omit("osd_b"))
  for (bad in list(
    "osd_a",
    c("osd_a", "osd_a", "osd_b"),
    c("osd_a", "osd_x"),
    c("osd_a", "osd_b", "osd_x")
  )) {
    s$study$reporting$outcomes <- bad
    expect_error(study_read(s), "study.reporting.outcomes", fixed = TRUE)
  }
})

test_that("an omission needs a unique typed ID and a visible reason", {
  s <- doc_spec(doc_study)
  omit <- study_omit("osd_b")
  for (bad in list(
    list(omit, omit),
    list(study_omit("osd_b", "other")),
    list(study_omit("osd_b", "comparison")),
    list(study_omit("02")),
    list(study_omit("osd_b", reason = " \t")),
    list(study_omit("osd_b", reason = "<!-- hidden -->")),
    list(omit[-3L]),
    list(study_omit(c("osd_a", "osd_b"))),
    list(study_omit("osd_b", reason = c("A", "B"))),
    "osd_b",
    NULL
  )) {
    s$study$reporting["omissions"] <- list(bad)
    expect_error(study_read(s), "study.reporting.omissions", fixed = TRUE)
  }
  s$study$reporting$omissions <- omit
  expect_error(study_read(s), "omissions")
})

test_that("the primary result names a main comparison and an included outcome", {
  s <- doc_spec(doc_study)
  for (k in c("enrollment", "outcome", "estimand")) {
    bad <- s
    bad$study$primary_result[[k]] <- "unknown"
    expect_error(
      study_read(bad),
      paste0("study.primary_result.", k),
      fixed = TRUE
    )
    bad$study$primary_result[[k]] <- NULL
    expect_error(
      study_read(bad),
      paste0("study.primary_result.", k),
      fixed = TRUE
    )
  }
  for (id in c("02", "03")) {
    bad <- s
    bad$study$primary_result$enrollment <- id
    expect_error(
      study_read(bad),
      "study.primary_result.enrollment",
      fixed = TRUE
    )
  }
  for (omit in list(study_omit("01", "comparison"), study_omit("osd_a"))) {
    s$study$reporting$omissions <- list(omit)
    expect_error(study_read(s), "study.primary_result", fixed = TRUE)
  }
})

test_that("the primary horizon belongs to exactly one assigned study follow-up", {
  s <- doc_spec(doc_study)
  s$follow_up[[2]]$only_enrollments <- "02"
  for (w in list(156L, 260L, 52.1, 53L, "52", c(52L, 156L), NULL)) {
    s$study$primary_result$weeks <- w
    expect_error(study_read(s), "study.primary_result.weeks", fixed = TRUE)
  }
  s$study$primary_result$weeks <- 52L
  s$follow_up[[3]] <- s$follow_up[[1]]
  expect_error(study_read(s), "study.primary_result.weeks", fixed = TRUE)
  s$follow_up[[3]]$only_enrollments <- "02"
  expect_identical(study_read(s)$study, s$study)
})

test_that("combined outcomes have independent primary and omission choices", {
  s <- doc_spec(doc_study)
  s$outcomes[[1]]$implementation$variable <- c("osd_a", "osd_b")
  ids <- c("osd_a__osd_b", "osd_b")
  s$study$reporting$outcomes <- ids
  s$study$primary_result$estimand <- "itt"
  for (i in 1:2) {
    s$study$primary_result$outcome <- ids[i]
    s$study$reporting$omissions <- list(study_omit(ids[-i]))
    plan <- .ff_plan(s, withr::local_tempdir())
    expect_setequal(plan$ett$outcome_var, ids)
    expect_identical(plan$spec$study, s$study)
    s$study$reporting$omissions <- list(study_omit(ids[i]))
    expect_error(study_read(s), "study.primary_result.outcome", fixed = TRUE)
  }
  s$study$reporting$omissions <- NULL
  s$study$primary_result$outcome <- "osd_a"
  expect_error(study_read(s), "study.primary_result.outcome", fixed = TRUE)
  s$outcomes[[2]]$implementation$variable <- ids[1]
  expect_error(study_read(s), "variable_combined", fixed = TRUE)
})

test_that("the reader counts plain background and question text at their limits", {
  s <- doc_spec(doc_study)
  limits <- c(background = 150L, research_question = 50L)
  for (k in names(limits)) {
    at <- paste(rep("word", limits[[k]]), collapse = " \t\n ")
    s$study[[k]] <- at
    expect_identical(study_read(s)$study[[k]], at)
    s$study[[k]] <- paste0(at, "\u00a0extra")
    expect_error(study_read(s), paste0("study.", k), fixed = TRUE)
    s$study[[k]] <- "Visible text."
  }
})

test_that("hidden text and markup cannot bypass the study word limits", {
  s <- doc_spec(doc_study)
  for (k in c("background", "research_question")) {
    for (bad in list(
      " \t\n",
      "A\u200bword",
      "<!-- hidden -->",
      "a <span hidden>word</span>",
      "See [this](hidden)",
      "Some `r hidden`",
      "## References\nhidden",
      "See $hidden$",
      "**Hidden**",
      "~~~\nhidden\n~~~",
      "word \\text{hidden}",
      "---\ntitle: Hidden\n---",
      "&#8203;",
      c("First", "Second")
    )) {
      s$study[[k]] <- bad
      expect_error(study_read(s), paste0("study.", k), fixed = TRUE)
    }
    s$study[[k]] <- "Visible text."
  }
})

test_that("registration requires explicit answers for supplied fields", {
  s <- doc_spec(doc_study)
  for (k in names(s$study$registration)) {
    bad <- s
    bad$study$registration[[k]] <- " \n"
    expect_error(
      study_read(bad),
      paste0("study.registration.", k),
      fixed = TRUE
    )
  }
  s$study$registration$contributors <- c("Author", "")
  expect_error(study_read(s), "study.registration.contributors", fixed = TRUE)
})

test_that("the checker reports an invalid primary horizon", {
  s <- doc_spec(doc_study)
  s$study$primary_result$weeks <- 260L
  expect_match(
    tteplan_check_spec(study_path(s))$message,
    "study.primary_result.weeks",
    fixed = TRUE
  )
})

test_that("the reader rejects malformed reporting and outcome variables", {
  for (key in c("reporting", "primary_result", "registration")) {
    bad <- doc_spec(doc_study)
    bad$study[[key]] <- "text"
    expect_error(study_read(bad), paste0("study.", key), fixed = TRUE)
  }
  for (var in list("", "  ", 1L, c("osd_a", " "), list("osd_a", NULL))) {
    bad <- doc_spec(doc_study)
    bad$outcomes[[1]]$implementation$variable <- var
    expect_error(study_read(bad), "implementation.variable", fixed = TRUE)
  }
})

test_that("final study documents require explicit reporting and registration", {
  s <- study_read(doc_spec(doc_study))
  expect_true(.tte_validate_study(s, final = TRUE))
  for (key in c(
    "title",
    "background",
    "research_question",
    "primary_result",
    "reporting",
    "registration"
  )) {
    bad <- s
    bad$study[[key]] <- NULL
    expect_error(
      .tte_validate_study(bad, final = TRUE),
      paste0("study.", key),
      fixed = TRUE
    )
  }
  bad <- s
  bad$study$implementation$version <- NULL
  expect_error(
    .tte_validate_study(bad, final = TRUE),
    "study.implementation.version",
    fixed = TRUE
  )
  for (key in names(s$study$registration)) {
    bad <- s
    bad$study$registration[[key]] <- NULL
    expect_error(
      .tte_validate_study(bad, final = TRUE),
      paste0("study.registration.", key),
      fixed = TRUE
    )
  }
  design <- study_read(doc_spec())
  expect_null(design$study$primary_result)
  expect_error(
    .tte_validate_study(design, final = TRUE),
    "study.background",
    fixed = TRUE
  )
})

test_that("a prose reload preserves saved analysis settings and estimates", {
  plan <- doc_full_plan(doc_study)
  plan <- tteplan_load(plan$save())
  original <- plan$spec
  estimates <- plan$get_estimates()
  expect_gt(nrow(estimates), 0L)
  change <- yaml::read_yaml(plan$spec_path)
  change$study$research_question <- "What is the change in risk?"
  change$study$background <- "The strategies differ."
  change$study$registration$statement <- "Registration does not apply."
  expect_no_warning(plan$reload_spec(study_path(change), quiet = TRUE))
  plan <- tteplan_load(plan$save())
  expect_identical(plan$spec$study, change$study)
  expect_identical(
    plan$spec[names(plan$spec) != "study"],
    original[names(original) != "study"]
  )
  expect_identical(
    plan$spec$study$implementation,
    original$study$implementation
  )
  expect_equal(plan$get_estimates(), estimates)

  change$study$research_question <- paste(rep("word", 51L), collapse = " ")
  expect_error(
    plan$reload_spec(study_path(change), quiet = TRUE),
    "study.research_question",
    fixed = TRUE
  )
  expect_identical(plan$spec, tteplan_load(plan$tteplan)$spec)
})

test_that("a changed primary result warns with both values once results exist", {
  change_primary <- function(plan) {
    change <- yaml::read_yaml(plan$spec_path)
    change$study$primary_result$estimand <- "itt"
    change$study$primary_result$weeks <- 156L
    return(change)
  }
  plan <- doc_full_plan(doc_study)
  path <- study_path(change_primary(plan))
  expect_warning(
    expect_message(plan$reload_spec(path), "0 cosmetic field"),
    paste0(
      "primary_result changed after the results were computed:\n",
      "  old: enrollment 01, outcome osd_a, weeks 52, estimand pp\n",
      "  new: enrollment 01, outcome osd_a, weeks 156, estimand itt"
    ),
    fixed = TRUE
  )
  expect_identical(plan$spec$study$primary_result$estimand, "itt")
  expect_identical(plan$spec$study$primary_result$weeks, 156L)
  # The same file again changes nothing.
  expect_no_warning(plan$reload_spec(path, quiet = TRUE))

  # The order of the keys has no meaning, and a change under it still warns.
  change <- change_primary(plan)
  change$study$primary_result <- rev(change$study$primary_result)
  expect_no_warning(plan$reload_spec(study_path(change), quiet = TRUE))
  change$study$primary_result$weeks <- 52L
  expect_warning(
    plan$reload_spec(study_path(change), quiet = TRUE),
    "primary_result changed after the results were computed",
    fixed = TRUE
  )

  # Before s3 the choice is still free.
  before <- doc_plan(doc_study)
  expect_no_warning(before$reload_spec(
    study_path(change_primary(before)),
    quiet = TRUE
  ))
  expect_identical(before$spec$study$primary_result$estimand, "itt")
})

test_that("a mixed reload keeps saved structural values and refreshes valid choices", {
  plan <- doc_plan(doc_study)
  old <- plan$spec
  change <- yaml::read_yaml(plan$spec_path)
  change$study$background <- "A different background."
  change$study$primary_result$enrollment <- "02"
  change$study$reporting$comparisons[["02"]] <- "main"
  change$study$implementation$version <- "v002"
  change$period_width <- old$period_width + 1L
  expect_warning(
    plan$reload_spec(study_path(change), quiet = TRUE),
    "structural changes.*period_width"
  )
  plan <- tteplan_load(plan$save())
  expect_identical(plan$spec$study$background, change$study$background)
  expect_identical(plan$spec$study$primary_result, change$study$primary_result)
  expect_identical(plan$spec$study$reporting, change$study$reporting)
  expect_identical(plan$spec$study$implementation, old$study$implementation)
  expect_identical(plan$spec$period_width, old$period_width)
  expect_identical(plan$period_width, old$period_width)
})

test_that("a reload cannot bind a new primary to a rejected design", {
  plan <- doc_plan(doc_study)
  old <- plan$spec
  change <- yaml::read_yaml(plan$spec_path)
  change$follow_up[[1]]$weeks <- 104L
  change$study$primary_result$weeks <- 104L
  expect_warning(
    expect_error(
      plan$reload_spec(study_path(change)),
      "study.primary_result.weeks",
      fixed = TRUE
    ),
    "structural changes.*follow_up"
  )
  expect_identical(tteplan_load(plan$save())$spec, old)
})

test_that("empty or hidden answers cannot stand in for explicit text", {
  for (value in c("~~deleted~~", "_italic_", "&nbsp;", "hidden\u0001text")) {
    s <- doc_spec(doc_study)
    s$study$research_question <- value
    expect_error(study_read(s), "study.research_question", fixed = TRUE)
  }
  for (value in c("...", "&nbsp;", "`r hidden`")) {
    s <- doc_spec(doc_study)
    s$study$reporting$omissions <- list(study_omit("osd_b", reason = value))
    expect_error(study_read(s), "omissions[1].reason", fixed = TRUE)
    s <- doc_spec(doc_study)
    s$study$registration$statement <- value
    expect_error(study_read(s), "study.registration.statement", fixed = TRUE)
  }
})

test_that("a saved plan needs unique normalised outcome IDs for study documents", {
  p <- doc_plan(doc_study)
  s <- tteplan_load(p$save())$spec
  s$outcomes[[1]]$implementation$variable_combined <- NULL
  expect_error(
    .tte_validate_study(s, final = TRUE),
    "variable_combined",
    fixed = TRUE
  )
})

test_that("named HTML entities cannot supply invisible words", {
  s <- doc_spec(doc_study)
  s$study$background <- "Alpha & Beta"
  expect_identical(study_read(s)$study$background, "Alpha & Beta")
  for (entity in c("&nbsp;", "&ZeroWidthSpace;", "&shy;")) {
    for (key in c("background", "research_question")) {
      bad <- s
      bad$study[[key]] <- entity
      expect_error(study_read(bad), paste0("study.", key), fixed = TRUE)
    }
    bad <- s
    bad$study$reporting$omissions <- list(study_omit("osd_b", reason = entity))
    expect_error(study_read(bad), "omissions[1].reason", fixed = TRUE)
    bad <- s
    bad$study$registration$ethics <- entity
    expect_error(study_read(bad), "study.registration.ethics", fixed = TRUE)
  }
})

test_that("study prose permits combined IDs and rejects inline notes", {
  s <- doc_spec(doc_study)
  s$study$background <- "The outcome is osd_a__osd_b."
  expect_identical(study_read(s)$study$background, s$study$background)
  for (markup in c(
    "^[hidden text]",
    "[^hidden]",
    "![hidden][key]",
    "^hidden^",
    "~hidden~",
    "<https://example.org>"
  )) {
    s$study$background <- markup
    expect_error(study_read(s), "study.background", fixed = TRUE)
  }
})

test_that("a structural reorder keeps each outcome label with its combined ID", {
  p <- doc_full_plan(function(s) {
    s <- doc_study(s)
    s$outcomes[[1]]$implementation$variable <- c("osd_a", "osd_b")
    s$study$reporting$outcomes[1] <- "osd_a__osd_b"
    s$study$primary_result$outcome <- "osd_a__osd_b"
    return(s)
  })
  p <- tteplan_load(p$save())
  grid <- data.table::copy(p$ett)
  change <- yaml::read_yaml(p$spec_path)
  change$outcomes[[1]]$name <- "Combined"
  change$outcomes[[2]]$description <- "Only B."
  change$outcomes[[2]]$role <- "secondary"
  change$outcomes <- rev(change$outcomes)
  expect_warning(
    p$reload_spec(study_path(change), quiet = TRUE),
    "structural changes.*outcomes"
  )
  p <- tteplan_load(p$save())
  expect_identical(p$ett$outcome_var, grid$outcome_var)
  expect_identical(p$ett$ett_id, grid$ett_id)
  a <- p$spec$outcomes[[1]]
  b <- p$spec$outcomes[[2]]
  expect_identical(a$implementation$variable_combined, "osd_a__osd_b")
  expect_identical(b$implementation$variable_combined, "osd_b")
  expect_identical(a$name, "Combined")
  expect_identical(b$name, "Outcome B")
  expect_identical(b$description, "Only B.")
  expect_identical(b$role, "secondary")
  expect_identical(
    unique(p$ett$outcome_name[p$ett$outcome_var == "osd_a__osd_b"]),
    a$name
  )
  expect_identical(
    unique(p$ett$outcome_name[p$ett$outcome_var == "osd_b"]),
    b$name
  )
})

test_that("registration and omissions reject invisible links and allow bare URLs", {
  s <- doc_spec(doc_study)
  url <- "https://example.org/doc_1"
  s$study$registration$statement <- url
  s$study$reporting$omissions <- list(study_omit("osd_b", reason = url))
  expect_identical(study_read(s)$study, s$study)
  for (hidden in c(
    "[](https://example.org)",
    "[text]: https://example.org",
    "[^a]: Hidden note."
  )) {
    bad <- s
    bad$study$registration$statement <- hidden
    expect_error(study_read(bad), "study.registration.statement", fixed = TRUE)
    bad <- s
    bad$study$reporting$omissions[[1]]$reason <- hidden
    expect_error(study_read(bad), "omissions[1].reason", fixed = TRUE)
  }
})

test_that("registration and omission answers cannot consist of raw TeX", {
  s <- doc_spec(doc_study)
  s$study$registration$statement <- "\\phantom{hidden}"
  expect_error(study_read(s), "study.registration.statement", fixed = TRUE)
  s <- doc_spec(doc_study)
  s$study$reporting$omissions <- list(study_omit(
    "osd_b",
    reason = "\\phantom{hidden}"
  ))
  expect_error(study_read(s), "omissions[1].reason", fixed = TRUE)
})

test_that("two outcomes cannot share a name", {
  s <- doc_spec(doc_study)
  s$outcomes[[2L]]$name <- s$outcomes[[1L]]$name
  expect_error(study_read(s), "outcomes.name MUST be unique", fixed = TRUE)
})
