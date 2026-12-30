# The labels come from the plotted layers, including text wrapped for print.
figure_labels <- function(q) {
  labels <- unlist(lapply(ggplot2::ggplot_build(q)$data, function(d) {
    return(d$label)
  }))
  return(stringr::str_squish(labels))
}

figure_spec <- function(width, years, end, ik, ck, horizons) {
  s <- spr_spec_list()
  s$period_width <- width
  s$inclusion_criteria$isoyears <- years
  s$admin_censoring_isoyearweek <- end
  s$enrollments[[1L]]$intervention_tolerance_weeks <- ik
  s$enrollments[[1L]]$comparator_tolerance_weeks <- ck
  s$follow_up <- lapply(horizons, function(n) {
    return(list(label = paste(n, "weeks"), weeks = n))
  })
  return(s)
}

test_that("timeline layers show the windows and horizons of three specifications", {
  a <- figure_spec(1L, c(2017L, 2020L), "2020-53", 0L, 1L, 13L)
  a$exclusion_criteria[[1L]]$implementation$window <- "2 years"
  a$confounders <- a$confounders[1L]
  b <- figure_spec(4L, c(2005L, 2018L), "2019-15", 2L, 0L, c(52L, 104L, 156L))
  b$enrollments[[1L]]$additional_inclusion[[2L]] <- list(
    name = "Entry years",
    type = "isoyear_range",
    min = 2009L,
    max = 2011L
  )
  b$follow_up[[2L]]$only_enrollments <- "02"
  b$feasibility_follow_up_weeks <- 260L
  b$confounders[[2L]]$implementation$window <- 7L
  c <- figure_spec(8L, c(2012L, 2012L), "2016-01", 1L, 3L, c(26L, 78L))
  c$exclusion_criteria <- list(spr_computed("History", "osd_b"))
  c$exclusion_criteria[[1L]]$implementation$window <- 12L
  c$confounders <- c$confounders[1:2]
  c$confounders[[2L]]$implementation$window <- "1 year"
  c$enrollments[[1L]]$additional_exclusion <- list(spr_computed(
    "Other history",
    "osd_c"
  ))
  expected <- list(
    c(
      "ISO years of entry 2017 to 2020",
      "1 week",
      "13 weeks",
      "Washout 104 weeks",
      "Through ISO week 2020-53, inclusive",
      "Intervention 0 weeks / Comparator 1 week"
    ),
    c(
      "ISO years of entry 2009 to 2011",
      "4 weeks",
      "52, 156 weeks",
      "Washout all prior weeks / Confounders 7 weeks and all prior weeks",
      "Through ISO week 2019-15, inclusive",
      "Intervention 2 weeks / Comparator 0 weeks"
    ),
    c(
      "ISO year of entry 2012",
      "8 weeks",
      "26, 78 weeks",
      "Criteria 12 weeks and all prior weeks / Confounders 52 weeks",
      "Through ISO week 2016-01, inclusive",
      "Intervention 1 week / Comparator 3 weeks"
    )
  )
  specs <- list(a, b, c)
  for (i in seq_along(specs)) {
    spec <- tteplan_read_spec(spr_write_spec(
      specs[[i]],
      withr::local_tempdir()
    ))
    q <- swereg:::.tte_timeline(spec)
    labels <- figure_labels(q)
    expect_identical(
      setdiff(expected[[i]], labels),
      character(),
      info = paste("timeline", i)
    )
    expect_true("Time zero" %in% labels)
    expect_true(
      "Outcome, death, loss to follow-up, study end or horizon" %in% labels
    )
    expect_false(any(grepl("260 weeks", labels, fixed = TRUE)))
  }
})

test_that("the comparator draw shows selected IDs once and caps the target", {
  q <- swereg:::.tte_comparator_draw(
    c("A", "B", "C", "D"),
    c("D", "A", "B"),
    1L,
    3L,
    8L,
    17L
  )
  labels <- figure_labels(q)
  expect_true("8-week enrollment period" %in% labels)
  expect_true("Target ratio 3:1 / Seed 17" %in% labels)
  expect_identical(
    labels[labels %in% LETTERS],
    c("A", "B", "C", "D", "A", "B", "D")
  )
  capped <- swereg:::.tte_comparator_draw(
    c("A", "B"),
    c("A", "B"),
    2L,
    3L,
    8L,
    17L
  )
  expect_true(
    "Target 6 / Available 2 / Sample 2 without replacement" %in%
      figure_labels(capped)
  )
})

test_that("the workflow labels use the plan files for the chosen enrollment and ETT", {
  plan <- doc_plan()
  q <- swereg:::.tte_stages(plan$ett[5L], "v003")
  labels <- figure_labels(q)
  expect_identical(
    utils::tail(labels, 6L),
    c(
      "tteplan.qs2",
      "sprtest_raw_02.qs2 sprtest_imp_02.qs2",
      "sprtest_analysis_ETT00005.qs2 sprtest_analysis_itt_ETT00005.qs2",
      "feasibility.xlsx",
      "tteplan.qs2",
      "tables.xlsx feasibility.xlsx results.qs2"
    )
  )
  expect_true("spec_v003.yaml and study" %in% labels)
  expect_true("Analyse both panels and save" %in% labels)
})

test_that("the SAP flow uses person-trials for the draw and persons for attrition", {
  dot <- swereg:::.sap_flow_dot(doc_plan(), "01")
  for (line in c(
    "Comparison 1 (Alpha versus Beta)",
    "Before exclusions\\n80,003 persons\\n180,003 person-trials",
    "Excluded\\n27,996 persons\\n123,870 person-trials",
    "Eligible\\n52,007 persons\\n56,133 person-trials",
    "Comparators not drawn\\n52,827 person-trials",
    "After the draw\\n3,306 person-trials\\nIntervention   1,100\\nComparator   2,206"
  )) {
    expect_match(dot, line, fixed = TRUE)
  }
})

# Render the reference images independently of the document writer. Comparisons
# 1 and 3 share their schedule. Comparison 2 has its own timeline.
figure_plan <- function(env = parent.frame()) {
  return(doc_plan(
    function(s) {
      s$enrollments[[2L]]$intervention_tolerance_weeks <- 3L
      return(s)
    },
    env = env
  ))
}

figure_reference <- function(plan, dir) {
  png <- file.path(dir, c("first.png", "second.png"))
  ggplot2::ggsave(
    png[1L],
    swereg:::.tte_timeline(plan$spec, c(1L, 3L)),
    width = 1600 / 275,
    height = 4.4,
    dpi = 275,
    bg = "white"
  )
  ggplot2::ggsave(
    png[2L],
    swereg:::.tte_timeline(plan$spec, 2L),
    width = 1600 / 275,
    height = 4.4,
    dpi = 275,
    bg = "white"
  )
  if (!length(swereg:::.consort_stack_absent())) {
    png <- c(png, file.path(dir, "first-flow.png"))
    swereg:::.consort_sidecar_render(
      swereg:::.sap_flow_dot(plan, "01"),
      png[3L],
      file.path(dir, "flow.pdf"),
      "01"
    )
  }
  return(png)
}

figure_images <- function(paths, reference) {
  expect_length(paths, length(reference))
  dims <- vapply(paths, .xp_png_dim, numeric(2))
  expect_true(all(dims[1L, ] == 1600))
  expect_equal(sum(dims[2L, ] == 1210), 2L)
  expect_setequal(
    unname(tools::md5sum(paths)),
    unname(tools::md5sum(reference))
  )
}

test_that("Word embeds the expected SAP images and keeps the OSF form plain", {
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not on the PATH")
  plan <- figure_plan()
  paths <- plan$write_documents("feasibility")
  dir <- withr::local_tempdir()
  utils::unzip(paths[2L], exdir = dir)
  media <- list.files(file.path(dir, "word", "media"), full.names = TRUE)
  figure_images(media, figure_reference(plan, dir))
  expect_false(any(startsWith(
    utils::unzip(paths[1L], list = TRUE)$Name,
    "word/media/"
  )))
})

test_that("without pandoc the SAP links to its own PNGs by absolute path", {
  plan <- figure_plan()
  expect_warning(
    paths <- withr::with_path("", plan$write_documents(), action = "replace"),
    "pandoc is not on the PATH"
  )
  md <- readLines(paths[2L])
  dir <- normalizePath(plan$dir_results, winslash = "/")
  images <- file.path(
    dir,
    c(
      "sap_timeline_1_autogenerated.png",
      "sap_timeline_2_autogenerated.png",
      if (!length(swereg:::.consort_stack_absent())) {
        "sap_flow_autogenerated.png"
      }
    )
  )
  for (path in images) {
    expect_true(any(grepl(paste0("](<", path, ">)"), md, fixed = TRUE)))
  }
  figure_images(images, figure_reference(plan, withr::local_tempdir()))
  expect_false(any(startsWith(readLines(paths[1L]), "![")))
})

test_that("a missing diagram package omits only the SAP flow with one message", {
  plan <- doc_plan()
  testthat::local_mocked_bindings(
    .tte_documents_pandoc = function(docs) return(""),
    .consort_stack_absent = function() return("rsvg"),
    .package = "swereg"
  )
  msg <- testthat::capture_messages(paths <- plan$write_documents())
  expect_length(msg, 1L)
  expect_match(
    msg,
    "The SAP omits the flow diagram. Missing packages: rsvg.",
    fixed = TRUE
  )
  md <- readLines(paths[2L])
  expect_identical(
    list.files(plan$dir_results, "[.]png$"),
    "sap_timeline_1_autogenerated.png"
  )
  expect_identical(sum(startsWith(md, "![Study timeline]")), 1L)
  expect_false(any(grepl("sap_flow", md, fixed = TRUE)))
})

test_that("a missing SAP destination cannot silently discard a timeline", {
  plan <- doc_plan()
  testthat::local_mocked_bindings(
    .sap_document = function(plan, stage) {
      return("## Flow of persons and person-trials")
    },
    .package = "swereg"
  )
  expect_error(
    plan$write_documents(),
    "Expected one SAP heading: ## Follow-up",
    fixed = TRUE
  )
})

test_that("long horizons fit below the axis with their week values intact", {
  plan <- doc_plan(function(s) {
    s$follow_up <- lapply(seq(52L, 520L, 52L), function(n) {
      return(list(label = paste(n, "weeks"), weeks = n))
    })
    s$feasibility_follow_up_weeks <- NULL
    return(s)
  })
  q <- swereg:::.tte_timeline(plan$spec, 1:3)
  layers <- ggplot2::ggplot_build(q)$data
  labels <- unlist(lapply(layers, function(d) return(d$label[d$y > 77])))
  expect_false(any(grepl("\n", labels)))
  expect_true("10 horizons" %in% labels)
  expect_true(
    "52, 104, 156, 208, 260, 312, 364, 416, 468, 520 weeks" %in%
      figure_labels(q)
  )
  paths <- swereg:::.sap_timeline_images(plan$spec, withr::local_tempdir())
  expect_gt(.xp_png_dim(paths[1L])[2L], 1210)
})

# A Markdown row becomes its cells, as Word gives one paragraph for each cell.
expect_doc_horizons <- function(paths, read, expected) {
  for (path in paths[2:3]) {
    x <- trimws(sub("^- ", "", read(path)))
    comparison <- "Comparison 1 (Alpha versus Beta)"
    expect_true(comparison %in% x, info = basename(path))
    x <- unlist(strsplit(gsub("^\\| | \\|$", "", x), " | ", fixed = TRUE))
    start <- which(x == "Look-back for earlier use")
    if (!length(expected)) {
      expect_length(start, 0L)
      expect_true(any(grepl(
        "1 year (52 weeks) and 3 years (156 weeks)",
        x,
        fixed = TRUE
      )))
    } else {
      expect_length(start, 1L)
      after <- x[seq_along(x) > start & nzchar(x)]
      # The horizons are the last of the six cells of a row.
      at <- match(names(expected), after)
      expect_identical(
        after[at + 5L],
        unname(expected),
        info = basename(path)
      )
    }
  }
}

test_that("the documents list unequal horizons and describe shared horizons together", {
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not on the PATH")
  check <- function(plan, expected) {
    expect_warning(
      md <- withr::with_path("", plan$write_documents(), action = "replace"),
      "pandoc is not on the PATH"
    )
    expect_doc_horizons(md, readLines, expected)
    expect_doc_horizons(plan$write_documents(), doc_word_text, expected)
  }
  unequal <- doc_plan(function(s) {
    s$follow_up[[2L]]$only_enrollments <- c("01", "02")
    return(s)
  })
  check(
    unequal,
    c(
      "Comparison 1 (Alpha versus Beta)" = "1 year (52 weeks) and 3 years (156 weeks)",
      "Comparison 2 (Gamma versus Delta)" = "1 year (52 weeks) and 3 years (156 weeks)",
      "Comparison 3 (Eps versus Zeta)" = "1 year (52 weeks)"
    )
  )
  shared <- doc_plan()
  saved <- swereg::tteplan_load(shared$save())
  check(saved, character(0))
})

test_that("the SAP omits feasibility-only schedules and keeps comparison numbers", {
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not on the PATH")
  plan <- doc_plan(function(s) {
    s$follow_up <- lapply(s$follow_up, function(f) {
      f$only_enrollments <- c("02", "03")
      return(f)
    })
    return(s)
  })
  expect_warning(
    paths <- withr::with_path("", plan$write_documents(), action = "replace"),
    "pandoc is not on the PATH"
  )
  expected_horizons <- c(
    "Comparison 2 (Gamma versus Delta)" = "1 year (52 weeks) and 3 years (156 weeks)",
    "Comparison 3 (Eps versus Zeta)" = "1 year (52 weeks) and 3 years (156 weeks)"
  )
  expect_doc_horizons(paths, readLines, expected_horizons)
  filename <- "sap_timeline_2_autogenerated.png"
  expect_identical(list.files(plan$dir_results, "^sap_timeline"), filename)
  md <- readLines(paths[2L])
  expect_identical(sum(startsWith(md, "![Study timeline]")), 1L)
  expect_true(any(grepl(filename, md, fixed = TRUE)))
  dir <- withr::local_tempdir()
  expected <- file.path(dir, "schedule.png")
  q <- swereg:::.tte_timeline(plan$spec, 2:3)
  expect_true("Comparisons 2, 3" %in% figure_labels(q))
  ggplot2::ggsave(
    expected,
    q,
    width = 1600 / 275,
    height = 4.4,
    dpi = 275,
    bg = "white"
  )
  digest <- unname(tools::md5sum(expected))
  png <- file.path(plan$dir_results, filename)
  expect_identical(unname(tools::md5sum(png)), digest)
  word <- plan$write_documents()
  expect_doc_horizons(word, doc_word_text, expected_horizons)
  utils::unzip(word[2L], exdir = dir)
  media <- list.files(file.path(dir, "word", "media"), full.names = TRUE)
  expect_length(media, 1L + !length(swereg:::.consort_stack_absent()))
  expect_true(digest %in% tools::md5sum(media))
})

test_that("a timeline keeps the original number after a comparison is omitted", {
  p <- doc_plan(doc_study)
  p$spec$study$reporting$omissions <- list(list(
    type = "comparison",
    id = "02",
    reason = "Outside scope."
  ))
  s <- swereg:::.doc_spec(p)
  expect_true("Comparison 3" %in% figure_labels(swereg:::.tte_timeline(s, 2L)))
})
