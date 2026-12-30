# The texts are close to their limits, and the counter stops above a limit.
# Shorter paragraphs leave room for the words that a test adds.
doc_count_room <- function(env = parent.frame()) {
  p <- swereg:::.doc_paragraphs()
  p[c("imputation", "competing_death", "confounder_change")] <- "Text."
  testthat::local_mocked_bindings(
    .doc_paragraphs = function() p,
    .package = "swereg",
    .env = env
  )
  return(p)
}

test_that("the authored SAP, methods, results and table cells meet their limits", {
  counts <- swereg:::.doc_authored_words()
  limits <- c(sap = 1500L, methods = 1200L, results = 600L)
  expect_identical(names(counts), names(limits))
  expect_true(all(counts > 0 & counts <= limits))
  expect_equal(nrow(attr(counts, "long_cells")), 0L)
})

test_that("the counter exposes conditional text, repeats shared prose and excludes inserts", {
  source <- paste(
    "one <!-- document never:two three--> <!-- begin always -->four<!-- end always -->",
    "<!-- use truncation_lower --> <!-- use no_matches --> <!-- use truncation_lower --> <!-- use no_matches -->",
    "`[study]` `do not count` $x+y$",
    "",
    "| A | B |",
    "|---|---|",
    "| a | b |",
    sep = "\n"
  )
  text <- swereg:::.doc_expand(source, "present")
  path <- withr::local_tempfile(fileext = ".md")
  writeLines(swereg:::.doc_count_text(text), path)
  expect_equal(org::words_per_file(path)[[1L]], 16L)
})

test_that("each template reaches its own limit and stops one word over", {
  caps <- c(sap = 1500L, methods = 1200L, results = 600L)
  original <- swereg:::.doc_template
  extra <- rep("", 3L)
  names(extra) <- names(caps)
  testthat::local_mocked_bindings(
    .doc_template = function(name, ...) {
      x <- original(name, ...)
      x$text <- paste(x$text, extra[[name]], sep = "\n\n")
      return(x)
    },
    .package = "swereg"
  )
  actual <- swereg:::.doc_authored_words()
  for (key in names(caps)) {
    n <- caps[[key]]
    extra[key] <- strrep("word ", n - actual[[key]])
    expect_equal(swereg:::.doc_authored_words()[[key]], n)
    extra[key] <- paste0(extra[key], "word")
    expect_error(
      swereg:::.doc_authored_words(),
      paste(key, n + 1, "words exceeds limit", n),
      fixed = TRUE
    )
    extra[key] <- ""
  }
})

test_that("a rendered variable cell may contain thirty words", {
  plan <- doc_plan()
  plan$document_sources$variables$definition[1] <- strrep("word ", 30)
  expect_no_error(plan$write_documents())
  plan$document_sources$variables$definition[1] <- strrep("word ", 31)
  expect_error(
    plan$write_documents(),
    "sap cell 31 words exceeds limit 30",
    fixed = TRUE
  )
})

test_that("counting needs Pandoc but a saved plan can still write Markdown", {
  p <- swereg::tteplan_load(doc_plan()$save())
  withr::local_envvar(c(RSTUDIO_PANDOC = "", PATH = ""))
  expect_error(swereg:::.doc_authored_words(), "needs pandoc")
  expect_error(p$reload_spec(quiet = TRUE), "needs pandoc")
  expect_warning(paths <- p$write_documents(), "pandoc is not on the PATH")
  expect_true(all(endsWith(paths, ".md") & file.exists(paths)))
})
test_that("R prose counts with each document and omits inserted values", {
  text <- swereg:::.doc_fragments("results")
  expect_true(any(grepl(
    "No weighted baseline panel was stored",
    text,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "The minimum-events rule withheld",
    text,
    fixed = TRUE
  )))
  for (n in c("sap", "methods")) {
    fragments <- swereg:::.doc_fragments(n)
    expect_true(any(grepl(
      "all estimates of the primary outcome outcomes in these comparisons",
      fragments,
      fixed = TRUE
    )))
    expect_true(any(grepl(
      "generalized linear models",
      fragments,
      fixed = TRUE
    )))
    expect_false(any(grepl("A fictional comparison.", fragments, fixed = TRUE)))
  }
})

test_that("the count includes both branches and each use of a paragraph", {
  doc_count_room()
  original <- swereg:::.doc_template
  counts <- swereg:::.doc_authored_words()
  testthat::local_mocked_bindings(
    .doc_template = function(name, ...) {
      x <- original(name, ...)
      if (name == "sap") {
        x$text <- paste(
          x$text,
          swereg:::.doc_expand(
            paste(
              "<!-- document no_controls:alpha beta gamma-->",
              "<!-- begin controls -->delta epsilon<!-- end controls -->",
              "<!-- use truncation_lower --> <!-- use no_matches -->",
              "<!-- use truncation_lower --> <!-- use no_matches -->",
              sep = "\n\n"
            ),
            "past"
          ),
          sep = "\n\n"
        )
      }
      return(x)
    },
    .package = "swereg"
  )
  expect_equal(as.numeric(swereg:::.doc_authored_words() - counts), c(17, 0, 0))
})

test_that("R wording changes the rendered fallback and the authored count together", {
  doc_count_room()
  before <- swereg:::.doc_authored_words()
  words <- swereg:::.results_words
  words["baseline"] <- paste("additional words", words["baseline"])
  words["respectively"] <- paste(words["respectively"], "in order")
  words["events"] <- paste(words["events"], "per arm")
  words["difference"] <- paste(words["difference"], "by trial")
  testthat::local_mocked_bindings(.results_words = words, .package = "swereg")
  expect_true(
    words[["baseline"]] %in%
      doc_lines("results_autogenerated", doc_full_plan(), "results")
  )
  expect_equal(as.numeric(swereg:::.doc_authored_words() - before), c(0, 0, 8))
})

# This is a vocabulary check. Only org measures the length of the text.
doc_vocabulary <- function(lines) {
  x <- tolower(paste(lines, collapse = " "))
  return(unique(regmatches(x, gregexpr("[[:alpha:]]+", x))[[1L]]))
}

test_that("the count covers the paragraphs rendered at both stages", {
  p <- doc_plan(doc_study)
  for (stage in c("feasibility", "results")) {
    if (stage == "results") {
      p <- doc_subgroup_plan()
    }
    docs <- if (stage == "feasibility") {
      c("methods", "sap")
    } else {
      c("methods", "sap", "results")
    }
    for (name in docs) {
      text <- swereg:::.doc_count_text(
        swereg:::.doc_template(
          name,
          planned = name == "methods" && stage == "feasibility"
        )$text
      )
      rendered <- doc_lines(paste0(name, "_autogenerated"), p, stage)
      fragments <- swereg:::.doc_fragments(name)
      authored <- swereg:::.doc_count_text(
        swereg:::.doc_template(name, authored = TRUE)$text
      )
      prose <- rendered[
        seq_along(rendered) <
          match("## References", rendered, length(rendered) + 1L)
      ]
      prose <- prose[!startsWith(prose, "|")]
      # Values from the synthetic plan include dates, codes, a level and
      # stored skip reasons. The conditional suffix in table(s) joins its stem.
      inserts <- c(
        unlist(p$spec$study),
        unlist(p$document_sources[c(
          "registers",
          "dates",
          "population",
          "reused_identifiers"
        )]),
        "Alpha versus Beta Gamma Delta Eps Zeta",
        "Age Sex men X B rare common condition",
        "year weeks",
        "singular fit file empty model converge",
        "tables"
      )
      expect_identical(
        setdiff(
          doc_vocabulary(prose),
          doc_vocabulary(c(authored, fragments, inserts))
        ),
        character(),
        info = paste(stage, name)
      )
      if (name == "results") {
        anchors <- c(
          "Event counts were unweighted",
          "with rates of",
          "The primary analysis compared"
        )
      } else {
        anchors <- c(
          "at the earliest of",
          "per-protocol analysis with truncated weights also",
          "new-user criterion",
          "minimum-events rule"
        )
      }
      for (anchor in anchors) {
        expect_true(
          any(grepl(anchor, rendered, fixed = TRUE)),
          info = paste(name, stage, anchor)
        )
        expect_true(
          any(grepl(anchor, c(text, fragments), fixed = TRUE)),
          info = paste(name, stage, anchor)
        )
      }
      expect_false(any(grepl(
        "<!--|A fictional comparison|Which strategy has lower risk",
        text
      )))
    }
  }
})

test_that("planned and completed words count once per use of their shared sentence", {
  p <- doc_count_room()
  p["sensitivity"] <- "We {{repeat|repeated}} both."
  testthat::local_mocked_bindings(
    .doc_paragraphs = function() p,
    .package = "swereg"
  )
  before <- swereg:::.doc_authored_words()
  p["sensitivity"] <- sub(
    "{{repeat|repeated}}",
    "{{also repeat|repeated}}",
    p["sensitivity"],
    fixed = TRUE
  )
  expect_equal(
    swereg:::.doc_authored_words()[["methods"]],
    before[["methods"]] + 1
  )
  p["sensitivity"] <- sub("repeated", "already repeated", p["sensitivity"])
  expect_equal(
    swereg:::.doc_authored_words()[["methods"]],
    before[["methods"]] + 2
  )
  p["sensitivity"] <- sub("both", "both planned", p["sensitivity"])
  expect_equal(
    swereg:::.doc_authored_words()[["methods"]],
    before[["methods"]] + 3
  )
  missing <- 1200L - swereg:::.doc_authored_words()[["methods"]]
  p["sensitivity"] <- sub(
    "also",
    paste0(strrep("word ", missing), "also"),
    p["sensitivity"]
  )
  expect_equal(swereg:::.doc_authored_words()[["methods"]], 1200L)
  p["sensitivity"] <- sub("also", "also independently", p["sensitivity"])
  expect_error(
    swereg:::.doc_authored_words(),
    "methods 1201 words exceeds limit 1200",
    fixed = TRUE
  )
})

test_that("the comparison range in both washout clauses reaches the count", {
  original <- swereg:::.methods_some_comparisons
  p <- doc_count_room()
  p["sensitivity"] <- "We {{repeat|repeated}} both."
  testthat::local_mocked_bindings(
    .doc_paragraphs = function() p,
    .package = "swereg"
  )
  before <- swereg:::.doc_authored_words()
  testthat::local_mocked_bindings(
    .methods_some_comparisons = function(x, at) {
      paste("specified", original(x, at))
    },
    .package = "swereg"
  )
  expect_equal(as.numeric(swereg:::.doc_authored_words() - before), c(2, 2, 0))
})

test_that("both comparison sentences render each form and count shared words once", {
  ctx <- list(comparison = c("1" = 1L, "2" = 2L))
  ids <- names(ctx$comparison)
  render <- function() {
    return(c(
      swereg:::.doc_exempt_sentence(ctx, ids[1], FALSE),
      swereg:::.doc_exempt_sentence(ctx, ids, FALSE),
      swereg:::.doc_exempt_sentence(ctx, ids[1]),
      swereg:::.doc_exempt_sentence(ctx, ids),
      swereg:::.methods_not_reported_sentence(list(ctx = ctx), ids[1]),
      swereg:::.methods_not_reported_sentence(list(ctx = ctx), ids)
    ))
  }
  actual <- render()
  expect_identical(
    actual,
    c(
      "Comparison 1 is exempt from the minimum-events rule.",
      "Comparisons 1 and 2 are exempt from the minimum-events rule.",
      "Comparison 1 was exempt from the minimum-events rule.",
      "Comparisons 1 and 2 were exempt from the minimum-events rule.",
      "The estimates of comparison 1 are not listed.",
      "The estimates of comparisons 1 and 2 are not listed."
    )
  )
  p <- doc_count_room()
  p["sensitivity"] <- "We {{repeat|repeated}}."
  testthat::local_mocked_bindings(
    .doc_paragraphs = function() p,
    .package = "swereg"
  )
  before <- swereg:::.doc_authored_words()
  check <- function(name, word, at, n) {
    original <- get(name, asNamespace("swereg"))
    insert <- function(x) gsub(word, paste0(" added ", word), x, fixed = TRUE)
    do.call(
      testthat::local_mocked_bindings,
      c(
        stats::setNames(list(function(...) insert(original(...))), name),
        list(.package = "swereg", .env = environment())
      )
    )
    expected <- actual
    expected[at] <- insert(expected[at])
    expect_identical(which(actual != expected), at)
    expect_identical(render(), expected)
    delta <- swereg:::.doc_authored_words() - before
    expect_equal(as.numeric(delta), n, info = paste(name, word))
  }
  exempt <- ".doc_exempt_sentence"
  check(exempt, "exempt", 1:4, c(1, 1, 1))
  check(exempt, "Comparison ", c(1L, 3L), c(1, 1, 1))
  check(exempt, "Comparisons ", c(2L, 4L), c(1, 1, 1))
  check(exempt, " and ", c(2L, 4L), c(1, 1, 1))
  check(exempt, " is ", 1L, c(1, 0, 0))
  check(exempt, " are ", 2L, c(1, 0, 0))
  check(exempt, " was ", 3L, c(0, 1, 1))
  check(exempt, " were ", 4L, c(0, 1, 1))
  unlisted <- ".methods_not_reported_sentence"
  check(unlisted, "listed", 5:6, c(1, 1, 0))
  check(unlisted, "comparison ", 5L, c(1, 1, 0))
  check(unlisted, "comparisons ", 6L, c(1, 1, 0))
  check(unlisted, " and ", 6L, c(1, 1, 0))
})

test_that("each missing result counts both forms and one shared horizon link", {
  render <- function() {
    return(c(
      swereg:::.results_gap_text("counts", "4 weeks"),
      swereg:::.results_gap_text("counts", c("4 weeks", "8 weeks")),
      swereg:::.results_gap_text("withheld", "4 weeks"),
      swereg:::.results_gap_text("withheld", c("4 weeks", "8 weeks"))
    ))
  }
  actual <- render()
  expect_identical(
    actual,
    c(
      "the numbers of events at 4 weeks were not computed.",
      "the numbers of events at 4 weeks and 8 weeks were not computed.",
      "the risk contrasts at 4 weeks were withheld under the minimum-events rule.",
      "the risk contrasts at 4 weeks and 8 weeks were withheld under the minimum-events rule."
    )
  )
  before <- swereg:::.doc_authored_words()
  check <- function(gap, i, at) {
    words <- swereg:::.RESULTS_GAPS
    phrase <- words[[gap]][i]
    words[[gap]][i] <- paste("added", phrase)
    testthat::local_mocked_bindings(.RESULTS_GAPS = words, .package = "swereg")
    expected <- actual
    expected[at] <- sub(phrase, words[[gap]][i], expected[at], fixed = TRUE)
    expect_identical(which(actual != expected), at)
    expect_identical(render(), expected)
    delta <- swereg:::.doc_authored_words() - before
    expect_equal(as.numeric(delta), c(0, 0, 1), info = paste(gap, i))
  }
  for (i in 1:4) {
    check("counts", i, c(1L, 2L, 1L, 2L)[i])
    check("withheld", i, c(3L, 4L, 3L, 4L)[i])
  }
  gap_text <- swereg:::.results_gap_text
  check_link <- function(kind, word, at) {
    testthat::local_mocked_bindings(
      .results_gap_text = function(gap, ...) {
        text <- gap_text(gap, ...)
        if (gap == kind) {
          text <- sub(word, " ", text, fixed = TRUE)
        }
        return(text)
      },
      .package = "swereg"
    )
    expected <- actual
    expected[at] <- sub(word, " ", expected[at], fixed = TRUE)
    expect_identical(which(actual != expected), at)
    expect_identical(render(), expected)
    delta <- before - swereg:::.doc_authored_words()
    expect_equal(as.numeric(delta), c(0, 0, 1), info = paste(kind, word))
  }
  check_link("counts", " at ", 1:2)
  check_link("counts", " and ", 2L)
  check_link("withheld", " at ", 3:4)
  check_link("withheld", " and ", 4L)
  words <- swereg:::.results_words
  words["gap"] <- " recorded at "
  testthat::local_mocked_bindings(.results_words = words, .package = "swereg")
  expect_identical(render(), sub(" at ", " recorded at ", actual, fixed = TRUE))
  expect_equal(as.numeric(swereg:::.doc_authored_words() - before), c(0, 0, 2))
})

test_that("each list conjunction counts at its own template occurrences", {
  template <- swereg:::.doc_template
  join <- swereg:::.osf_and
  etts <- swereg:::.target_6h_for_etts
  keys <- list(
    exempt_list = c(1, 1, 1),
    not_reported_list = c(1, 1, 0),
    washout_comparisons = c(1, 1, 0),
    other_washout_list = c(1, 1, 0),
    sensitivity_comparisons = c(1, 1, 1),
    decided_by = c(1, 1, 0),
    nce = c(1, 1, 1),
    subgroups = c(1, 1, 0),
    horizon_names = c(1, 1, 0),
    primary_outcome = c(1, 0, 0),
    outcome_names = c(0, 0, 0),
    withheld_list = c(2, 2, 2),
    subgroup_names = c(0, 0, 1),
    censoring_settings = c(4, 4, 0),
    estimates = c(0, 0, 2),
    not_computed_list = c(0, 0, 1)
  )
  testthat::local_mocked_bindings(
    .doc_template = function(name, ...) {
      x <- template(name, ...)
      marks <- gregexpr("`\\[[a-z_]+\\]`", x$text)
      uses <- regmatches(x$text, marks)[[1L]]
      x$text <- paste(uses[uses == paste0("`[", key, "]`")], collapse = "\n\n")
      return(x)
    },
    .target_6h_for_etts = function(ids) {
      text <- etts(ids)
      if (extra) {
        text <- sub(" and ", " and also ", text, fixed = TRUE)
      }
      return(text)
    },
    .osf_and = function(x) {
      text <- join(x)
      if (extra && length(x) > 1L) {
        text <- sub(" and ", " and also ", text, fixed = TRUE)
      }
      return(text)
    },
    .package = "swereg"
  )
  for (key in names(keys)) {
    extra <- FALSE
    before <- swereg:::.doc_authored_words()
    extra <- TRUE
    expect_equal(
      as.numeric(swereg:::.doc_authored_words() - before),
      keys[[key]],
      info = key
    )
  }
})


test_that("conditional R wording counts only the uses that can show it", {
  methods <- swereg:::.methods_words
  p <- doc_count_room()
  p["sensitivity"] <- "We {{repeat|repeated}}."
  testthat::local_mocked_bindings(
    .doc_paragraphs = function() p,
    .package = "swereg"
  )
  times <- list(
    intervention = c(2, 2, 0),
    comparator = c(1, 1, 0),
    source = c(2, 2, 0),
    criteria = c(1, 1, 0),
    duration = c(1, 1, 0),
    outcome = c(1, 1, 0)
  )
  original <- methods
  for (key in names(times)) {
    methods <- original
    methods[key] <- paste("also", methods[key])
    testthat::local_mocked_bindings(
      .methods_words = methods,
      .package = "swereg"
    )
    observed <- swereg:::.doc_authored_words()
    testthat::local_mocked_bindings(
      .methods_words = original,
      .package = "swereg"
    )
    expect_equal(
      as.numeric(observed - swereg:::.doc_authored_words()),
      times[[key]],
      info = key
    )
  }
})

test_that("each comparison prefix belongs to its own prose use", {
  template <- swereg:::.doc_template
  label <- swereg:::.osf_comparison_label
  words <- swereg:::.doc_words
  prefix <- words[["comparison"]]
  sites <- list(
    primary = c(0, 0, 0),
    omissions = c(0, 0, 0),
    baseline = c(0, 0, 1),
    comparison_list = c(1, 1, 0),
    decided_by = c(1, 1, 0),
    nce = c(1, 1, 1),
    sensitivity_comparisons = c(1, 1, 1),
    settings = c(0, 0, 0),
    matrix = c(0, 0, 0),
    washout_comparisons = c(1, 1, 0),
    other_washout_list = c(1, 1, 0),
    exempt_list = c(1, 1, 1),
    withheld_list = c(1, 1, 1),
    not_reported_list = c(1, 1, 0),
    estimates = c(0, 0, 1),
    sensitivity = c(0, 0, 1),
    subgroup_tables = c(0, 0, 1),
    level_list = c(0, 0, 1),
    not_computed_list = c(0, 0, 1),
    persons_table = c(0, 0, 0),
    arm_table = c(0, 0, 0)
  )
  testthat::local_mocked_bindings(
    .doc_template = function(name, ...) {
      x <- template(name, ...)
      tag <- paste0("`[", key, "]`")
      uses <- regmatches(x$text, gregexpr(tag, x$text, fixed = TRUE))[[1L]]
      x$text <- paste(uses, collapse = "\n\n")
      return(x)
    },
    .osf_comparison_label = function(ctx, eid) {
      text <- label(ctx, eid)
      if (remove) {
        return(sub("^comparison ", "", text))
      }
      return(text)
    },
    .package = "swereg"
  )
  for (key in names(sites)) {
    remove <- FALSE
    before <- swereg:::.doc_authored_words()
    remove <- TRUE
    words["comparison"] <- ""
    testthat::local_mocked_bindings(.doc_words = words, .package = "swereg")
    after <- swereg:::.doc_authored_words()
    words <- swereg:::.doc_words
    words["comparison"] <- prefix
    testthat::local_mocked_bindings(.doc_words = words, .package = "swereg")
    expect_equal(as.numeric(before - after), sites[[key]], info = key)
  }
})

test_that("the production comparison lists retain each prefix and join", {
  plan <- doc_plan(doc_study)
  x <- swereg:::.methods_facts(plan, swereg:::.doc_run(plan, "feasibility"))
  x$spec$subgroups <- list(list(name = "Alpha"), list(name = "Beta"))
  x$spec$study$reporting$comparisons[] <- "negative_control"
  x$rare$decided_by <- swereg:::.methods_deciders(x$ctx, c("01", "02"))
  values <- swereg:::.methods_values(x)
  expect_identical(values[["subgroups"]], "Alpha and Beta")
  expect_identical(
    values[["nce"]],
    paste(
      "comparison 1 (Alpha versus Beta),",
      "comparison 2 (Gamma versus Delta) and comparison 3 (Eps versus Zeta)"
    )
  )
  expect_match(values[["decided_by"]], "^comparison 1 .* and comparison 2 ")
  expect_match(values[["primary"]], " in comparison 1 for the outcome ")
  expect_match(values[["horizon_names"]], " and ")
  items <- strsplit(values[["comparison_list"]], "\n")[[1L]]
  expect_length(items, 3L)
  expect_true(all(startsWith(items, paste("- Comparison", 1:3))))
  rows <- strsplit(values[["settings"]], "\n")[[1L]][-(1:2)]
  expect_length(rows, 3L)
  expect_true(all(startsWith(rows, paste("| Comparison", 1:3))))
  # Change one production join at a time. Keep every other field unchanged.
  lists <- swereg:::.methods_lists
  before <- swereg:::.doc_authored_words()
  testthat::local_mocked_bindings(
    .methods_lists = function(...) {
      text <- lists(...)
      text[key] <- sub(" and ", ", ", text[key], fixed = TRUE)
      return(text)
    },
    .package = "swereg"
  )
  for (key in c("nce", "subgroups", "decided_by")) {
    changed <- swereg:::.methods_values(x)
    expected <- values
    expected[key] <- sub(" and ", ", ", values[key], fixed = TRUE)
    expect_identical(changed, expected, info = key)
    delta <- before - swereg:::.doc_authored_words()
    expect_equal(as.numeric(delta), c(1, 1, 0), info = key)
  }
})

test_that("the Results values and count share their comparison labels", {
  plan <- doc_subgroup_plan()
  plan$results_enrollment <- list(
    "01" = list(
      table1_ipw_trunc_main = .xp_table1_main(1L),
      n_baseline = 120L,
      n_baseline_intervention = 60L,
      n_baseline_comparator = 60L
    )
  )
  x <- swereg:::.results_facts(plan, swereg:::.doc_run(plan, "results"))
  before <- swereg:::.results_values(x)
  counts <- swereg:::.doc_authored_words()
  check <- function(name, keys, drop) {
    original <- get(name, asNamespace("swereg"))
    remove <- function(...) {
      return(sub("[Cc]omparison ", "", original(...)))
    }
    do.call(
      testthat::local_mocked_bindings,
      c(
        stats::setNames(list(remove), name),
        list(.package = "swereg", .env = environment())
      )
    )
    after <- swereg:::.results_values(x)
    expect_setequal(names(before)[before != after], keys)
    delta <- counts - swereg:::.doc_authored_words()
    expect_equal(as.numeric(delta), drop, info = name)
  }
  check(".results_baseline_text", "baseline", c(0, 0, 1))
  check(
    ".results_heading",
    c("estimates", "sensitivity", "subgroup_tables"),
    c(0, 0, 3)
  )
  check(
    ".results_analysis_label",
    c("level_list", "not_computed_list"),
    c(0, 0, 2)
  )
})

test_that("the counter follows the production washout at each use", {
  plan <- doc_plan(doc_study)
  x <- swereg:::.methods_facts(plan, swereg:::.doc_run(plan, "feasibility"))
  settings <- swereg:::.methods_values_settings
  render <- function(periods) {
    x$comparisons <- lapply(periods, function(w) {
      item <- x$comparisons[[1L]]
      item$look_back <- w
      return(item)
    })
    return(swereg:::.methods_values(x))
  }
  periods <- list(c(26, 52), 26, c(26, Inf), Inf)
  actual <- lapply(periods, render)
  # Several finite periods stand in the table of the settings only.
  expect_identical(actual[[1]][["washout"]], "")
  expect_identical(actual[[2]][["washout"]], "26 weeks")
  expect_identical(actual[[3]][["washout"]], "26 weeks")
  expect_match(actual[[3]][["settings"]], "26 weeks.*lifetime")
  expect_match(actual[[4]][["settings"]], "lifetime")
  before <- swereg:::.doc_authored_words()
  check <- function(key, word, at, n) {
    testthat::local_mocked_bindings(
      .methods_values_settings = function(x) {
        out <- settings(x)
        out[[key]] <- sub(word, "", out[[key]], fixed = TRUE)
        return(out)
      },
      .package = "swereg"
    )
    for (i in seq_along(periods)) {
      expected <- actual[[i]]
      if (i %in% at) {
        expected[[key]] <- sub(word, "", expected[[key]], fixed = TRUE)
        expect_false(identical(expected, actual[[i]]))
      }
      expect_identical(render(periods[[i]]), expected)
    }
    delta <- before - swereg:::.doc_authored_words()
    expect_equal(as.numeric(delta), c(n, n, 0), info = paste(key, word))
  }
  check("washout", "weeks", c(2, 3), 1)
  check("intervention", "the ", c(1, 3), 2)
  check("comparator", "the ", c(1, 3), 1)
})

test_that("each authored design value counts where the writer uses it", {
  plan <- doc_plan(doc_study)
  x <- swereg:::.methods_facts(plan, swereg:::.doc_run(plan, "feasibility"))
  x$spec$outcomes[[1]]$document_codes <- swereg:::.doc_outcome_codes(
    list(implementation = list(variable = "x")),
    c(x = "A")
  )
  values <- swereg:::.methods_values
  actual <- values(x)
  before <- swereg:::.doc_authored_words()
  check <- function(key, word, n = c(1, 1, 0)) {
    omit <- function(x) {
      out <- values(x)
      out[[key]] <- sub(word, "", out[[key]], fixed = TRUE)
      return(out)
    }
    testthat::local_mocked_bindings(.methods_values = omit, .package = "swereg")
    changed <- swereg:::.methods_values(x)
    expect_identical(names(actual)[changed != actual], key)
    expect_equal(
      as.numeric(before - swereg:::.doc_authored_words()),
      n,
      info = key
    )
  }
  check("outcome_count", "outcomes")
  check("outcome", "the ")
  check("confounders", "confounders", c(0, 2, 0))
  check("outcome_list", "codes")
  check("end", "ISO")
  check("data_start", "Data ")
})

test_that("the counter follows the primary and missing results at each use", {
  plan <- doc_subgroup_plan()
  x <- swereg:::.results_facts(plan, swereg:::.doc_run(plan, "results"))
  p <- x$spec$study$primary_result
  held <- x
  held$withheld <- data.frame(
    enrollment_id = p$enrollment,
    outcome = "Outcome A",
    follow_up = p$weeks,
    reportable_weeks = 0,
    estimand = swereg:::.TTE_ESTIMANDS[[p$estimand]]
  )
  missing <- x
  missing$estimates <- missing$subgroups <- missing$skips <- NULL
  counts <- swereg:::.doc_authored_words()
  check <- function(name, facts, key, word) {
    original <- get(name, asNamespace("swereg"))
    before <- swereg:::.results_values(facts)
    remove <- function(...) {
      return(sub(word, "", original(...), fixed = TRUE))
    }
    do.call(
      testthat::local_mocked_bindings,
      c(
        stats::setNames(list(remove), name),
        list(.package = "swereg", .env = environment())
      )
    )
    after <- swereg:::.results_values(facts)
    expect_identical(names(after)[before != after], key, info = word)
    delta <- counts - swereg:::.doc_authored_words()
    expect_equal(as.numeric(delta), c(0, 0, 1), info = word)
  }
  for (word in c(" persons", ", and", "intervals")) {
    check(".results_primary", x, "primary", word)
  }
  check(".results_primary", held, "primary", "withheld")
  for (word in c("recorded", "reason", "all ")) {
    check(".results_missing_items", missing, "not_computed_list", word)
  }
})

test_that("each washout scope and window reaches both writers and counts", {
  p <- doc_plan(doc_study)
  x <- swereg:::.methods_facts(p, swereg:::.doc_run(p, "feasibility"))
  read <- function() {
    return(unlist(lapply(c(26, Inf), function(period) {
      x$comparisons <- lapply(seq_along(x$comparisons), function(i) {
        comparison <- x$comparisons[[i]]
        comparison$look_back <- period
        comparison$other_washouts <- list(
          met = if (i <= 2L) "One",
          not_met = "Two"
        )
        return(comparison)
      })
      return(c(
        swereg:::.methods_values(x)[["other_washout_list"]],
        swereg:::.sap_values(p, x)[["other_washout_list"]]
      ))
    })))
  }
  actual <- read()
  counts <- swereg:::.doc_authored_words()
  check <- function(name, word) {
    original <- get(name, asNamespace("swereg"))
    remove <- function(...) sub(word, "", original(...), fixed = TRUE)
    do.call(
      testthat::local_mocked_bindings,
      c(
        stats::setNames(list(remove), name),
        list(.package = "swereg", .env = environment())
      )
    )
    expected <- sub(word, "", actual, fixed = TRUE)
    expect_true(all(actual != expected))
    expect_identical(read(), expected, info = word)
    expect_equal(
      as.numeric(counts - swereg:::.doc_authored_words()),
      c(1, 1, 0),
      info = word
    )
  }
  check(".methods_washout_scope", "Eligibility")
  check(".methods_washout_scope", "eligibility")
  check(".methods_washout_quantifier", "every")
  check(".methods_washout_quantifier", "no")
})

test_that("the counted Results clauses reach the estimate and omission paragraphs", {
  plan <- doc_subgroup_plan()
  x <- swereg:::.results_facts(plan, swereg:::.doc_run(plan, "results"))
  x$estimates <- data.table::copy(x$estimates)
  x$estimates$rates_stored[1L] <- FALSE
  before <- swereg:::.results_values(x)
  counts <- swereg:::.doc_authored_words()
  check <- function(name, word, key = "estimates", replacement = "") {
    original <- get(name, asNamespace("swereg"))
    remove <- function(...) sub(word, replacement, original(...), fixed = TRUE)
    do.call(
      testthat::local_mocked_bindings,
      c(
        stats::setNames(list(remove), name),
        list(.package = "swereg", .env = environment())
      )
    )
    after <- swereg:::.results_values(x)
    expect_identical(names(after)[before != after], key, info = word)
    expect_equal(
      as.numeric(counts - swereg:::.doc_authored_words()),
      c(0, 0, if (nzchar(replacement)) -1 else 1),
      info = word
    )
  }
  check(".results_paragraph_start", "analysis")
  check(".results_paragraph_start", "For")
  check(".results_counts_text", "at ")
  check(".results_comparator_text", "respectively")
  check(".results_level_items", "joint", "level_list")
  check(".results_weight_label", "with ", "not_computed_list")
  check(
    ".results_weight_label",
    " weights",
    "not_computed_list",
    " trial weights"
  )
  check(".results_missing_fields", "events", "not_computed_list")
  check(".results_missing_fields", "difference", "not_computed_list")
  fields <- swereg:::.doc_fragments("results")
  expect_true(any(grepl("risk differences by", fields, fixed = TRUE)))
  expect_match(
    before[["not_computed_list"]],
    "risk differences by Sex",
    fixed = TRUE
  )
})

test_that("the single comparison in each washout matches the counted label", {
  p <- doc_plan(doc_study)
  x <- swereg:::.methods_facts(p, swereg:::.doc_run(p, "feasibility"))
  for (period in c(26, Inf)) {
    x$comparisons <- lapply(seq_along(x$comparisons), function(i) {
      item <- x$comparisons[[i]]
      item$look_back <- if (i == 1L) period else NA_real_
      item$other_washouts <- list(met = if (i == 1L) "One")
      return(item)
    })
    for (name in c("sap", "methods")) {
      values <- if (name == "sap") {
        swereg:::.sap_values(p, x)
      } else {
        swereg:::.methods_values(x)
      }
      counted <- swereg:::.doc_fragments(name)
      label <- values[["washout_comparisons"]]
      expect_identical(label, "comparison 1 (Alpha versus Beta)")
      prefix <- sub("1 (Alpha versus Beta)", "", label, fixed = TRUE)
      expect_identical(counted[["washout_comparisons1"]], prefix)
      expect_identical(counted[["other_washout_list2"]], prefix)
      expect_true(startsWith(
        values[["other_washout_list"]],
        paste0("In ", label, ", eligibility ")
      ))
    }
  }
})

test_that("each repeated washout keeps its own conditional wording", {
  whole <- "<!-- use washout -->"
  paragraph <- swereg:::.doc_expand(whole, "present")
  finite <- regmatches(
    paragraph,
    regexpr(
      "<!-- begin finite_look_back -->.*?<!-- end finite_look_back -->",
      paragraph,
      perl = TRUE
    )
  )
  mixed <- paste(
    "`[washout]`",
    "`[other_washout_list]`",
    finite,
    sep = "\n\n"
  )
  blocks <- list(whole = whole, finite = finite, mixed = mixed)
  words <- c(whole = 54, finite = 4, mixed = 1 + 18 + 4)
  text <- ""
  testthat::local_mocked_bindings(
    .doc_template = function(name, ...) {
      tense <- if (name == "sap") "present" else "past"
      prose <- if (name == "results") "" else swereg:::.doc_expand(text, tense)
      return(list(text = prose))
    },
    .package = "swereg"
  )
  before <- swereg:::.doc_authored_words()
  for (key in names(blocks)) {
    for (i in 1:3) {
      text <- paste(rep(blocks[[key]], i), collapse = "\n\n")
      expect_equal(
        as.numeric(swereg:::.doc_authored_words() - before),
        c(1, 1, 0) * i * words[[key]],
        info = paste(key, i)
      )
    }
  }
})
