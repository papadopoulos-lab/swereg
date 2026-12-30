# The template reader already resolves tense and shared paragraphs. Keep both
# branches of every conditional, including comments hidden in the article.
.doc_count_text <- function(text) {
  text <- gsub(
    "<!-- (begin|end) [a-z_]+ -->|<!-- document [a-z_]+:|-->",
    " ",
    text
  )
  return(gsub("`[^`]*`", " ", text))
}

.doc_check_cells <- function(lines, name) {
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  writeLines(lines, path)
  cells <- attr(org::words_per_file(path), "long_cells")
  .doc_check_long(cells, name)
  return(invisible(NULL))
}

.doc_check_long <- function(cells, name) {
  if (nrow(cells)) {
    stop(
      name,
      " cell ",
      cells$words[1L],
      " words exceeds limit 30. ",
      cells$text[1L],
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

.doc_authored_words <- function() {
  limits <- c(sap = 1500L, methods = 1200L, results = 600L)
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  # Each planned verb and its completed form share the rest of the sentence.
  paths <- file.path(dir, paste0(names(limits), ".md"))
  names(paths) <- names(limits)
  for (name in names(limits)) {
    template <- .doc_template(name, authored = TRUE)
    text <- .doc_count_text(template$text)
    writeLines(c(text, "", .doc_fragments(name, template$text)), paths[[name]])
  }
  counts <- org::words_per_file(paths)
  cells <- attr(counts, "long_cells")
  if (nrow(cells)) {
    .doc_check_long(cells, basename(cells$file[1L]))
  }
  n <- stats::setNames(as.numeric(counts), names(limits))
  attr(n, "long_cells") <- cells
  for (name in names(limits)) {
    if (n[[name]] > limits[[name]]) {
      stop(
        name,
        " ",
        n[[name]],
        " words exceeds limit ",
        limits[[name]],
        call. = FALSE
      )
    }
  }
  return(n)
}

# The plan supplies the ETT IDs. Run the mixed case once to expose the
# pooled, separate and unrecorded branches, then remove their ID labels.
.doc_setting_words <- function() {
  settings <- lapply(c(TRUE, FALSE, FALSE, NA, NA), function(flag) {
    return(list(
      estimate_ipcw_pp_separately_by_treatment = flag,
      estimate_ipcw_pp_with_gam = flag
    ))
  })
  mixed <- .target_6h_ipcw_settings(
    stats::setNames(settings, as.character(seq_along(settings))),
    arguments = FALSE
  )
  # The mixed case has a single known trial, a known list and an unknown
  # list. The unrecorded setting can also name a single trial.
  return(paste(mixed, .target_6h_for_etts("")))
}

# One item supplies the wording of a variable-length list. Empty study
# fields leave the label and punctuation in the production formatter.
.doc_word_context <- function() {
  study <- list(
    primary_result = list(
      enrollment = "1",
      outcome = "x",
      weeks = 3,
      estimand = "pp"
    ),
    reporting = list(
      comparisons = c("1" = ""),
      omissions = list(list(type = "", id = "", reason = ""))
    )
  )
  outcome <- list(name = "", implementation = list(variable_combined = "x"))
  spec <- list(study = study, outcomes = list(outcome))
  return(list(spec = spec, comparison = c("1" = 1L)))
}

.doc_primary_words <- function(ctx) {
  text <- .doc_primary(ctx)
  text <- sub(.doc_horizon(ctx$spec, 3), "", text, fixed = TRUE)
  return(sub(.TTE_ESTIMANDS[["pp"]], "", text, fixed = TRUE))
}

# Run the rule formatters with both numbers of comparisons. The plan supplies
# IDs, outcome names, horizon labels and estimands.
.doc_rule_words <- function(name) {
  ids <- c("1", "2")
  ctx <- list(comparison = stats::setNames(1:2, ids))
  held <- expand.grid(
    enrollment_id = "1",
    outcome = "",
    follow_up = c(3, 4),
    estimand = c("ESTA", "ESTB"),
    reportable_weeks = 2,
    stringsAsFactors = FALSE
  )
  withheld <- .osf_doc_withheld_lines(ctx, held)
  return(list(
    exempt_list = .doc_exempt_sentence(
      ctx,
      ids,
      name != "sap",
      authored = TRUE
    ),
    not_reported_list = .methods_not_reported_sentence(
      list(ctx = ctx),
      ids,
      authored = TRUE
    ),
    withheld_list = gsub("EST[AB]|[234] weeks", "", withheld)
  ))
}

# A range and a separate comparison expose both words that join numbers.
# The merged paragraph shares the data source with the new-user criterion.
.doc_washout_words <- function(past, merged) {
  x <- list(
    ctx = list(comparison = 1:6),
    comparisons = lapply(1:6, function(i) {
      return(list(
        look_back = if (merged) Inf else 1,
        other_washouts = list(met = if (i != 5L) "")
      ))
    })
  )
  return(c(
    .methods_other_washout_text(x, past),
    .methods_one_comparison(.osf_doc_comparison(x$ctx, "1")),
    .methods_washout_quantifier("not_met"),
    .methods_washout_scope(x, seq_along(x$comparisons))
  ))
}

.doc_criteria_words <- function() {
  ctx <- list(
    spec = list(
      enrollments = lapply(3:5, function(i) {
        return(list(id = i, document_label = ""))
      })
    ),
    comparison = c("3" = 3, "4" = 4, "5" = 5)
  )
  split <- .osf_split_where(ctx, function(e) {
    return(if (e$id != 5L) "" else character())
  })
  single <- .osf_split_where(ctx, function(e) {
    return(if (e$id == 3L) "" else character())
  })
  split$where <- paste(single$where, split$where)
  return(.methods_criteria_list(list(groups = list(split))))
}

# One selected trial gives both primary sentences. The comparison label is
# common to them. The cell values and the denominator come from the analysis.
.doc_primary_results <- function(x) {
  actual <- .results_primary(x)
  cells <- .results_cells(NULL, FALSE)
  actual <- gsub(cells[1L], "", actual, fixed = TRUE)
  actual <- sub(.doc_count(.DOC_DENOMINATOR), "", actual, fixed = TRUE)
  x$withheld <- data.frame(
    enrollment_id = "1",
    outcome = "",
    follow_up = 3,
    estimand = .TTE_ESTIMANDS[["pp"]]
  )
  held <- sub(.doc_primary(x$ctx), "", .results_primary(x), fixed = TRUE)
  return(c(actual, held))
}

.doc_results_words <- function(ctx) {
  gaps <- lapply(names(.RESULTS_GAPS), function(gap) {
    return(.results_gap_text(gap, c("", ""), authored = TRUE))
  })
  e <- data.frame(
    ett_id = "1",
    enrollment_id = "1",
    outcome_name = "",
    outcome_var = "x",
    follow_up = 3
  )
  x <- list(ctx = ctx, spec = ctx$spec, ett = e, pct = "")
  primary <- .doc_primary_results(x)
  missing <- .results_missing_items(x)
  # An absent subgroup and a withheld joint test have independent labels.
  x$subgroups <- list(.results_subgroup(
    x,
    e,
    "",
    "pp",
    list(test_withheld = TRUE),
    data.table::data.table(subgroup_level = character())
  ))
  levels <- .results_level_items(x)
  group <- utils::tail(names(.results_missing(x, e)), 1L)
  fields <- paste(.results_missing_fields(), collapse = " ")
  groups <- list(list(variable = "1"), list(variable = "2"))
  clean <- function(text) {
    text <- sub(.doc_horizon(ctx$spec, 3), "", text, fixed = TRUE)
    return(sub(.TTE_ESTIMANDS[["pp"]], "", text, fixed = TRUE))
  }
  return(list(
    primary = clean(primary),
    baseline = c(
      .results_baseline(list()),
      .results_baseline_text(ctx, "1", "")
    ),
    estimates = c(
      .results_heading(ctx, "1"),
      .results_paragraph_start(TRUE),
      .results_paragraph_start(FALSE),
      .results_comparator_text(FALSE),
      unlist(gaps),
      .results_counts_text(list(), TRUE, "", "")
    ),
    sensitivity = .results_heading(ctx, "1"),
    subgroup_tables = .results_heading(ctx, "1"),
    level_list = clean(levels),
    not_computed_list = c(
      sub(.doc_horizon(ctx$spec, 3), "", missing, fixed = TRUE),
      .results_missing_names(c("", "")),
      .results_weight_label("", fields, ""),
      clean(group)
    ),
    subgroup_names = .results_subgroup_names(list(subgroups = groups))
  ))
}

# One labelled item exposes each list prefix. Two horizon values expose
# the join in the common list and the join within a comparison.
.doc_list_words <- function(ctx) {
  item <- list(
    label = .osf_doc_comparison(ctx, "1"),
    arms = c(intervention = "", comparator = ""),
    look_back = 1,
    ratio = 1,
    tolerance = c(1, 1),
    weeks = 1:2
  )
  spec <- ctx$spec
  admin <- "2024-01"
  spec$admin_censoring_isoyearweek <- admin
  spec$outcomes[[1L]]$implementation$variable <- "x"
  spec$outcomes[[1L]]$document_codes <- .doc_outcome_codes(
    spec$outcomes[[1L]],
    c(x = "")
  )
  spec$study$reporting$comparisons[] <- "negative_control"
  x <- list(
    ctx = ctx,
    spec = spec,
    weeks = item$weeks,
    outcomes = c("", ""),
    comparisons = list(item)
  )
  lists <- .methods_lists(
    c(.doc_controls(x), ""),
    c("", ""),
    c(.methods_deciders(ctx, "1"), "")
  )
  settings <- .methods_values(x)
  settings["end"] <- sub(
    admin,
    "",
    sub(.osf_isoweek_sunday(admin), "", settings["end"], fixed = TRUE),
    fixed = TRUE
  )
  # One duration appears in the criterion and again at reentry. Different
  # finite durations change reentry. A mixed list adds the lifetime alternative.
  second <- item
  second$label <- ""
  second$look_back <- 2
  x$comparisons <- list(item, second)
  several <- .methods_values_settings(x)
  x$comparisons[[2L]]$look_back <- Inf
  mixed <- .methods_values_settings(x)
  horizons <- c("horizon_names", "horizon_list")
  for (week in item$weeks) {
    settings[horizons] <- gsub(
      .doc_horizon(spec, week),
      "",
      settings[horizons],
      fixed = TRUE
    )
  }
  return(c(
    as.list(lists),
    as.list(several[c("intervention", "comparator")]),
    list(
      finite_look_back = settings[["washout"]],
      washout = c(settings[["washout"]], several[["washout"]]),
      look_back_list = mixed[["look_back_list"]],
      comparison_list = .methods_held_comparisons(
        settings[["comparison_list"]],
        "",
        c(FALSE, TRUE)
      )
    ),
    as.list(settings[c(
      "outcome",
      "outcome_count",
      "confounders",
      "data_start",
      "end",
      "outcome_list",
      "tolerance_list",
      "ratio_list",
      "horizon_names",
      "horizon_list"
    )])
  ))
}

.doc_methods_words <- function(name, ctx) {
  lists <- .doc_list_words(ctx)
  primary <- list(role = "primary", name = "")
  return(c(
    lists,
    list(
      primary = .doc_primary_words(ctx),
      washout_comparisons = c(
        .methods_one_comparison(.osf_doc_comparison(ctx, "1")),
        .methods_some_comparisons(
          list(ctx = list(comparison = 1:6)),
          c(1:4, 6L)
        )
      ),
      merged_washouts = .doc_washout_words(name != "sap", TRUE),
      other_washout_list = .doc_washout_words(name != "sap", FALSE),
      inclusion_list = .doc_criteria_words(),
      exclusion_list = .doc_criteria_words(),
      primary_outcome = .sap_primary_names(list(
        outcomes = list(primary, primary)
      )),
      censoring_settings = .doc_setting_words()
    )
  ))
}

# Count each authored caption once. Counts of tables in an individual
# study depend on the comparison and subgroup lists.
.doc_fragments <- function(
  name,
  text = .doc_template(name, authored = TRUE)$text
) {
  captions <- switch(
    name,
    sap = c(
      "Component",
      "Variable",
      "Criterion",
      "Category",
      "Step",
      "Arm",
      "Number"
    ),
    methods = c("Persons", "Arm"),
    results = c(
      "Persons",
      "Arm",
      "Characteristic",
      "Outcome",
      "Sensitivity",
      "Subgroup"
    )
  )
  shared <- .doc_table_caption(captions, "")
  extra <- c(.doc_title(name), if (name == "sap") .sap_images_text)
  ctx <- .doc_word_context()
  values <- c(.doc_rule_words(name), list(roles = .doc_roles(ctx)))
  if (name == "results") {
    values <- c(values, .doc_results_words(ctx))
  } else {
    values <- c(values, .doc_methods_words(name, ctx))
  }
  # One comparison uses the study's arm labels. The article supplies its
  # own outcome. A single finite look-back always has a duration.
  text <- gsub("(?m)^\\|.*$", "", text, perl = TRUE)
  text <- gsub(
    "<!-- begin (one_comparison|article) -->.*?<!-- end \\1 -->",
    "",
    text,
    perl = TRUE
  )
  text <- gsub(
    "(<!-- begin finite_look_back -->[^`]+)`\\[washout\\]`",
    "\\1`[finite_look_back]`",
    text
  )
  text <- gsub(
    "(<!-- document merged_washouts: *)`\\[other_washout_list\\]`",
    "\\1`[merged_washouts]`",
    text
  )
  keys <- regmatches(text, gregexpr("`\\[[a-z_]+\\]`", text))[[1L]]
  keys <- sub("`\\[([a-z_]+)\\]`", "\\1", keys)
  fragments <- values[keys[keys %in% names(values)]]
  return(c(shared, extra, gsub("\\b[1-6]\\b", "", unlist(fragments))))
}
