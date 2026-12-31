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

# The template text that a study with one design can show.
.doc_one_design <- function(text, design) {
  # A part can hold one more part.
  part <- "((?:(?!<!--|-->).|<!--(?:(?!-->).)*-->)*)-->"
  gone <- if (design == "sequential") "(?:ccw[a-z_]*|mixed|no_nnt)" else "mixed"
  text <- gsub(
    paste0("(?s)<!-- document ", gone, ":", part),
    "",
    text,
    perl = TRUE
  )
  if (design == "ccw") {
    own <- "(?s)<!-- begin (sequential|nnt) -->.*?<!-- end \\1 -->"
    text <- gsub(own, "", text, perl = TRUE)
  }
  return(text)
}

# The largest number of authored words in one document, by design. The text of
# clone-censor-weight also describes the arms, the clones and the four models.
.DOC_WORD_LIMITS <- list(
  sequential = c(sap = 1500L, methods = 1200L, results = 600L),
  ccw = c(sap = 1800L, methods = 1561L, results = 600L)
)

# `design` is a name of `.DOC_DESIGNS`.
.doc_authored_words <- function(design = "sequential") {
  limits <- .DOC_WORD_LIMITS[[design]]
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  # Each planned verb and its completed form share the rest of the sentence.
  paths <- file.path(dir, paste0(names(limits), ".md"))
  names(paths) <- names(limits)
  for (name in names(limits)) {
    template <- .doc_template(name, authored = TRUE)
    shown <- .doc_one_design(template$text, design)
    text <- .doc_count_text(shown)
    writeLines(c(text, "", .doc_fragments(name, shown)), paths[[name]])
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
      comparisons = c("1" = "sensitivity"),
      omissions = list(list(type = "", id = "", reason = ""))
    )
  )
  outcome <- list(name = "", implementation = list(variable_combined = "x"))
  spec <- list(
    study = study,
    outcomes = list(outcome),
    document_omissions = ""
  )
  return(list(spec = spec, comparison = c("1" = 1L)))
}

# Two comparisons expose the words that name the primary one.
.doc_word_arms <- function(ctx) {
  ctx$spec$enrollments <- lapply(1:2, function(i) {
    return(list(
      id = as.character(i),
      treatment = list(arms = list(intervention = "", comparator = ""))
    ))
  })
  return(ctx)
}

.doc_primary_words <- function(ctx, past = FALSE) {
  text <- .doc_primary(.doc_word_arms(ctx), past)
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
    # The planned methods text has the verbs of the SAP too.
    exempt_list = c(
      .doc_exempt_sentence(ctx, ids, name != "sap", authored = TRUE),
      if (name == "methods") .doc_exempt_verbs(FALSE)
    ),
    not_reported_list = .methods_not_reported_sentence(
      list(ctx = ctx),
      ids,
      authored = TRUE
    ),
    withheld_list = c(
      gsub("EST[AB]|[234] weeks", "", withheld),
      .doc_words[["outcomes"]],
      .doc_words[["no_horizon"]]
    )
  ))
}

# A range and a separate comparison expose both words that join numbers.
.doc_washout_words <- function(past) {
  x <- list(
    ctx = list(comparison = 1:6),
    comparisons = lapply(1:6, function(i) {
      return(list(
        look_back = 1,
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

# Six comparisons of one kind show the words before their numbers.
.doc_entry_words <- function(kind, link) {
  x <- list(
    ctx = list(comparison = 1:6),
    comparisons = lapply(1:6, function(i) {
      return(list(
        look_back = if (i == 5L) 1 else NA,
        any_washout = kind == "table"
      ))
    })
  )
  return(.methods_entry_scope(x, kind, link))
}

# Six comparisons are more than a sentence names one by one.
.doc_many_words <- function() {
  ids <- as.character(1:6)
  ctx <- list(comparison = stats::setNames(1:6, ids))
  return(.doc_name_comparisons(ctx, ids))
}

# One selected trial gives both primary sentences. The comparison label is
# common to them. The cell values and the denominator come from the analysis.
.doc_primary_results <- function(x) {
  x$ctx <- .doc_word_arms(x$ctx)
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
  shared <- .doc_primary(x$ctx, past = TRUE)
  held <- sub(shared, "", .results_primary(x), fixed = TRUE)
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
  role <- .osf_comparison_label(ctx, "1")
  return(list(
    nce = c(.osf_and(c(role, "")), .doc_many_words()),
    sensitivity_comparisons = c(.osf_and(c(role, "")), .doc_many_words()),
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

# One labelled item exposes the prefix of the comparison list. Two horizon
# values expose their join.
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
    c(.doc_controls(x), ""),
    c("", ""),
    c(.methods_deciders(ctx, "1"), "")
  )
  settings <- .methods_values(utils::modifyList(
    x,
    list(ctx = .doc_word_arms(ctx))
  ))
  settings["end"] <- sub(
    admin,
    "",
    sub(.osf_isoweek_sunday(admin), "", settings["end"], fixed = TRUE),
    fixed = TRUE
  )
  # Different finite durations change the criterion.
  second <- item
  second$label <- ""
  second$look_back <- 2
  x$comparisons <- list(item, second)
  several <- .methods_values_settings(x)
  horizons <- "horizon_names"
  for (week in item$weeks) {
    settings[horizons] <- gsub(
      .doc_horizon(spec, week),
      "",
      settings[horizons],
      fixed = TRUE
    )
  }
  lists <- as.list(lists)
  for (key in c("nce", "sensitivity_comparisons", "decided_by")) {
    lists[[key]] <- c(lists[[key]], .doc_many_words())
  }
  return(c(
    lists,
    as.list(several[c("intervention", "comparator")]),
    list(
      finite_look_back = settings[["washout"]],
      washout = c(settings[["washout"]], several[["washout"]]),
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
      "horizon_names"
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
      table_comparisons = .doc_entry_words("table", "for"),
      open_comparisons = .doc_entry_words("open", "in"),
      other_washout_list = .doc_washout_words(name != "sap"),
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
      "Settings",
      "Number"
    ),
    methods = c("Criterion", "Persons", "Arm", "Settings"),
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
  values <- c(.doc_rule_words(name), list(omissions = .doc_omissions(ctx)))
  if (name == "results") {
    values <- c(values, .doc_results_words(ctx))
  } else {
    values <- c(values, .doc_methods_words(name, ctx))
  }
  if (name == "sap") {
    # The table of the study variables has the codes.
    values$outcome_list <- NULL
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
  keys <- regmatches(text, gregexpr("`\\[[a-z_]+\\]`", text))[[1L]]
  keys <- sub("`\\[([a-z_]+)\\]`", "\\1", keys)
  fragments <- values[keys[keys %in% names(values)]]
  return(c(shared, extra, gsub("\\b[1-6]\\b", "", unlist(fragments))))
}
