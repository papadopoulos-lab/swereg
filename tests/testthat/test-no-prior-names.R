# A computed confounder whose name in the specification starts with "No ".
#
# The derived column is TRUE for people who never had the condition, and the
# rare-condition rule counts the people who have it. "No prior X" beside a
# count or a decision therefore says the opposite of the truth. Every output
# MUST name the condition, "Prior X".
#
# The study is that of helper-sparse_report.R. The rule excludes "No prior rare
# condition B" and keeps "No prior common condition", which is also a subgroup.
# The pipeline runs once per file.

NPN_RARE <- "No prior rare condition B"
NPN_COMMON <- "No prior common condition"
NPN_WRITTEN <- "no prior (rare|common) condition"

# Where the name may stand as the author wrote it, with the reason. Each entry
# is the name of an output of `.npn_outputs()`. No other output may hold it.
NPN_AS_WRITTEN <- c(
  # The stored identifiers of the steps, which are the keys of the counts. The
  # column `step_label` beside them has the name for a reader.
  "tables.xlsx: Flow, column step",
  # A copy of the parsed specification for programs. It MUST equal `$spec`.
  "results.qs2: spec",
  # The same identifiers, for programs.
  "results.qs2: attrition, column step_name"
)

.npn_skip <- function() {
  skip_on_cran()
  for (pkg in c("openxlsx", "qs2", "ggplot2", "patchwork")) {
    skip_if_not_installed(pkg)
  }
  for (pkg in c("DiagrammeR", "DiagrammeRsvg", "rsvg")) {
    skip_if_not_installed(pkg)
  }
}

.npn_spec <- function(spec) {
  spec$confounders <- lapply(spec$confounders, function(conf) {
    conf$name <- sub("^Prior ", "No prior ", conf$name)
    return(conf)
  })
  spec$subgroups <- list(list(
    name = NPN_COMMON,
    implementation = list(variable = spr_var("osd_common"))
  ))
  spec$min_expected_events_per_arm_per_year <- 1
  return(spec)
}

# Every cell of every sheet of a workbook, named "<file>: <sheet>".
.npn_workbook <- function(path) {
  sheets <- openxlsx::getSheetNames(path)
  out <- lapply(sheets, function(sheet) {
    return(as.character(unlist(suppressWarnings(openxlsx::read.xlsx(
      path,
      sheet = sheet,
      colNames = FALSE
    )))))
  })
  names(out) <- paste0(basename(path), ": ", sheets)
  # The identifiers of the Flow sheet stand in its column `step`.
  if ("Flow" %in% sheets) {
    m <- openxlsx::read.xlsx(path, sheet = "Flow", colNames = FALSE)
    at <- which(vapply(m, function(x) return("step" %in% x), logical(1)))
    stopifnot(length(at) == 1L)
    flow <- paste0(basename(path), ": Flow")
    out[[flow]] <- as.character(unlist(m[-at]))
    out[[paste0(flow, ", column step")]] <- as.character(m[[at]])
  }
  return(out)
}

# Every text of a stored list or table, at any depth.
.npn_strings <- function(x) {
  if (is.list(x)) {
    return(unlist(lapply(x, .npn_strings), use.names = FALSE))
  }
  return(if (is.character(x) || is.factor(x)) as.character(x))
}

# Every text of a plot: its labels, axes, legend and titles.
.npn_drawn <- function(plot) {
  withr::local_pdf(NULL)
  grob <- if (inherits(plot, "patchwork")) {
    patchwork::patchworkGrob(plot)
  } else {
    ggplot2::ggplotGrob(plot)
  }
  walk <- function(g) {
    return(c(
      if (inherits(g, "text")) as.character(g$label),
      unlist(lapply(c(g$grobs, g$children), walk), use.names = FALSE)
    ))
  }
  return(walk(grob))
}

# Every text that `plan` gives a reader: a list of character vectors, one per
# document, workbook sheet, figure, table and printed summary.
.npn_outputs <- function(plan) {
  dir <- plan$dir_results
  unlink(list.files(dir, full.names = TRUE), recursive = TRUE)
  drawn <- list()
  keep <- function(name, text) {
    drawn[[name]] <<- c(drawn[[name]], text)
    return(invisible(NULL))
  }
  read <- function(paths, f) {
    return(stats::setNames(lapply(paths, f), basename(paths)))
  }
  # An image holds no readable text, so the text is kept as it is drawn.
  dot <- swereg:::.build_consort_dot
  testthat::local_mocked_bindings(
    .build_consort_dot = function(...) {
      x <- dot(...)
      keep("CONSORT figures", x)
      return(x)
    },
    .package = "swereg"
  )
  save <- ggplot2::ggsave
  testthat::local_mocked_bindings(
    ggsave = function(filename, plot, ...) {
      keep(basename(filename), .npn_drawn(plot))
      return(save(filename, plot, ...))
    },
    .package = "ggplot2"
  )
  # The texts of the study before its results, then those of the results.
  plan$write_documents(stage = "feasibility")
  planned <- read(
    list.files(dir, pattern = "[.]docx$", full.names = TRUE),
    doc_word_text
  )
  etts <- plan$ett$ett_id
  survival <- lapply(seq_along(etts), function(i) {
    return(list(
      type = "survival",
      enrollment = plan$ett$enrollment_id[i],
      outcome = plan$ett$outcome_var[i],
      follow_up = plan$ett$follow_up[i],
      age_group = plan$ett$age_group[i]
    ))
  })
  printed <- utils::capture.output(suppressMessages(suppressWarnings({
    plan$export_tables()
    plan$excel_spec_summary()
    plan$export(
      c(
        survival,
        list(
          list(
            type = "forest",
            exposures = as.list(stats::setNames(etts, etts))
          ),
          list(type = "consort", enrollment = "01"),
          list(type = "table1", enrollment = "01")
        )
      ),
      dir = file.path(dir, "exhibits")
    )
  })))
  docs <- list.files(dir, pattern = "[.]docx$", full.names = TRUE)
  books <- list.files(dir, pattern = "[.]xlsx$", full.names = TRUE)
  stored <- qs2::qs_read(file.path(dir, "results.qs2"))
  steps <- stored$attrition$step_name
  stored$attrition$step_name <- NULL
  stored[["attrition, column step_name"]] <- steps
  csv <- list.files(dir, "[.]csv$", full.names = TRUE, recursive = TRUE)
  return(c(
    read(docs, doc_word_text),
    stats::setNames(planned, paste("planned", names(planned))),
    unlist(lapply(books, .npn_workbook), recursive = FALSE),
    drawn,
    read(csv, readLines),
    stats::setNames(
      lapply(stored, .npn_strings),
      paste("results.qs2:", names(stored))
    ),
    list(
      "export messages" = printed,
      "TARGET checklist" = spr_report_checklist(plan),
      "printed specification" = utils::capture.output(plan$print_spec_summary())
    )
  ))
}

# The plan with its results and its feasibility result, its outputs, and the
# candidate person-trials of each comparison before the rare-condition rule.
# The skeleton summary counts the people with an event in the skeleton.
.npn_cache <- new.env()
.npn_fixture <- function() {
  if (!is.null(.npn_cache$plan)) {
    return(.npn_cache)
  }
  # s1 deletes the files with the candidates, so they are read before that.
  clear <- swereg:::.clear_s1_work_dir
  testthat::local_mocked_bindings(
    .clear_s1_work_dir = function(work_dir, ...) {
      for (eid in c("01", "02")) {
        path <- swereg:::.s1a_pre_path(work_dir, eid, SPR_SKELETON)
        if (file.exists(path)) {
          .npn_cache$tuples[[eid]] <- qs2::qs_read(path)$tuples
        }
      }
      return(clear(work_dir, ...))
    },
    .package = "swereg"
  )
  sk <- spr_skeleton()
  run <- spr_report_pipeline(sk = sk, change = .npn_spec)
  withr::defer(
    unlink(run$root, recursive = TRUE),
    envir = testthat::teardown_env()
  )
  plan <- run$plan
  utils::capture.output(suppressMessages(suppressWarnings(
    plan$s3_feasibility(
      n_workers = 1L,
      swereg_dev_path = swereg:::.swereg_dev_path()
    )
  )))
  events <- c("osd_a", "osd_common", "osd_rare_b")
  plan$skeleton_summary <- list(
    columns = data.table::data.table(
      column_name = events,
      n_persons_with = vapply(
        events,
        function(v) data.table::uniqueN(sk$id[sk[[v]] %in% TRUE]),
        integer(1)
      )
    ),
    built_at = as.POSIXct("2026-01-01", tz = "UTC")
  )
  .npn_cache$sk <- sk
  .npn_cache$plan <- plan
  .npn_cache$outputs <- .npn_outputs(plan)
  return(.npn_cache)
}

# The people of comparison `eid` who had an event of `src` before they were
# recruited, in one arm. The event weeks come from the skeleton.
.npn_holders <- function(fx, eid, src, intervention) {
  tp <- fx$tuples[[eid]]
  has <- spr_holds(fx$sk, tp, src) & tp$intervention == intervention
  return(length(unique(tp$id[has])))
}

# A sheet as a table, with the names of the row that starts with `first`.
.npn_table <- function(path, sheet, first) {
  m <- openxlsx::read.xlsx(path, sheet = sheet, colNames = FALSE)
  m[] <- lapply(m, as.character)
  h <- which(m[[1L]] %in% first)[1L]
  d <- m[-seq_len(h), , drop = FALSE]
  names(d) <- as.character(unlist(m[h, ]))
  return(d)
}

test_that("no document, sheet, exhibit or printed text calls a condition by its absence", {
  .npn_skip()
  fx <- .npn_fixture()
  out <- fx$outputs
  # Every document, workbook and exhibit is among the outputs.
  expect_true(all(
    c(
      paste0(c("sap", "methods", "osf"), "_autogenerated.docx"),
      paste0("planned ", c("sap", "methods", "osf"), "_autogenerated.docx"),
      "results_autogenerated.docx",
      paste0("tables.xlsx: ", .wb_sheets),
      "feasibility.xlsx: Rare conditions by comparison",
      "feasibility.xlsx: Coverage (whole dataset)",
      paste0(basename(fx$plan$spec_xlsx), ": Rare conditions"),
      "CONSORT figures",
      "tables_love_plot_01.png",
      "01_survival_pp.png",
      "03_forest_pp.png",
      "05_table1_01.csv",
      "TARGET checklist",
      "results.qs2: attrition"
    ) %in%
      names(out)
  ))
  expect_true(all(lengths(out[c("CONSORT figures", "03_forest_pp.png")]) > 0L))
  holds <- vapply(
    out,
    function(x) any(grepl(NPN_WRITTEN, x, ignore.case = TRUE)),
    logical(1)
  )
  expect_identical(names(out)[holds], NPN_AS_WRITTEN)
  # The plan keeps the words of the author, in the specification and in the
  # label that s1b stored.
  expect_true(NPN_RARE %in% .npn_strings(fx$plan$spec$confounders))
  expect_identical(fx$plan$sparse_decision$label, c(NPN_RARE, NPN_COMMON))
})

test_that("the workbooks give the counts of the people who have each condition", {
  .npn_skip()
  fx <- .npn_fixture()
  n <- vapply(
    c("osd_rare_b", "osd_common"),
    function(src) {
      return(min(
        .npn_holders(fx, "01", src, TRUE),
        .npn_holders(fx, "01", src, FALSE)
      ))
    },
    integer(1),
    USE.NAMES = FALSE
  )
  conditions <- c("Prior rare condition B", "Prior common condition")
  decisions <- c("excluded", "adjusted")
  expect_lt(n[1L], 10L)
  expect_gte(n[2L], 10L)
  feasibility <- file.path(fx$plan$dir_results, "feasibility.xlsx")

  d <- .npn_table(feasibility, "Rare conditions by comparison", "Condition")
  expect_identical(d$Condition[1:2], conditions)
  expect_identical(d$Decision[1:2], decisions)
  expect_identical(d[["01 (decides)"]][1:2], as.character(n))

  d <- .npn_table(fx$plan$spec_xlsx, "Rare conditions", "Condition")
  expect_identical(d$Condition, conditions)
  expect_identical(d$Decision, decisions)
  expect_identical(
    d[["Smallest arm count"]],
    c("<10", as.character(n[2L]))
  )

  # The whole skeleton: everyone with an event, at any time.
  coverage <- fx$outputs[["feasibility.xlsx: Coverage (whole dataset)"]]
  expect_true(all(conditions %in% coverage))
})

test_that("the flow gives the people left after the exclusion of those who have the condition", {
  .npn_skip()
  fx <- .npn_fixture()
  condition <- "Prior rare condition B"
  sap <- fx$outputs[["sap_autogenerated.docx"]]
  at <- which(
    sap == paste0("Exclusion: ", condition, " (too few persons at baseline)")
  )
  expect_length(at, 2L)
  show <- function(x) return(format(x, big.mark = ",", trim = TRUE))
  sheet <- .npn_table(
    file.path(fx$plan$dir_results, "tables.xlsx"),
    "Flow",
    "enrollment_id"
  )
  step <- paste("Excluded (fewer than 10 at baseline):", NPN_RARE)
  for (k in 1:2) {
    eid <- c("01", "02")[k]
    tp <- fx$tuples[[eid]]
    left <- tp[!spr_holds(fx$sk, tp, "osd_rare_b")]
    expect_lt(nrow(left), nrow(tp))
    n <- c(
      length(unique(left$id)),
      nrow(left),
      sum(left$intervention),
      sum(!left$intervention)
    )
    expect_identical(sap[at[k] + 1:4], show(n), info = eid)
    row <- sheet[sheet$enrollment_id %in% eid & sheet$step %in% step, ]
    expect_identical(nrow(row), 1L, info = eid)
    expect_match(row$step_label, paste0("^", condition, " [(]rare-condition"))
    expect_identical(as.integer(row$n_persons), n[1L], info = eid)
    expect_identical(as.integer(row$n_person_trials), n[2L], info = eid)
  }
})

test_that("the SAP, the methods and the OSF form exclude and adjust for the condition", {
  .npn_skip()
  out <- .npn_fixture()$outputs
  for (name in c("sap", "methods")) {
    for (stage in c("", "planned ")) {
      x <- out[[paste0(stage, name, "_autogenerated.docx")]]
      expect_true("Exclude Prior rare condition B" %in% x, info = name)
      expect_true(
        "Adjust for Prior common condition, at any time before baseline." %in%
          x,
        info = name
      )
      expect_true(
        any(startsWith(x, "Within each level of Prior common condition,")),
        info = name
      )
    }
  }
  osf <- paste(out[["osf_autogenerated.docx"]], collapse = "\n")
  expect_match(osf, "- Prior rare condition B\n- Prior common condition")
})
