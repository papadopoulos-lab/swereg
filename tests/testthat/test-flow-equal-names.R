# Two steps of the cohort flow that a reader would see under one name.
#
# Each step keeps its own counts and states its window, in the flow diagram,
# the flow tables, the SAP, the TARGET checklist and the feasibility sheets.
#   "No prior rare event" (26 weeks) and "Prior rare event" (lifetime) are
#   computed confounders that the rare-condition rule excludes. Both name the
#   condition "Prior rare event".
#   "Recent event" is the name of two exclusion criteria, over 26 and 52 weeks.
# The expected counts come from the event weeks of the skeleton. The real s1
# runs once per file.

skip_on_cran()
skip_if_not_installed("openxlsx")
skip_if_not_installed("qs2")

FEN_RARE <- "Prior rare event"
FEN_WINDOWS <- c("26 weeks before baseline", "lifetime before baseline")
FEN_VARS <- c("rd_no_osd_rare_b_26wk", "rd_no_osd_rare_b_everbefore")
FEN_CRITERIA <- c("eligible_no_osd_common_26wk", "eligible_no_osd_common_52wk")

fen_entry <- function(name, src, window) {
  entry <- spr_computed(name, src)
  entry$implementation$window <- window
  return(entry)
}

fen_change <- function(spec) {
  spec$confounders <- list(
    spec$confounders[[1L]],
    fen_entry("No prior rare event", "osd_rare_b", 26L),
    fen_entry(FEN_RARE, "osd_rare_b", "lifetime_before_baseline")
  )
  spec$exclusion_criteria <- c(
    spec$exclusion_criteria,
    list(
      fen_entry("Recent event", "osd_common", 26L),
      fen_entry("Recent event", "osd_common", 52L)
    )
  )
  return(doc_ready(spec))
}

fen_cache <- new.env()
fen_run <- function() {
  if (is.null(fen_cache$run)) {
    sk <- spr_skeleton()
    # Three more people have the rare event, in the middle of 2018.
    rare <- attr(sk, "spr_holders")$rare_b
    people <- sk[, .(control = all(rd_tx == "control")), by = id]
    more <- utils::head(setdiff(people$id[people$control], rare), 60L)[58:60]
    sk[id %in% more & isoyearweek == spr_mid_week(), osd_rare_b := TRUE]
    fen_cache$run <- spr_run_s1(
      list(min_n = 10L, decided_by = "01", candidates = FEN_VARS),
      sk,
      fen_change
    )
    root <- fen_cache$run$root
    withr::defer(
      unlink(root, recursive = TRUE),
      envir = testthat::teardown_env()
    )
  }
  return(fen_cache$run)
}

# Whether an event of `src` is in the `width` weeks before each week `at`.
fen_has <- function(sk, id, at, src, width = Inf) {
  weeks <- cstime::dates_by_isoyearweek$isoyearweek
  hit <- sk[[src]] %in% TRUE
  events <- split(match(sk$isoyearweek[hit], weeks) - 1L, sk$id[hit])
  return(mapply(
    function(e, w) return(any(e < w & e >= w - width)),
    events[as.character(id)],
    at
  ))
}

fen_counts <- function(d, arm) {
  return(c(length(unique(d$id)), nrow(d), sum(arm), sum(!arm)))
}

# Persons, person-trials and the person-trials of each arm after each of the
# four steps, for comparison "01".
fen_expected <- function(run) {
  sk <- run$sk
  week <- match(
    sk$isoyearweek,
    cstime::dates_by_isoyearweek$isoyearweek
  ) -
    1L
  treated <- sk$rd_tx %in% "treated"
  first <- tapply(week[treated], sk$id[treated], min)[as.character(sk$id)]
  ok <- as.integer(substr(sk$isoyearweek, 1L, 4L)) %in%
    2018:2019 &
    sk$rd_tx %in% c("treated", "control") &
    sk$rd_age_continuous >= 40 &
    sk$rd_age_continuous <= 80 &
    (is.na(first) | first >= week)
  after <- lapply(c(26, 52), function(width) {
    ok <<- ok & !fen_has(sk, sk$id, week, "osd_common", width)
    d <- data.table::data.table(
      id = sk$id,
      trial = week %/% 4L,
      on = treated
    )[ok]
    d <- d[, .(on = any(on)), by = .(id, trial)]
    return(fen_counts(d, d$on))
  })
  tp <- run$pre[["01"]]$tuples
  for (width in c(26, Inf)) {
    tp <- tp[
      !fen_has(sk, tp$id, tp$recruit_week_index, "osd_rare_b", width)
    ]
    after <- c(after, list(fen_counts(tp, tp$intervention)))
  }
  return(do.call(rbind, after))
}

# The plan of an earlier version whose two confounders have one name: s1c
# stored both steps under one criterion.
fen_old_plan <- function(plan) {
  plan <- plan$clone(deep = TRUE)
  plan$spec$confounders[[2L]]$name <- FEN_RARE
  d <- data.table::copy(plan$sparse_decision)
  data.table::set(d, j = "label", value = FEN_RARE)
  plan$sparse_decision <- d
  plan$enrollment_counts <- lapply(plan$enrollment_counts, function(x) {
    a <- data.table::copy(x$attrition)
    rare <- startsWith(a$criterion, "Excluded (fewer than")
    data.table::set(
      a,
      i = which(rare),
      j = "criterion",
      value = paste("Excluded (fewer than 10 at baseline):", FEN_RARE)
    )
    x$attrition <- a
    return(x)
  })
  return(tte_stamp_stages(plan))
}

fen_labels <- c(
  paste0("Recent event (", c(26, 52), " weeks before baseline)"),
  paste0(FEN_RARE, " (", FEN_WINDOWS, ")")
)

for (stored in c("different", "equal")) {
  test_that(
    paste(
      "steps with one name keep their own counts, with",
      stored,
      "stored names"
    ),
    {
      run <- fen_run()
      plan <- run$plan
      if (stored == "equal") {
        plan <- fen_old_plan(plan)
      }
      want <- fen_expected(run)
      # The four steps differ, so a count of another step is caught.
      expect_equal(anyDuplicated(want[, 2L]), 0L)

      # The flow table of the workbook.
      flow <- swereg:::.workbook_flow_rows(plan, "01")
      expect_equal(anyDuplicated(flow$step), 0L)
      at <- vapply(
        fen_labels,
        function(x) {
          i <- which(startsWith(flow$step_label, x))
          return(if (length(i) == 1L) i else NA_integer_)
        },
        integer(1)
      )
      expect_false(anyNA(at))
      got <- as.matrix(flow[
        at,
        .(n_persons, n_person_trials, n_intervention, n_comparator)
      ])
      expect_equal(unname(got), unname(want))
      removed <- -flow$change_person_trials[at]
      removed <- abs(removed)

      # The flow table of the SAP.
      cells <- strsplit(
        swereg:::.sap_flow_rows(plan, "01"),
        " *[|] *"
      )
      sap <- do.call(rbind, cells)
      sap <- sap[grepl("ecent event|rare event", sap[, 2L]), ]
      expect_equal(nrow(sap), 4L)
      expect_equal(anyDuplicated(sap[, 2L]), 0L)
      expect_match(sap[3L, 2L], fen_labels[3L], fixed = TRUE)
      expect_match(sap[4L, 2L], fen_labels[4L], fixed = TRUE)
      expect_equal(
        matrix(as.numeric(gsub(",", "", sap[, 3:6])), 4L),
        unname(want)
      )

      # The sheet Attrition by arm: one row per step, left and removed.
      wb <- openxlsx::createWorkbook()
      swereg:::.write_overview_attrition(wb, plan)
      path <- withr::local_tempfile(fileext = ".xlsx")
      openxlsx::saveWorkbook(wb, path)
      m <- openxlsx::read.xlsx(path, "Attrition by arm", colNames = FALSE)
      m[] <- lapply(m, as.character)
      label <- c(
        paste("Excl.", fen_labels[1:2]),
        paste("Excluded (fewer than 10 at baseline):", fen_labels[3:4])
      )
      rows <- lapply(label, function(x) which(m[[2L]] == x))
      expect_equal(lengths(rows), rep(2L, 4L))
      left <- m[vapply(rows, `[`, 1L, 1L), 3:4]
      expect_equal(
        unname(matrix(as.numeric(unlist(left)), 4L)),
        unname(want[, 3:4])
      )
      less <- m[vapply(rows, `[`, 1L, 2L), 3:4]
      expect_equal(rowSums(matrix(as.numeric(unlist(less)), 4L)), removed)

      # The Coverage (ETT) rows and the TARGET checklist.
      cov <- data.table::rbindlist(swereg:::.coverage_ett_eligibility(
        plan$get_attrition(),
        plan
      ))
      expect_equal(
        sum(cov$enrollment_id == "01" & cov$name %in% label[3:4]),
        2L
      )
      target <- swereg:::.target_item8_enrollment(plan, "01")
      for (x in fen_labels) {
        expect_equal(sum(grepl(x, target, fixed = TRUE)), 1L, info = x)
      }

      # The flow diagram.
      skip_if_not_installed("DiagrammeR")
      skip_if_not_installed("DiagrammeRsvg")
      skip_if_not_installed("rsvg")
      dot <- NULL
      build <- swereg:::.build_consort_dot
      testthat::local_mocked_bindings(
        .build_consort_dot = function(...) {
          dot <<- build(...)
          return(dot)
        },
        .package = "swereg"
      )
      swereg:::.render_consort_sidecars(
        plan,
        swereg:::.plan_cohort_counts(plan, "01"),
        "01",
        "Comparison 1",
        withr::local_tempdir()
      )
      bullets <- strsplit(dot, "\\n", fixed = TRUE)[[1L]]
      for (i in 1:4) {
        line <- grep(fen_labels[i], bullets, fixed = TRUE, value = TRUE)
        expect_length(line, 1L)
        expect_match(
          line,
          paste0("\\b", format(removed[i], big.mark = ","), " person-trials")
        )
      }
    }
  )
}

test_that("s1 stores a different identifier for each excluded condition", {
  plan <- fen_old_plan(fen_run()$plan)
  steps <- swereg:::.tte_sparse_exclusions(plan)
  expect_identical(steps$variable, FEN_VARS)
  expect_equal(anyDuplicated(steps$criterion), 0L)
  # The names of the decision, and so of every list of conditions, differ.
  expect_identical(plan$get_sparse_decision()$label, fen_labels[3:4])
})
