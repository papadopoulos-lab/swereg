# The Subgroups sheet reads the per-level decision of the
# minimum-events rule.
#
# The fixture of helper-horizon-subgroup.R runs the real `$s3_analyze()` and
# `$export_tables()`. In ETT00001 the whole ETT passes and the level "thin" of
# `rd_sg` fails. In ETT00006 both levels pass. The sheet MUST write NE in the
# ratio cells of a failing level, and in the interaction-test cells of the
# "all" row when any level fails.

skip_if_not_installed("data.table")

# The rows of the Subgroups sheet for one ETT and `rd_sg`, as text.
.sr_rows <- function(xlsx, ett) {
  m <- openxlsx::read.xlsx(
    xlsx,
    sheet = "Subgroups",
    colNames = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE
  )
  m[] <- lapply(m, as.character)
  h <- which(apply(m, 1L, function(r) "Subgroup" %in% r))[1L]
  out <- m[-seq_len(h), , drop = FALSE]
  names(out) <- as.character(unlist(m[h, ]))
  return(out[out$ETT == ett & out$Subgroup == "rd_sg", , drop = FALSE])
}

# One cell of the sheet, by level and column.
.sr_cell <- function(rows, level, col) {
  hit <- which(rows$Level == level)
  expect_length(hit, 1L)
  return(rows[[col]][hit])
}

# TRUE when the cell holds a finite number.
.sr_num <- function(x) {
  return(is.finite(suppressWarnings(as.numeric(x))))
}

# TRUE when the cell holds a numeric confidence interval.
.sr_ci <- function(x) {
  return(!is.na(x) && grepl("^[0-9.]+ to [0-9.]+$", x))
}

SR_RATIO <- list(
  pp = c("PP RR", "PP RR 95% CI"),
  itt = c("ITT RR", "ITT RR 95% CI")
)
SR_EM <- list(
  pp = c("PP joint RD statistic", "PP joint RD df", "PP joint RD p"),
  itt = c("ITT joint RD statistic", "ITT joint RD df", "ITT joint RD p")
)

test_that("(1) the thin level reads NE in its PP and ITT ratio and interval cells", {
  .hl_skip()
  fx <- .hl_fixture()
  expect_null(fx$export_error)
  r <- .sr_rows(fx$xlsx, "ETT00001")
  expect_identical(sort(r$Level), c("all", "big", "thin"))
  expect_identical(
    .sr_cell(r, "thin", "PP horizon status"),
    "below minimum-events rule: both arms, weeks 0-52"
  )
  expect_identical(
    .sr_cell(r, "all", "PP joint RD status"),
    "below minimum-events rule: subgroup level thin"
  )
  for (est in names(SR_RATIO)) {
    for (col in SR_RATIO[[est]]) {
      expect_identical(.sr_cell(r, "thin", col), "NE", info = col)
    }
  }
})

test_that("(2) the passing level and the ratio cells of the \"all\" row hold numbers", {
  .hl_skip()
  fx <- .hl_fixture()
  r <- .sr_rows(fx$xlsx, "ETT00001")
  for (lv in c("big", "all")) {
    for (est in names(SR_RATIO)) {
      cols <- SR_RATIO[[est]]
      expect_true(.sr_num(.sr_cell(r, lv, cols[1L])), info = paste(lv, est))
      expect_true(.sr_ci(.sr_cell(r, lv, cols[2L])), info = paste(lv, est))
    }
  }
})

test_that("(3) the \"all\" row reads NE in every interaction-test cell when a level fails", {
  .hl_skip()
  fx <- .hl_fixture()
  r <- .sr_rows(fx$xlsx, "ETT00001")
  for (est in names(SR_EM)) {
    for (col in SR_EM[[est]]) {
      expect_identical(.sr_cell(r, "all", col), "NE", info = col)
    }
  }
})

test_that("(4) a passing level can still lack an interval and a joint test", {
  .hl_skip()
  fx <- .hl_fixture()
  r <- .sr_rows(fx$xlsx, "ETT00006")
  expect_identical(sort(r$Level), c("all", "big", "thin"))
  expect_identical(.sr_cell(r, "thin", "PP horizon status"), "all windows pass")
  expect_identical(
    .sr_cell(r, "all", "PP joint RD status"),
    "too few replicates with a difference"
  )
  for (lv in c("all", "big", "thin")) {
    for (est in names(SR_RATIO)) {
      cols <- SR_RATIO[[est]]
      expect_true(.sr_num(.sr_cell(r, lv, cols[1L])), info = paste(lv, est))
      if (lv == "thin") {
        expect_identical(.sr_cell(r, lv, cols[2L]), "no CI", info = est)
      } else {
        expect_true(.sr_ci(.sr_cell(r, lv, cols[2L])), info = paste(lv, est))
      }
    }
  }
  # The test has no estimate in this panel. Its cells are empty.
  # Only the minimum-events rule puts NE in these cells.
  for (est in names(SR_EM)) {
    for (col in SR_EM[[est]]) {
      expect_true(is.na(.sr_cell(r, "all", col)), info = col)
    }
  }
})

test_that("(5) a part-year ETT and an exempt enrollment follow their own per-level status", {
  .hl_skip()
  fx <- .hl_fixture()
  # ETT00002 takes the failing level "thin" of its source ETT00001.
  r <- .sr_rows(fx$xlsx, "ETT00002")
  for (est in names(SR_RATIO)) {
    for (col in SR_RATIO[[est]]) {
      expect_identical(.sr_cell(r, "thin", col), "NE", info = col)
    }
    expect_true(.sr_num(.sr_cell(r, "big", SR_RATIO[[est]][1L])), info = est)
    for (col in SR_EM[[est]]) {
      expect_identical(.sr_cell(r, "all", col), "NE", info = col)
    }
  }
  # ETT00005 is exempt: its failing level "thin" is reported.
  r <- .sr_rows(fx$xlsx, "ETT00005")
  expect_equal(
    as.numeric(.sr_cell(r, "thin", "PP RD difference per 10,000")),
    -2100
  )
  expect_identical(
    .sr_cell(r, "thin", "PP horizon status"),
    "exempt from minimum-events rule"
  )
  for (est in names(SR_RATIO)) {
    expect_true(.sr_num(.sr_cell(r, "thin", SR_RATIO[[est]][1L])), info = est)
    for (col in SR_EM[[est]]) {
      expect_true(.sr_num(.sr_cell(r, "all", col)), info = col)
    }
  }
})
