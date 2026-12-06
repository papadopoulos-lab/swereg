test_that("add_quality_registry() stops on a code that is already a skeleton column (#75)", {
  sk <- data.table::data.table(
    id = 1L,
    isoyear = 2020L,
    isoyearweek = c("2020-01", "2020-02"),
    is_isoyear = FALSE,
    qr_a = c(FALSE, TRUE)
  )
  d <- data.table::data.table(
    lopnr = 1L,
    indatum = as.Date("2020-01-01"),
    x = 1
  )
  before <- data.table::copy(sk)
  expect_error(
    add_quality_registry(
      sk,
      d,
      id_name = "lopnr",
      date_col = "indatum",
      codes = list(qr_a = quote(x == 1), qr_b = quote(x == 2))
    ),
    "already skeleton columns: qr_a"
  )
  # Nothing is changed before the stop.
  expect_identical(sk, before)
  expect_identical(names(d), c("lopnr", "indatum", "x"))
})
