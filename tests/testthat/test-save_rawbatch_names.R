# save_rawbatch() refuses a list whose elements are not all named, uniquely,
# with non-empty names. Before swereg#74 an unnamed list wrote batch files
# whose elements were all NULL and marked the group saved.

skip_if_not_installed("data.table")
skip_if_not_installed("withr")

names_study <- function(dir) {
  st <- RegistryStudy$new(
    data_rawbatch_dir = dir,
    group_names = "lmed",
    batch_size = 5L,
    seed = 1L
  )
  st$set_ids(1:20)
  return(st)
}

names_tables <- function(st) {
  a <- data.table::data.table(.id_ = 1:20, x = 1:20)
  b <- data.table::data.table(.id_ = 1:20, y = 21:40)
  data.table::setnames(a, ".id_", st$id_col)
  data.table::setnames(b, ".id_", st$id_col)
  return(list(a = a, b = b))
}

expect_names_refused <- function(st, dir, data) {
  expect_error(
    st$save_rawbatch("lmed", data),
    "save_rawbatch\\(\\): the list of group 'lmed'"
  )
  expect_length(list.files(dir, pattern = "_rawbatch_lmed\\.qs2$"), 0L)
  expect_false("lmed" %in% st$groups_saved)
}

test_that("save_rawbatch refuses an unnamed list", {
  d <- withr::local_tempdir()
  st <- names_study(d)
  tb <- names_tables(st)
  expect_names_refused(st, d, list(tb$a, tb$b))
})

test_that("save_rawbatch refuses a list with an empty name", {
  d <- withr::local_tempdir()
  st <- names_study(d)
  tb <- names_tables(st)
  expect_names_refused(st, d, list(a = tb$a, tb$b))
})

test_that("save_rawbatch refuses a list with a duplicate name", {
  d <- withr::local_tempdir()
  st <- names_study(d)
  tb <- names_tables(st)
  expect_names_refused(st, d, list(a = tb$a, a = tb$b))
})

test_that("save_rawbatch writes every element of a named list", {
  d <- withr::local_tempdir()
  st <- names_study(d)
  tb <- names_tables(st)
  expect_no_error(st$save_rawbatch("lmed", list(a = tb$a, b = tb$b)))
  files <- sort(list.files(
    d,
    pattern = "_rawbatch_lmed\\.qs2$",
    full.names = TRUE
  ))
  expect_length(files, 4L)
  for (bi in seq_along(files)) {
    got <- qs2::qs_read(files[[bi]])
    expect_setequal(names(got), c("a", "b"))
    expect_false(is.null(got$a))
    expect_false(is.null(got$b))
    expect_setequal(got$a[[st$id_col]], st$batch_id_list[[bi]])
    expect_setequal(got$b[[st$id_col]], st$batch_id_list[[bi]])
    expect_identical(nrow(got$a), length(st$batch_id_list[[bi]]))
    expect_identical(nrow(got$b), length(st$batch_id_list[[bi]]))
  }
})

test_that("save_rawbatch refuses a list with an NA name", {
  d <- withr::local_tempdir()
  st <- names_study(d)
  tb <- names_tables(st)
  expect_names_refused(st, d, stats::setNames(list(tb$a, tb$b), c("a", NA)))
})
