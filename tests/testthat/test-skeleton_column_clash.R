# An add function MUST NOT overwrite a skeleton column. Each one stops, before
# it changes anything, when a name in `codes` is already a skeleton column
# (#75). add_annual() overwrites on purpose and is not here.

.clash_skeleton <- function() {
  sk <- swereg::create_skeleton(1:3, 2021, "2021-52")
  sk[, old := FALSE]
  return(sk)
}

test_that("the add functions stop on a code name that is a skeleton column (#75)", {
  dx <- data.table::data.table(
    lopnr = 1:3,
    indatum = as.Date(rep("2021-03-01", 3)),
    hdia = rep("F320", 3),
    op1 = rep("HAC10", 3),
    icdo10 = rep("C509", 3)
  )
  cods <- data.table::data.table(
    lopnr = 1:3,
    dodsdat = as.Date(rep("2021-03-01", 3)),
    ulorsak = rep("I219", 3)
  )
  rx <- data.table::data.table(
    lopnr = 1:3,
    edatum = as.Date(rep("2021-03-01", 3)),
    atc = rep("C10AA01", 3),
    fddd = rep(30, 3)
  )
  onetime <- data.table::data.table(lopnr = 1:3, old = TRUE, new = TRUE)
  calls <- list(
    add_onetime = function(x) swereg::add_onetime(x, onetime, "lopnr"),
    add_diagnoses = function(x) {
      swereg::add_diagnoses(x, dx, "lopnr", codes = list(old = "F32", new = "F32"))
    },
    add_operations = function(x) {
      swereg::add_operations(x, dx, "lopnr", codes = list(old = "HAC10", new = "HAC10"))
    },
    add_cods = function(x) {
      swereg::add_cods(x, cods, "lopnr", codes = list(old = "I21", new = "I21"))
    },
    add_cancer_without_morphology = function(x) {
      swereg::add_cancer_without_morphology(
        x,
        dx,
        "lopnr",
        codes = list(old = "C50", new = "C50")
      )
    },
    add_rx = function(x) {
      swereg::add_rx(
        x,
        rx,
        "lopnr",
        codes = list(old = "C10A", new = "C10A"),
        source = "atc"
      )
    }
  )
  for (nm in names(calls)) {
    sk <- .clash_skeleton()
    before <- data.table::copy(sk)
    expect_error(calls[[nm]](sk), "already skeleton columns: old", info = nm)
    expect_identical(sk, before, info = nm)
  }
})
