# TTEEnrollment$new(): the constructor, and the two checks it runs before it
# stores the data. The class itself is in r6_tteenrollment.R.

#' @include r6_tteenrollment.R
#' @description Create a new TTEEnrollment object.
#' @param data A data.table containing the trial data. A copy is made
#'   automatically to avoid modifying the caller's data.
#' @param design A [TTEDesign] object specifying column mappings.
#' @param data_level Character or NULL. If NULL (default), auto-detects based on
#'   which identifier column exists in data. "person_week" for pre-panel data
#'   (requires person_id_var), "trial" for post-panel data (requires id_var).
#' @param steps_completed Character vector of completed workflow steps.
#' @param active_outcome Character or NULL, the current outcome for IPCW-PP analysis.
#' @param weight_cols Character vector of weight column names created.
#' @param ratio Numeric or NULL. If provided, automatically enrolls participants
#'   (sampling comparison group and creating trial panels). Only valid for
#'   person_week data. The Baseline treatment section of TTEEnrollment
#'   states the rule that decides the arm of each candidate person-trial.
#' @param seed Integer or NULL. Random seed for enrollment reproducibility.
#' @param extra_cols Character vector or NULL. Extra columns to include in
#'   trial panels during enrollment.
#' @param enrolled_ids data.table or NULL. Pre-drawn enrollment IDs from
#'   the two-pass pipeline. When provided, enrollment skips the comparator
#'   draw and uses these IDs directly. It MUST carry the trial of each
#'   person-trial in `enrollment_period_id`.
#' @param own_data Logical. If TRUE, takes ownership of the data.table
#'   without copying it. Use only when the caller will not reuse the data.
TTEEnrollment$set(
  "public",
  "initialize",
  function(
    data,
    design,
    data_level = NULL,
    steps_completed = character(),
    active_outcome = NULL,
    weight_cols = character(),
    ratio = NULL,
    seed = NULL,
    extra_cols = NULL,
    enrolled_ids = NULL,
    own_data = FALSE
  ) {
    # Copy input data to avoid modifying the caller's data.table
    if (!data.table::is.data.table(data)) {
      data <- data.table::as.data.table(data)
    } else if (!own_data) {
      data <- data.table::copy(data)
    }

    # Auto-detect data_level if not specified
    if (is.null(data_level)) {
      data_level <- .tte_enrollment_detect_level(data, design)
    }
    .tte_enrollment_check_init(data, design, data_level, active_outcome)

    self$data <- data
    self$design <- design
    self$data_level <- data_level
    self$steps_completed <- steps_completed
    self$active_outcome <- active_outcome
    self$weight_cols <- weight_cols

    private$.schema_version <- .TTE_ENROLLMENT_SCHEMA_VERSION

    if (!is.null(ratio) || !is.null(enrolled_ids)) {
      return(private$enroll(
        ratio = ratio,
        seed = seed,
        extra_cols = extra_cols,
        enrolled_ids = enrolled_ids
      ))
    }
  }
)

# The data level of `data`, read from the identifier columns it holds. A
# table with both identifiers is trial level. It stops when the table holds
# neither identifier.
.tte_enrollment_detect_level <- function(data, design) {
  has_id_var <- design$id_var %in% names(data)
  has_person_id <- !is.null(design$person_id_var) &&
    design$person_id_var %in% names(data)

  if (has_id_var && !has_person_id) {
    return("trial")
  } else if (has_person_id && !has_id_var) {
    return("person_week")
  } else if (has_id_var && has_person_id) {
    return("trial")
  } else {
    stop(
      "Cannot auto-detect data_level. Data must have either:\n",
      "  - person_id_var ('",
      design$person_id_var,
      "') for person_week data, or\n",
      "  - id_var ('",
      design$id_var,
      "') for trial data",
      call. = FALSE
    )
  }
}

# The input checks of TTEEnrollment$new(). They stop on a data level that
# is not "person_week" or "trial", on a missing identifier column or
# treatment column, and on an active outcome the design does not declare.
.tte_enrollment_check_init <- function(data, design, data_level, active_outcome) {
  if (!data_level %in% c("person_week", "trial")) {
    stop("data_level must be 'person_week' or 'trial'", call. = FALSE)
  }
  if (data_level == "person_week") {
    if (is.null(design$person_id_var)) {
      stop(
        "person_week data requires person_id_var in design",
        call. = FALSE
      )
    }
    if (!design$person_id_var %in% names(data)) {
      stop(
        paste(
          "person_week data requires person_id_var column:",
          design$person_id_var
        ),
        call. = FALSE
      )
    }
  } else {
    if (!design$id_var %in% names(data)) {
      stop(
        paste(
          "trial data requires id_var column:",
          design$id_var
        ),
        call. = FALSE
      )
    }
  }
  if (!design$treatment_var %in% names(data)) {
    stop(
      paste("Missing required column:", design$treatment_var),
      call. = FALSE
    )
  }
  if (
    !is.null(active_outcome) &&
      !active_outcome %in% design$outcome_vars
  ) {
    stop("active_outcome must be one of design$outcome_vars", call. = FALSE)
  }

  return(invisible(NULL))
}
