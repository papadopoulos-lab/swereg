#' Validate study text and reporting choices against the normalised design
#'
#' The reader accepts a design without study text. Reporting and the primary
#' result form one decision. Registration answers can arrive separately.
#' Set `final = TRUE` for study documents. Each registration answer MUST
#' be text. Contributors, subjects and tags MAY each have multiple entries.
#' `osf_form: false` drops the answers that only the OSF form has.
#' @noRd
.tte_validate_study <- function(spec, final = FALSE) {
  study <- spec[["study"]]
  limits <- c(background = 150L, research_question = 50L)
  if (final) {
    .tte_study_text(study[["title"]], "study.title")
    .tte_study_text(
      study$implementation[["version"]],
      "study.implementation.version"
    )
  }
  for (key in names(limits)) {
    if (!final && !key %in% names(study)) {
      next
    }
    .tte_study_prose(study[[key]], paste0("study.", key), limits[[key]])
  }
  if (final || "registration" %in% names(study)) {
    .tte_study_registration(study[["registration"]], final)
  }
  if (final || any(c("reporting", "primary_result") %in% names(study))) {
    .tte_study_reporting(spec)
  }
  return(invisible(TRUE))
}

# The answers under study$registration that no other document prints.
.TTE_OSF_ONLY <- c(
  "license",
  "prior_access",
  "prior_decisions",
  "subjects",
  "tags"
)

.tte_study_registration <- function(registration, final) {
  .tte_study_mapping(registration, "study.registration")
  form <- registration[["osf_form"]]
  if (!is.null(form) && !isTRUE(form) && !isFALSE(form)) {
    stop("study.registration.osf_form MUST be true or false.", call. = FALSE)
  }
  keys <- if (final) {
    setdiff(
      .TTE_SPEC_SCHEMA[["$/study/registration"]]$consumed,
      if (isFALSE(form)) .TTE_OSF_ONLY
    )
  } else {
    names(registration)
  }
  for (key in setdiff(keys, "osf_form")) {
    .tte_study_text(
      registration[[key]],
      paste0("study.registration.", key),
      multiple = key %in% c("contributors", "subjects", "tags")
    )
  }
  return(invisible(TRUE))
}

.tte_study_mapping <- function(x, field) {
  if (
    !is.list(x) || !length(x) || is.null(names(x)) || anyDuplicated(names(x))
  ) {
    stop(field, " MUST be a nonempty mapping with unique keys.", call. = FALSE)
  }
  return(invisible(TRUE))
}

.tte_study_strings <- function(x) {
  return(
    is.character(x) &&
      length(x) > 0L &&
      is.null(names(x)) &&
      !anyNA(x) &&
      all(nzchar(trimws(x, whitespace = "[\\h\\v]")))
  )
}

.tte_study_text <- function(x, field, multiple = FALSE) {
  if (!.tte_study_strings(x) || (!multiple && length(x) != 1L)) {
    stop(field, " MUST contain nonempty text.", call. = FALSE)
  }
  hidden <- paste0(
    "<[!/?[:alpha:]]|`|&(?:#[xX]?[[:xdigit:]]+|[a-zA-Z][a-zA-Z0-9]+);",
    "|\\\\[[:alpha:]]+|\\[[^]]*\\]\\s*[(\\[:{]|\\p{Cf}|(?![\\t\\r\\n])\\p{Cc}"
  )
  if (
    any(grepl(hidden, x, perl = TRUE)) ||
      !all(grepl("[\\p{L}\\p{N}]", x, perl = TRUE))
  ) {
    stop(field, " MUST contain visible text.", call. = FALSE)
  }
  return(invisible(TRUE))
}

.tte_study_prose <- function(x, field, limit) {
  .tte_study_text(x, field)
  # Pandoc excludes code, math, metadata and references from the count.
  markup <- paste0(
    "(?m)^\\h*(?:#|---|:::|%)|[*$\\\\^]|~~|~[^~]+~",
    "|(?<!\\w)_.+_(?!\\w)"
  )
  if (grepl(markup, x, perl = TRUE)) {
    stop(field, " MUST be plain text.", call. = FALSE)
  }
  # Indentation can start a code block. Escape punctuation so Pandoc reads
  # literal text, including a number at the start of a sentence.
  plain <- stringr::str_squish(x)
  path <- tempfile(fileext = ".md")
  on.exit(unlink(path))
  writeLines(gsub("([[:punct:]])", "\\\\\\1", plain, perl = TRUE), path)
  n <- org::words_per_file(path)[[1L]]
  if (n == 0L || n > limit) {
    stop(
      field,
      " MUST contain 1 to ",
      limit,
      " words. Found ",
      n,
      ".",
      call. = FALSE
    )
  }
  return(invisible(TRUE))
}

.tte_study_outcome_id <- function(o) {
  id <- o$implementation[["variable_combined"]]
  if (!.tte_study_strings(id) || length(id) != 1L) {
    stop(
      "outcomes.implementation.variable_combined MUST identify one outcome.",
      call. = FALSE
    )
  }
  return(id)
}

.tte_study_choice <- function(x, choices) {
  return(is.character(x) && length(x) == 1L && x %in% choices)
}

.tte_study_roles <- function(comparisons, ids) {
  .tte_study_mapping(comparisons, "study.reporting.comparisons")
  roles <- c("main", "sensitivity", "negative_control")
  if (
    anyDuplicated(ids) ||
      !setequal(names(comparisons), ids) ||
      !all(vapply(comparisons, .tte_study_choice, logical(1), choices = roles))
  ) {
    stop(
      "study.reporting.comparisons MUST assign a valid role to each enrollment ID.",
      call. = FALSE
    )
  }
  return(invisible(TRUE))
}

.tte_study_reporting <- function(spec) {
  reporting <- spec$study[["reporting"]]
  .tte_study_mapping(reporting, "study.reporting")
  ids <- vapply(
    spec$enrollments,
    function(e) return(as.character(e$id)),
    character(1)
  )
  vars <- vapply(spec$outcomes, .tte_study_outcome_id, character(1))
  if (anyDuplicated(vars)) {
    stop(
      "outcomes.implementation.variable_combined MUST be unique.",
      call. = FALSE
    )
  }
  # The documents name an outcome by its name alone.
  names <- vapply(spec$outcomes, function(o) return(as.character(o$name)), "")
  if (anyDuplicated(names)) {
    stop("outcomes.name MUST be unique.", call. = FALSE)
  }
  comparisons <- reporting[["comparisons"]]
  .tte_study_roles(comparisons, ids)
  outcomes <- reporting[["outcomes"]]
  if (
    !.tte_study_strings(outcomes) ||
      anyDuplicated(outcomes) ||
      !setequal(outcomes, vars)
  ) {
    stop(
      "study.reporting.outcomes MUST list each combined outcome variable once.",
      call. = FALSE
    )
  }
  entries <- if ("omissions" %in% names(reporting)) {
    reporting[["omissions"]]
  } else {
    list()
  }
  omitted <- .tte_study_omissions(entries, ids, vars)
  .tte_study_primary(spec, comparisons, vars, omitted)
  return(invisible(TRUE))
}

.tte_study_omissions <- function(entries, ids, vars) {
  field <- "study.reporting.omissions"
  if (!is.list(entries) || !is.null(names(entries))) {
    stop(field, " MUST be a sequence.", call. = FALSE)
  }
  allowed <- list(comparison = ids, outcome = vars)
  omitted <- list(comparison = character(), outcome = character())
  for (i in seq_along(entries)) {
    entry <- entries[[i]]
    path <- paste0(field, "[", i, "]")
    .tte_study_mapping(entry, path)
    type <- entry[["type"]]
    if (!.tte_study_choice(type, names(allowed))) {
      stop(path, ".type MUST be comparison or outcome.", call. = FALSE)
    }
    id <- entry[["id"]]
    if (
      !.tte_enrollment_id_ok(id) ||
        !id %in% allowed[[type]] ||
        id %in% omitted[[type]]
    ) {
      stop(
        path,
        ".id MUST identify one declared ",
        type,
        " once.",
        call. = FALSE
      )
    }
    .tte_study_text(entry[["reason"]], paste0(path, ".reason"))
    omitted[[type]] <- c(omitted[[type]], as.character(id))
  }
  return(omitted)
}

.tte_study_primary <- function(spec, comparisons, vars, omitted) {
  primary <- spec$study[["primary_result"]]
  .tte_study_mapping(primary, "study.primary_result")
  id <- primary[["enrollment"]]
  if (
    !.tte_enrollment_id_ok(id) ||
      !identical(comparisons[[as.character(id)]], "main") ||
      id %in% omitted$comparison
  ) {
    stop(
      "study.primary_result.enrollment MUST identify an included main comparison.",
      call. = FALSE
    )
  }
  outcome <- primary[["outcome"]]
  if (!.tte_study_choice(outcome, setdiff(vars, omitted$outcome))) {
    stop(
      "study.primary_result.outcome MUST identify an included outcome.",
      call. = FALSE
    )
  }
  estimand <- primary[["estimand"]]
  if (!.tte_study_choice(estimand, c("pp", "itt"))) {
    stop("study.primary_result.estimand MUST be pp or itt.", call. = FALSE)
  }
  .tte_ccw_check_primary(spec, id, estimand)
  .tte_study_horizon(spec, id, primary[["weeks"]])
  return(invisible(TRUE))
}

.tte_study_horizon <- function(spec, id, weeks) {
  assigned <- function(f) {
    return(
      .tte_follow_up_applies(f, id) &&
        .tte_is_whole_positive_weeks(f$weeks) &&
        f$weeks == weeks
    )
  }
  if (
    !.tte_is_whole_positive_weeks(weeks) ||
      sum(vapply(spec$follow_up, assigned, logical(1))) != 1L
  ) {
    stop(
      "study.primary_result.weeks MUST identify one study horizon assigned to the enrollment.",
      call. = FALSE
    )
  }
  return(invisible(TRUE))
}
