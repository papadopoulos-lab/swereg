# How the documents name several comparisons, outcomes and withheld estimates.

#' Numbers as a list, where three or more in a row are a range
#'
#' @param x Numbers of comparisons.
#' @return Character(1), such as `"2 to 6, 8 and 9"`.
#' @noRd
.doc_number_set <- function(x) {
  x <- sort(unique(as.integer(x)))
  runs <- split(x, cumsum(c(1L, diff(x) != 1L)))
  return(.osf_and(unlist(lapply(runs, function(r) {
    if (length(r) < 3L) {
      return(as.character(r))
    }
    return(paste(r[1L], "to", r[length(r)]))
  }))))
}


#' Some comparisons of a study in the fewest words
#'
#' @param numbers The numbers of the comparisons.
#' @param all The numbers of every comparison that the document has.
#' @return Character(1): `"all comparisons"`, `"all comparisons except 9 and 27"`
#'   or `"comparisons 2 to 8"`.
#' @noRd
.doc_shortest_set <- function(numbers, all) {
  rest <- setdiff(all, numbers)
  if (!length(rest)) {
    return("all comparisons")
  }
  named <- paste(
    if (length(unique(numbers)) == 1L) "comparison" else "comparisons",
    .doc_number_set(numbers)
  )
  except <- paste("all comparisons except", .doc_number_set(rest))
  words <- lengths(strsplit(c(named, except), " ", fixed = TRUE))
  return(if (words[2L] < words[1L]) except else named)
}


# A sentence names up to this number of comparisons with their arms.
.DOC_NAMED_COMPARISONS <- 5L

#' Comparisons in a sentence
#'
#' @param ctx The context of `.osf_doc_ctx()`.
#' @param ids Character vector, the enrollment ids.
#' @param where Where the document lists the comparisons.
#' @return Character vector. Up to five comparisons have one label each, such
#'   as `"comparison 2 (A versus B)"`. More give one element with their numbers.
#' @noRd
.doc_name_comparisons <- function(ctx, ids, where = "listed above") {
  # A comparison that the report omits can still decide a rule.
  ctx <- ctx$spec$document_all %||% ctx
  if (length(ids) <= .DOC_NAMED_COMPARISONS) {
    return(vapply(
      ids,
      function(id) return(.osf_comparison_label(ctx, id)),
      "",
      USE.NAMES = FALSE
    ))
  }
  numbers <- .doc_number_set(unlist(ctx$comparison[ids]))
  return(paste0("comparisons ", numbers, " (", where, ")"))
}

# The OSF form is a set of separate fields, so a sentence names the field.
.OSF_COMPARISON_LIST <- "listed under 'Measured variables/Exposures'"


#' Lines about estimates, grouped by comparison and then by outcome
#'
#' @param comparison,outcome,text Character vectors of one length.
#' @return Character vector of Markdown, one element per comparison.
#' @noRd
.doc_nested <- function(comparison, outcome, text) {
  return(vapply(
    unique(comparison),
    function(k) {
      own <- comparison == k
      items <- vapply(
        unique(outcome[own]),
        function(o) {
          said <- paste(text[own & outcome == o], collapse = " ")
          return(paste0("  - ", o, ": ", said))
        },
        ""
      )
      return(paste(c(paste0("- ", k, ":"), items), collapse = "\n"))
    },
    "",
    USE.NAMES = FALSE
  ))
}


#' Remove the codes in parentheses from the name of an outcome
#'
#' The generated documents give the codes of an outcome from the code registry.
#' Only parentheses that hold nothing but codes go.
#'
#' @param name Character(1).
#' @return A list: `name`, `system`, such as `"ICD-10"`, or `""`, and `codes`,
#'   the text that was removed.
#' @noRd
.doc_split_codes <- function(name) {
  code <- "!?\\^?[A-Z]{1,3}[0-9][0-9A-Z.]*"
  pattern <- paste0(
    "\\s*\\(((?:ICD(?:-?[0-9]+)?(?:-SE)?|ATC|KV\u00c5|NOMESCO)?)",
    "(?:\\s*codes?)?:?\\s*",
    code,
    "(?:\\s*(?:,|;|-|\u2013|\\bto\\b|\\band\\b)\\s*",
    code,
    ")*\\)"
  )
  hit <- regmatches(name, regexec(pattern, name, perl = TRUE))[[1L]]
  if (!length(hit) || !nzchar(sub(hit[1L], "", name, fixed = TRUE))) {
    return(list(name = name, system = "", codes = ""))
  }
  return(list(
    name = sub(hit[1L], "", name, fixed = TRUE),
    system = hit[2L],
    codes = gsub("ICD-?[0-9]+", "", hit[1L])
  ))
}


#' Whether each code in a name is a code of the registry
#'
#' "M1" in "Prostate cancer (M1)" is a stage of the disease, not a code.
#'
#' @param named,registry Character(1), text with codes.
#' @return Logical(1).
#' @noRd
.doc_same_codes <- function(named, registry) {
  read <- function(x) {
    x <- gsub(".", "", x, fixed = TRUE)
    return(regmatches(x, gregexpr("[A-Z]{1,3}[0-9][0-9A-Z]*", x))[[1L]])
  }
  return(all(read(named) %in% read(registry)))
}


#' The name of each outcome in the documents
#'
#' An outcome keeps the codes in its name when the registry has none or others,
#' or when two outcomes would share a name.
#'
#' @param outcomes The outcomes of a spec.
#' @param codes The map of `.osf_code_map()`, or `NULL`.
#' @return `outcomes`, with the new `name` and with `document_system`.
#' @noRd
.doc_name_outcomes <- function(outcomes, codes) {
  split <- lapply(outcomes, function(o) {
    return(.doc_split_codes(as.character(o$name)))
  })
  names <- vapply(split, function(s) return(s$name), "")
  for (i in seq_along(outcomes)) {
    found <- .doc_outcome_codes(outcomes[[i]], codes)
    known <- !is.null(found) && .doc_same_codes(split[[i]]$codes, found)
    if (known && sum(names == names[i]) == 1L) {
      outcomes[[i]]$name <- names[i]
      outcomes[[i]]$document_system <- split[[i]]$system
    }
  }
  return(outcomes)
}


#' The comparisons that people with earlier use can enter
#'
#' A comparison with any washout is left out. The criteria above the sentence
#' name each washout.
#' @noRd
.osf_no_washout <- function(ctx) {
  none <- vapply(
    ctx$spec$enrollments,
    function(e) return(length(.tte_washouts(ctx$spec, e)) == 0L),
    logical(1)
  )
  if (!any(none)) {
    return("")
  }
  labels <- .doc_name_comparisons(
    ctx,
    vapply(
      ctx$spec$enrollments[none],
      function(e) return(as.character(e$id)),
      ""
    ),
    .OSF_COMPARISON_LIST
  )
  if (sum(none) > .DOC_NAMED_COMPARISONS) {
    return(.doc_paragraph(
      "osf_no_washouts",
      scope = sub("^comparisons", "Comparisons", labels),
      persons = ctx$many
    ))
  }
  return(paste(
    vapply(
      labels,
      function(label) {
        return(.doc_paragraph(
          "osf_no_washout",
          scope = sub("^comparison", "Comparison", label),
          persons = ctx$many
        ))
      },
      ""
    ),
    collapse = " "
  ))
}


# "in ISO years 2018 to 2020", or "in ISO year 2018". With `from`, "from ISO year
# 2018 to ISO year 2020".
.osf_isoyears <- function(years, from = NULL) {
  years <- unlist(years)
  if (years[1L] == years[2L]) {
    return(paste("in ISO year", years[1L]))
  }
  if (!is.null(from)) {
    return(paste0(from, years[1L], " to ISO year ", years[2L]))
  }
  return(paste("in ISO years", years[1L], "to", years[2L]))
}


#' A tolerance as "0 weeks", "1 week" or "4 consecutive weeks"
#' @noRd
.osf_tolerance_weeks <- function(weeks) {
  return(paste(
    weeks,
    if (weeks == 0) {
      "weeks"
    } else if (weeks == 1) {
      "week"
    } else {
      "consecutive weeks"
    }
  ))
}
