# Read once per package load. Reading during installation would bind the
# paragraphs to the version of swereg that is already installed.
.doc_paragraphs <- local({
  paragraphs <- NULL
  function() {
    if (is.null(paragraphs)) {
      path <- system.file(
        "templates",
        "paragraphs.md",
        package = "swereg",
        mustWork = TRUE
      )
      lines <- readLines(path, encoding = "UTF-8")
      header <- "^<!-- paragraph ([a-z_]+) -->$"
      at <- grep(header, lines)
      ids <- sub(header, "\\1", lines[at])
      if (anyDuplicated(ids)) {
        stop("Duplicate paragraph: ", ids[anyDuplicated(ids)], call. = FALSE)
      }
      blocks <- split(lines, cumsum(seq_along(lines) %in% at))
      paragraphs <<- stats::setNames(
        vapply(
          blocks,
          function(x) {
            return(trimws(paste(x[-1L], collapse = "\n")))
          },
          character(1)
        ),
        ids
      )
    }
    return(paragraphs)
  }
})

# Expand before .doc_fill() or the article's removal of HTML comments.
.doc_expand <- function(text, tense, ...) {
  matches <- gregexpr("<!-- use [a-z_]+ -->", text)
  uses <- regmatches(text, matches)[[1L]]
  names <- sub("<!-- use ([a-z_]+) -->", "\\1", uses)
  regmatches(text, matches) <- list(vapply(
    names,
    .doc_paragraph,
    character(1),
    tense = tense,
    ...
  ))
  if (grepl("<!--\\s*use\\b", text)) {
    stop("Unresolved paragraph in template.", call. = FALSE)
  }
  return(text)
}

# The study documents keep their marks for .doc_fill(). The short texts in
# plain text and the articles supply their own values here.
.doc_paragraph <- function(name, tense = c("present", "past", "both"), ...) {
  tense <- match.arg(tense)
  paragraphs <- .doc_paragraphs()
  if (!name %in% names(paragraphs)) {
    stop("Unknown paragraph: ", name, call. = FALSE)
  }
  text <- paragraphs[[name]]
  if (grepl("<!-- use", text, fixed = TRUE)) {
    text <- .doc_expand(text, tense)
  }
  choice <- switch(tense, past = "\\2", present = "\\1", both = "\\1 \\2")
  text <- gsub("\\{\\{([^{}|]+)\\|([^{}|]+)\\}\\}", choice, text)
  values <- list(...)
  if (length(values)) {
    pattern <- paste0("`\\[(", paste(names(values), collapse = "|"), ")\\]`")
    at <- gregexpr(pattern, text)
    keys <- sub("`\\[([a-z_]+)\\]`", "\\1", regmatches(text, at)[[1L]])
    regmatches(text, at) <- list(vapply(
      keys,
      function(key) {
        return(paste0(values[[key]], collapse = ""))
      },
      character(1)
    ))
  }
  return(text)
}
