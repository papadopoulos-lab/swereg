# The specification supplies the criteria and the plan supplies the adjustment set.
.sap_matrix <- function(x) {
  criteria <- lapply(x$spec$enrollments, function(e) {
    ctx <- x$ctx
    ctx$spec$enrollments <- list(e)
    k <- .osf_criteria_grouped(ctx)
    return(c(
      paste("Include", .doc_escape(k$inclusion$common), recycle0 = TRUE),
      paste("Exclude", .doc_escape(k$exclusion$common), recycle0 = TRUE),
      paste("Exclude", x$rare$excluded, recycle0 = TRUE),
      paste("Adjust for", x$rare$confounders, recycle0 = TRUE)
    ))
  })
  terms <- unique(unlist(criteria))
  rows <- vapply(
    terms,
    function(term) {
      used <- vapply(
        criteria,
        function(items) return(term %in% items),
        logical(1)
      )
      return(.doc_table_row(c(term, ifelse(used, "Yes", "No"))))
    },
    ""
  )
  return(.results_table(
    c("Criterion", paste("Comparison", x$ctx$comparison)),
    rows
  ))
}

.doc_data_table <- function(d) {
  rows <- vapply(
    seq_len(nrow(d)),
    function(i) {
      cells <- unlist(d[i, ], use.names = FALSE)
      cells[is.na(cells)] <- "-"
      return(.doc_table_row(.doc_escape(.osf_one_line(cells))))
    },
    ""
  )
  return(.results_table(names(d), rows))
}

# Keep the definition and method in separate cells. Each use names all
# comparisons with the same role, window and derived variable.
.sap_variables <- function(plan, x) {
  uses <- .doc_variables(plan)
  ids <- x$ctx$comparison
  outcomes <- vapply(x$spec$outcomes, .tte_study_outcome_id, "")
  result <- ifelse(is.na(uses$derived), uses$variable, uses$derived)
  uses$role[
    uses$role == "confounder" & result %in% x$rare$excluded_vars
  ] <- "exclusion"
  uses$role[uses$role == "washout"] <- "prior use criterion"
  keep <- uses$role != "outcome" | result %in% outcomes
  d <- uses[keep & uses$enrollment_id %in% names(ids), ]
  fields <- lapply(unique(d$variable), function(id) {
    g <- d[d$variable == id, ]
    first <- g[1L, ]
    field <- c(
      "Identifier",
      "Source",
      "Definition",
      if (is.na(first$method)) "Codes" else "Method"
    )
    value <- c(
      id,
      first$source,
      first$definition,
      if (is.na(first$method)) first$codes else first$method
    )
    key <- paste(g$role, g$window, g$derived, sep = "\r")
    for (k in unique(key)) {
      i <- match(k, key)
      w <- g$window[i]
      window <- if (!is.na(w)) {
        if (startsWith(w, "lifetime")) {
          .osf_window(list(window = w))
        } else {
          .osf_window_weeks(w)
        }
      }
      role <- gsub("_", " ", g$role[i], fixed = TRUE)
      details <- c(role, window, if (!is.na(g$derived[i])) g$derived[i])
      numbers <- unique(ids[g$enrollment_id[key == k]])
      field <- c(
        field,
        paste(
          if (length(numbers) == 1L) {
            "Use in comparison"
          } else {
            "Use in comparisons"
          },
          toString(numbers)
        )
      )
      value <- c(value, toString(details))
    }
    keep <- !is.na(value)
    label <- c(first$label, rep("-", sum(keep) - 1L))
    return(data.frame(
      Variable = label,
      Field = field[keep],
      Value = value[keep]
    ))
  })
  return(.doc_data_table(do.call(rbind, fields)))
}

.sap_exposure <- function(e) {
  if (is.null(e)) {
    return("")
  }
  tab <- as.data.frame(e$tables$categories)
  names(tab) <- sub("^level_(.+)$", "Approach \\1 (level_\\1)", names(tab))
  names(tab)[match(
    c("category", "meaning", "products", "periods"),
    names(tab)
  )] <- c("Category", "Meaning", "Products", "Periods")
  return(paste(
    c(.doc_escape(e$methods_text), .doc_data_table(tab)),
    collapse = "\n\n"
  ))
}

.doc_captions <- c(
  Component = "Target trial and emulation",
  Variable = "Study variables",
  Criterion = "Eligibility and confounders",
  Category = "Exposure categories",
  Step = "Flow by comparison",
  Arm = "Enrollment by arm",
  Persons = "Eligibility counts",
  Number = "Time terms",
  Characteristic = "Baseline characteristics with truncated treatment weights",
  Outcome = "Risk contrasts with truncated weights",
  Sensitivity = "Risk contrasts with untruncated weights",
  Subgroup = "Risk contrasts within subgroups"
)

.doc_title <- function(name, title = NULL) {
  heading <- switch(
    name,
    sap = .sap_title,
    methods = .methods_words[["title"]],
    results = .results_words[["title"]]
  )
  return(paste0(
    heading,
    if (!is.null(title)) paste0(": ", .doc_escape(.osf_one_line(title)))
  ))
}

.doc_table_caption <- function(key, number) {
  return(paste0(.doc_words[["table"]], number, ". ", .doc_captions[key], "."))
}

.doc_caption <- function(header, section, number) {
  key <- sub(" .*", "", header[1L])
  if (key == "Comparison") {
    key <- switch(header[2L], Arm = "Arm", Step = "Step", "Persons")
  }
  if (key == "Outcome") {
    if ("Subgroup" %in% header) {
      key <- "Subgroup"
    }
    if (startsWith(section, "## Sensitivity")) key <- "Sensitivity"
  }
  return(.doc_table_caption(key, number))
}

# writeit returns pipe tables outside knitr. Pandoc converts those same cells to Word.
.doc_layout <- function(blocks) {
  lines <- strsplit(paste(blocks, collapse = "\n"), "\n", fixed = TRUE)[[1L]]
  heads <- grep("^## ", lines)
  at <- grep("^\\|(\\s*:?-{3,}:?\\s*\\|)+\\s*$", lines)
  for (i in rev(seq_along(at))) {
    start <- at[i] - 1L
    last <- at[i]
    while (last < length(lines) && startsWith(lines[last + 1L], "|")) {
      last <- last + 1L
    }
    header <- .doc_table_cells(lines[start])
    section <- lines[max(heads[heads < start])]
    caption <- .doc_caption(header, section, i)
    cells <- do.call(
      rbind,
      lapply(lines[seq.int(at[i] + 1L, last)], .doc_table_cells)
    )
    if (identical(header[1:2], c("Comparison", "Step"))) {
      header[1L] <- "No."
    }
    colnames(cells) <- header
    table <- as.character(writeit::word_table(
      as.data.frame(cells, check.names = FALSE),
      caption = caption
    ))
    lines <- append(lines[-seq.int(start, last)], table, after = start - 1L)
  }
  heads <- grep("^## ", lines)
  lines[heads] <- paste(
    "##",
    paste0(seq_along(heads), "."),
    substring(lines[heads], 4L)
  )
  return(lines)
}
