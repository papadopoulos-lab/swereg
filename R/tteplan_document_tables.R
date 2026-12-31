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
  # An inclusion criterion of a later comparison stands with the others.
  kind <- sub(" .*", "", terms)
  terms <- terms[order(match(kind, c("Include", "Exclude", "Adjust")))]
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

# One row holds one variable. Each use names the comparisons with the same
# role and window. A cell holds at most 30 words, so further uses of a variable
# go to a second row.
.sap_variables <- function(plan, x) {
  uses <- .doc_variables(plan)
  ids <- x$ctx$comparison
  outcomes <- vapply(x$spec$outcomes, .tte_study_outcome_id, "")
  result <- ifelse(is.na(uses$derived), uses$variable, uses$derived)
  uses$role[
    uses$role == "confounder" & result %in% x$rare$excluded_vars
  ] <- "exclusion"
  keep <- uses$role != "outcome" | result %in% outcomes
  d <- uses[keep & uses$enrollment_id %in% names(ids), ]
  rows <- lapply(unique(d$variable), function(id) {
    g <- d[d$variable == id, ]
    first <- g[1L, ]
    cells <- .sap_use_cells(.sap_uses(g, ids))
    derived <- unique(g$derived[!is.na(g$derived)])
    rest <- rep("-", length(cells) - 1L)
    return(data.frame(
      Variable = c(first$label, rep(first$label, length(rest))),
      Identifier = c(paste(c(id, derived), collapse = " and "), rest),
      Source = c(first$source, rest),
      Definition = c(first$definition, rest),
      Codes = c(if (is.na(first$method)) first$codes else first$method, rest),
      Use = cells
    ))
  })
  out <- do.call(rbind, rows)
  if (any(!is.na(d$method))) {
    names(out)[names(out) == "Codes"] <- "Codes or method"
  }
  return(.doc_data_table(out))
}

.SAP_ROLES <- c(
  treatment = "treatment",
  observation = "observation",
  death = "death",
  outcome = "outcome",
  inclusion = "inclusion criterion",
  exclusion = "exclusion criterion",
  washout = "criterion on prior use",
  additional_inclusion = "inclusion criterion",
  additional_exclusion = "exclusion criterion",
  confounder = "confounder",
  subgroup = "subgroup"
)

# The stored window of each use, as "at any time before baseline".
.doc_window_text <- function(window) {
  return(vapply(
    window,
    function(w) {
      if (is.na(w)) {
        return(NA_character_)
      }
      if (startsWith(w, "lifetime")) {
        return(.osf_window(list(window = w)))
      }
      return(.osf_window_weeks(w))
    },
    "",
    USE.NAMES = FALSE
  ))
}

# The uses of one variable: what it is, and the comparisons that use it so.
# `scope` is empty for a study with one comparison.
.sap_uses <- function(g, ids) {
  role <- .SAP_ROLES[g$role]
  window <- .doc_window_text(g$window)
  text <- paste0(role, ifelse(is.na(window), "", paste0(", ", window)))
  use <- unique(text)
  scope <- vapply(
    use,
    function(u) {
      if (length(ids) == 1L) {
        return("")
      }
      numbers <- unique(ids[g$enrollment_id[text == u]])
      scope <- .doc_shortest_set(numbers, ids)
      return(paste0(toupper(substr(scope, 1L, 1L)), substring(scope, 2L)))
    },
    "",
    USE.NAMES = FALSE
  )
  first <- match(scope, unique(scope))
  return(data.frame(scope = scope, use = use)[order(first), ])
}

# The uses as "All comparisons: outcome; confounder. Comparison 2: treatment",
# in as many cells of 30 words as they need.
.sap_use_cells <- function(uses) {
  cells <- character(0)
  before <- NULL
  for (i in seq_len(nrow(uses))) {
    scope <- uses$scope[i]
    own <- paste0(scope, if (nzchar(scope)) ": ", uses$use[i])
    last <- length(cells)
    joined <- if (identical(scope, before)) {
      paste(cells[last], uses$use[i], sep = "; ")
    } else {
      paste(cells[last], own, sep = ". ")
    }
    if (last > 0L && lengths(strsplit(joined, "\\s+")) <= 30L) {
      cells[last] <- joined
    } else {
      cells <- c(cells, own)
    }
    before <- scope
  }
  return(cells)
}

# The section on the exposure keeps the text and names the appendix, which
# holds the long table of products.
.sap_exposure <- function(e) {
  if (is.null(e)) {
    return("")
  }
  return(paste(
    c(.doc_escape(e$methods_text), .doc_words[["appendix"]]),
    collapse = "\n\n"
  ))
}

.sap_appendix <- function(e) {
  if (is.null(e)) {
    return(NULL)
  }
  tab <- as.data.frame(e$tables$categories)
  names(tab) <- sub("^level_(.+)$", "Approach \\1 (level_\\1)", names(tab))
  names(tab)[match(
    c("category", "meaning", "products", "periods"),
    names(tab)
  )] <- c("Category", "Meaning", "Products", "Periods")
  return(c(.SAP_APPENDIX, .doc_data_table(tab)))
}

.SAP_APPENDIX <- "## Appendix. Products by category"

.doc_captions <- c(
  Component = "Target trial and emulation",
  Variable = "Study variables",
  Criterion = "Eligibility and confounders",
  Category = "Exposure categories",
  Step = "Flow by comparison",
  Arm = "Enrollment by arm",
  Persons = "Eligibility counts",
  Settings = "Settings by comparison",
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
    key <- switch(
      header[2L],
      Arm = "Arm",
      Step = "Step",
      "Look-back for earlier use" = "Settings",
      "Persons"
    )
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
  heads <- grep("^## (?!Appendix)", lines, perl = TRUE)
  lines[heads] <- paste(
    "##",
    paste0(seq_along(heads), "."),
    substring(lines[heads], 4L)
  )
  return(lines)
}
