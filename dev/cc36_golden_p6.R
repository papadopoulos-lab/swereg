# Usage: Rscript dev/cc36_golden_p6.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 6 of swereg #36 splits .plan_export_figure() and
# .write_effect_modification() into helpers. This script compares the outputs
# of baseline commit 168b9a45 with the outputs of the current tree. Each tree
# runs the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process loads the baseline tree and runs the
# six test files of the phase list with trace() on both targets. The tracer
# serialises the arguments of every call at the moment of the call, because a
# TTEPlan is a reference object that a test can change later. Both drivers
# replay the same saved inputs, one entry per distinct input.
#   - .plan_export_figure(): the replay writes into a new directory, so a
#     file of the test run cannot satisfy a check of the replay.
#   - .write_effect_modification(): the replay writes into a new workbook.
#     The target adds its own sheet and touches no other sheet.
#
# The synthetic inputs. No listed test reaches the forest or the CONSORT
# branch of .plan_export_figure(), or the error branches. The driver builds
# them on .xp_plan() of helper-export_parity.R, and on the recorded survival
# plan, one fixture per branch. Each fixture is registered with the outcome it
# MUST have, "ok" or "error". The sheet writer gets the same treatment: a
# title, no title, a 90% level, no ETT, no subgroup, and a withheld estimand.
#
# The recorded content.
#   - .plan_export_figure(): the return value, every printed line, every
#     warning and message, and every file under the output directory by
#     relative path, with its size and its md5. For every ggplot2::ggsave()
#     call it also records the plot it was given: ggplot2::layer_data() of
#     every layer, the labels, the theme, the scales, the built panel, and
#     each sub-plot of a patchwork.
#   - .write_effect_modification(): the return value, every printed line,
#     every warning and message, and the saved workbook: every cell of every
#     sheet, read back with read.xlsx(colNames = FALSE, skipEmptyRows =
#     FALSE, skipEmptyCols = FALSE), the sheet names, the merged ranges, the
#     column widths, and every applied style reduced to its fields.
#
# The file records. Two runs of the baseline driver on 2026-12-02 gave the
# same bytes for every PNG file, so a PNG is recorded by its size and md5.
# The same two runs gave different bytes for every PDF file, with raw sizes
# that differ by up to 1 byte. cairo 1.18.0 writes the clock time into
# /CreationDate, and it compresses that value with the document catalog,
# pages and page dictionaries into one object stream. The compressed length
# of that stream, its /Length value, the cross-reference stream and the
# startxref offset then change with the clock. No same-length mask can keep
# the raw size of a compressed date, so a PDF item records:
#   - the size and md5 of the bytes outside the masked ranges below;
#   - every stream except the cross-reference stream, decompressed where it
#     decompresses, with its size and md5, and the stream count. The dated
#     object stream is checked here, with only its date masked.
# The masked byte ranges of a PDF, and nothing else:
#   - the value of every /CreationDate and /ModDate, in plain bytes or in a
#     decompressed stream: overwritten with "0" characters of the same
#     length;
#   - the compressed data of a stream whose decompressed bytes hold one of
#     those dates, and the digits of its /Length value;
#   - the compressed data of the /XRef stream and the digits of its /Length
#     value (byte offsets);
#   - a classic "xref" table up to "trailer" (byte offsets);
#   - the digits after the last "startxref" (a byte offset).
# The driver prints PDF_RECORD for every PDF, with its raw size, which it
# does not save. A PDF MUST hold at least one stream that decompresses to a
# non-zero length. Otherwise the driver prints REACH_FAIL <fixture>: no PDF
# content stream, and exits 1.
#
# Masks: an absolute path under the per-process R temp directory becomes
# "<RTMP>". The PDF date and offset bytes are masked as listed above.
# Nothing else is masked.
#
# Reach: every registered fixture MUST produce its items. A success fixture
# MUST return without an error and write at least one file or one non-empty
# cell. An error fixture MUST stop, and it never counts as reach. The driver
# prints FIXTURE_COVERAGE_OK <n fixtures>, or REACH_FAIL and exit 1.
# The verdict prints the item count per prefix, then GOLDEN_SAME <n items>
# and exit 0, or the name of each differing item and exit 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, test_root, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(dirname(dirname(test_root)))
  rec <- new.env()
  rec$fig <- list()
  rec$em <- list()
  assign(
    ".cc36_rec_fig",
    function(env) {
      rec$fig[[length(rec$fig) + 1L]] <- serialize(
        list(
          plan = get("plan", envir = env),
          spec = get("spec", envir = env)
        ),
        NULL
      )
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  assign(
    ".cc36_rec_em",
    function(env) {
      rec$em[[length(rec$em) + 1L]] <- serialize(
        list(
          sheet_name = get("sheet_name", envir = env),
          plan = get("plan", envir = env),
          title = get("title", envir = env)
        ),
        NULL
      )
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  ns <- asNamespace("swereg")
  where <- list(ns)
  if ("package:swereg" %in% search()) {
    where <- c(where, list(as.environment("package:swereg")))
  }
  for (w in where) {
    suppressMessages(trace(
      ".plan_export_figure",
      tracer = quote(.cc36_rec_fig(environment())),
      where = w,
      print = FALSE
    ))
    suppressMessages(trace(
      ".write_effect_modification",
      tracer = quote(.cc36_rec_em(environment())),
      where = w,
      print = FALSE
    ))
  }
  files <- c(
    "test-export_tables_accessor_parity.R",
    "test-tte_survival_cif.R",
    "test-reload-spec-structural-isolation.R",
    "test-irr_conf_level_labels.R",
    "test-tteplan_itt_output.R",
    "test-tteplan_result_accessors.R"
  )
  Sys.setenv(NOT_CRAN = "true")
  for (f in files) {
    n0 <- c(length(rec$fig), length(rec$em))
    suppressWarnings(suppressMessages(testthat::test_file(
      file.path(test_root, f),
      reporter = "silent"
    )))
    cat(
      "RECORDED",
      f,
      "figure",
      length(rec$fig) - n0[1L],
      "effect_modification",
      length(rec$em) - n0[2L],
      "\n"
    )
  }
  # One entry per distinct input. Two serialisations of the same input can
  # differ in the bytes of an environment, so the key is the hash of the
  # unserialised content.
  dedupe <- function(x) {
    keys <- vapply(x, function(r) rlang::hash(unserialize(r)), "")
    return(x[!duplicated(keys)])
  }
  out <- list(fig = dedupe(rec$fig), em = dedupe(rec$em))
  cat(
    "RECORDED_DISTINCT figure",
    length(out$fig),
    "effect_modification",
    length(out$em),
    "\n"
  )
  saveRDS(out, out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, test_root, rec_file, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  suppressPackageStartupMessages(library(testthat))
  setwd(dirname(dirname(test_root)))
  Sys.setenv(NOT_CRAN = "true")
  for (h in sort(list.files(test_root, "^helper-.*\\.R$", full.names = TRUE))) {
    sys.source(h, envir = globalenv())
  }
  ns <- asNamespace("swereg")
  rtmp <- normalizePath(tempdir())

  strip_chr <- function(s) {
    s <- gsub(rtmp, "<RTMP>", s, fixed = TRUE)
    return(gsub("/tmp/Rtmp[A-Za-z0-9]+", "<RTMP>", s))
  }
  # Content only. An S7 object keeps its class vector and its properties,
  # and loses only its constructor attribute, which is a closure.
  clean <- function(x) {
    if (inherits(x, "Workbook")) {
      return("<Workbook>")
    }
    if (is.function(x) || inherits(x, "formula")) {
      return(strip_chr(deparse(x)))
    }
    if (rlang::is_quosure(x)) {
      return(rlang::quo_text(x))
    }
    if (is.environment(x)) {
      return("<environment>")
    }
    if (typeof(x) == "externalptr") {
      return("<externalptr>")
    }
    if (is.language(x)) {
      return(deparse(x))
    }
    if (is.list(x)) {
      at <- attributes(x)
      y <- lapply(unclass(x), clean)
      nm <- names(x)
      at$names <- NULL
      at$.internal.selfref <- NULL
      at$`_S7_class` <- NULL
      if (!length(at)) {
        return(list(list = y, names = nm))
      }
      return(list(list = y, names = nm, attributes = clean_attrs(at)))
    }
    at <- attributes(x)
    if (is.character(x)) {
      x <- strip_chr(unclass(x))
    } else if (typeof(x) %in% c("S4", "object")) {
      return(list(s7 = TRUE, attributes = clean_attrs(at)))
    }
    if (!is.null(at)) {
      at$`_S7_class` <- NULL
      attributes(x) <- NULL
      return(list(value = x, attributes = clean_attrs(at)))
    }
    return(x)
  }
  clean_attrs <- function(at) {
    at$`_S7_class` <- NULL
    return(lapply(at, clean))
  }

  # One call: its value, every printed line, and every condition text.
  run <- function(expr) {
    conds <- list()
    value <- NULL
    printed <- utils::capture.output(
      value <- withCallingHandlers(
        tryCatch(expr, error = function(e) {
          structure(list(error = conditionMessage(e)), class = "golden_error")
        }),
        warning = function(w) {
          conds[[length(conds) + 1L]] <<- c("warning", conditionMessage(w))
          invokeRestart("muffleWarning")
        },
        message = function(m) {
          conds[[length(conds) + 1L]] <<- c("message", conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      )
    )
    errored <- inherits(value, "golden_error")
    return(list(
      raw = value,
      errored = errored,
      error = if (errored) strip_chr(value$error) else NULL,
      printed = strip_chr(printed),
      conditions = lapply(conds, strip_chr)
    ))
  }
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  items <- list()
  put <- function(tag, x) {
    if (!is.null(items[[tag]])) {
      stop("duplicate item ", tag)
    }
    items[[tag]] <<- x
    return(invisible(NULL))
  }

  # ---- The fixture registry -----------------------------------------------
  registry <- list()
  produced <- character()
  reg <- function(tag, expect) {
    if (!is.null(registry[[tag]])) {
      stop("duplicate fixture ", tag)
    }
    registry[[tag]] <<- expect
    return(invisible(tag))
  }
  # Check one call against the outcome its fixture MUST have. An error is
  # never reach.
  check <- function(fx, it, nonempty) {
    exp <- registry[[fx]]
    if (is.null(exp)) {
      stop("call on an unregistered fixture ", fx)
    }
    if (identical(exp, "ok")) {
      if (it$errored) {
        reach_fail(fx, paste("errored:", it$error))
      }
      if (!isTRUE(nonempty)) {
        reach_fail(fx, "returned an empty output")
      }
    } else if (!it$errored || !nzchar(it$error)) {
      reach_fail(fx, "did not stop")
    }
    produced <<- c(produced, fx)
    return(invisible(NULL))
  }

  # ---- Plot content --------------------------------------------------------
  scale_content <- function(s) {
    tr <- tryCatch(s$get_transformation()$name, error = function(e) NULL)
    return(clean(list(
      class = class(s),
      aesthetics = s$aesthetics,
      name = s$name,
      limits = s$limits,
      breaks = s$breaks,
      labels = s$labels,
      expand = s$expand,
      transformation = tr
    )))
  }
  panel_content <- function(g) {
    b <- ggplot2::ggplot_build(g)
    pp <- b$layout$panel_params[[1L]]
    view <- function(v) {
      if (is.null(v)) {
        return(NULL)
      }
      return(clean(list(
        breaks = v$get_breaks(),
        labels = v$get_labels(),
        continuous_range = v$continuous_range
      )))
    }
    return(list(
      x_range = pp$x.range,
      y_range = pp$y.range,
      x = view(pp$x),
      y = view(pp$y),
      layout = clean(as.list(b$layout$layout))
    ))
  }
  one_plot <- function(g) {
    return(list(
      class = class(g),
      layer_data = lapply(seq_along(g$layers), function(i) {
        return(clean(ggplot2::layer_data(g, i)))
      }),
      layers = lapply(g$layers, function(l) {
        return(list(
          geom = class(l$geom),
          stat = class(l$stat),
          mapping = lapply(as.list(l$mapping), rlang::quo_text),
          aes_params = clean(l$aes_params),
          geom_params = clean(l$geom_params),
          inherit_aes = l$inherit.aes
        ))
      }),
      mapping = lapply(as.list(g$mapping), rlang::quo_text),
      labels = clean(ggplot2::get_labs(g)),
      theme = clean(g$theme),
      scales = lapply(g$scales$scales, scale_content),
      panel = panel_content(g),
      facet = list(class = class(g$facet), params = clean(g$facet$params)),
      coord = list(
        class = class(g$coordinates),
        limits = clean(g$coordinates$limits),
        expand = g$coordinates$expand
      )
    ))
  }
  plot_content <- function(p) {
    if (inherits(p, "patchwork")) {
      return(list(
        kind = "patchwork",
        n = length(p),
        plots = lapply(seq_len(length(p)), function(i) one_plot(p[[i]])),
        layout = clean(p$patches$layout),
        annotation = clean(p$patches$annotation)
      ))
    }
    return(list(kind = "ggplot", plots = list(one_plot(p))))
  }
  # Every ggsave() call inside a target call: the file name and the plot.
  saved <- new.env()
  saved$calls <- list()
  assign(
    ".cc36_ggsave",
    function(env) {
      saved$calls[[length(saved$calls) + 1L]] <- list(
        filename = strip_chr(get("filename", envir = env)),
        plot = plot_content(get("plot", envir = env))
      )
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  suppressMessages(trace(
    "ggsave",
    tracer = quote(.cc36_ggsave(environment())),
    where = asNamespace("ggplot2"),
    print = FALSE
  ))

  # ---- PDF records ---------------------------------------------------------
  # Overwrite the value of every /CreationDate and /ModDate with "0"
  # characters of the same byte length. Returns the bytes and the count.
  mask_dates <- function(x) {
    hits <- 0L
    for (key in c("/CreationDate (", "/ModDate (")) {
      for (p in grepRaw(key, x, fixed = TRUE, all = TRUE)) {
        from <- p + nchar(key)
        close <- match(as.raw(0x29L), x[from:length(x)])
        if (is.na(close) || close < 2L) {
          next
        }
        x[from:(from + close - 2L)] <- charToRaw("0")
        hits <- hits + 1L
      }
    }
    return(list(bytes = x, hits = hits))
  }
  # The digits that start at byte `from`, after any white space.
  digit_run <- function(b, from) {
    ws <- as.raw(c(9L, 10L, 13L, 32L))
    while (from <= length(b) && b[from] %in% ws) {
      from <- from + 1L
    }
    to <- from
    while (to <= length(b) && b[to] >= as.raw(48L) && b[to] <= as.raw(57L)) {
      to <- to + 1L
    }
    return(if (to > from) from:(to - 1L) else integer(0))
  }
  # One PDF as content. The bytes that cairo makes from the clock or from
  # byte offsets are masked; see the header for every masked range.
  pdf_record <- function(path) {
    b <- readBin(path, "raw", file.size(path))
    raw_size <- length(b)
    md <- mask_dates(b)
    b <- md$bytes
    masked <- rep("date (same length)", md$hits)
    keep <- rep(TRUE, length(b))
    starts <- grepRaw("stream\r?\n", b, fixed = FALSE, all = TRUE)
    ends <- grepRaw("endstream", b, fixed = TRUE, all = TRUE)
    streams <- list()
    for (st in starts) {
      if (st > 3L && identical(rawToChar(b[(st - 3L):(st - 1L)]), "end")) {
        next
      }
      dict_from <- max(c(1L, grepRaw(" obj", b[seq_len(st)], fixed = TRUE, all = TRUE)))
      dict_raw <- b[dict_from:(st - 1L)]
      dict <- rawToChar(dict_raw[dict_raw != as.raw(0L)])
      from <- st + if (b[st + 6L] == as.raw(13L)) 8L else 7L
      to <- min(ends[ends > st]) - 1L
      data <- b[from:to]
      dec <- tryCatch(
        memDecompress(data, type = "gzip"),
        error = function(e) NULL
      )
      is_xref <- grepl("/XRef", dict, fixed = TRUE)
      dated <- 0L
      if (!is.null(dec)) {
        dm <- mask_dates(dec)
        dec <- dm$bytes
        dated <- dm$hits
      }
      if (is_xref || dated > 0L) {
        # The compressed bytes, and the value of /Length.
        keep[from:to] <- FALSE
        masked <- c(
          masked,
          if (is_xref) "xref stream data" else "dated stream data"
        )
        lm <- regmatches(dict, regexec("/Length ([0-9]+)( 0 R)?", dict))[[1L]]
        if (length(lm) && nzchar(lm[3L])) {
          p <- grepRaw(paste0("\n", lm[2L], " 0 obj"), b, fixed = TRUE)[1L]
          run <- digit_run(b, p + nchar(lm[2L]) + 7L)
        } else if (length(lm)) {
          p <- grepRaw("/Length", dict_raw, fixed = TRUE)
          run <- digit_run(b, dict_from + p - 1L + 7L)
        } else {
          run <- integer(0)
        }
        keep[run] <- FALSE
        masked <- c(masked, if (length(run)) "stream length value")
      }
      if (!is_xref) {
        x <- if (is.null(dec)) data else dec
        streams[[length(streams) + 1L]] <- list(
          decompressed = !is.null(dec),
          dates_masked = dated,
          size = length(x),
          md5 = digest::digest(x, algo = "md5", serialize = FALSE)
        )
      }
    }
    # A classic cross-reference table: byte offsets as text.
    xt <- grepRaw("\nxref\r?\n", b, fixed = FALSE, all = TRUE)
    tr <- grepRaw("trailer", b, fixed = TRUE, all = TRUE)
    for (p in xt) {
      e <- min(c(tr[tr > p], length(b) + 1L)) - 1L
      keep[p:e] <- FALSE
      masked <- c(masked, "xref table")
    }
    sx <- grepRaw("startxref", b, fixed = TRUE, all = TRUE)
    if (length(sx)) {
      run <- digit_run(b, max(sx) + 9L)
      keep[run] <- FALSE
      masked <- c(masked, if (length(run)) "startxref offset")
    }
    kept <- b[keep]
    return(list(
      raw_size = raw_size,
      size = length(kept),
      md5 = digest::digest(kept, algo = "md5", serialize = FALSE),
      masked = masked,
      n_streams = length(streams),
      streams = streams
    ))
  }
  # Every file under a directory, by relative path. A PNG is recorded by its
  # size and md5. A PDF is recorded by pdf_record(): the size and md5 of its
  # unmasked bytes, and each of its streams.
  files_content <- function(dir) {
    rel <- sort(list.files(dir, recursive = TRUE, all.files = TRUE))
    full <- file.path(dir, rel)
    is_pdf <- endsWith(rel, ".pdf")
    size <- unname(file.size(full))
    md5 <- unname(tools::md5sum(full))
    pdf <- list()
    for (i in which(is_pdf)) {
      r <- pdf_record(full[i])
      size[i] <- r$size
      md5[i] <- r$md5
      pdf[[rel[i]]] <- r
    }
    return(list(
      path = rel,
      pdf_masked = is_pdf,
      size = size,
      md5 = md5,
      pdf = pdf
    ))
  }

  # ---- .plan_export_figure -------------------------------------------------
  fig_k <- 0L
  fig_call <- function(tag, plan, spec, expect = NULL) {
    fig_k <<- fig_k + 1L
    # A fixed name under the per-process temp directory, so the only
    # masked part of a path is the "<RTMP>" prefix.
    dir <- file.path(rtmp, sprintf("fig%03d", fig_k), "fig")
    saved$calls <- list()
    it <- run(ns$.plan_export_figure(plan, spec, dir))
    files <- files_content(dir)
    pdf <- files$pdf
    files$pdf <- NULL
    fx <- reg(tag, expect %||% (if (it$errored) "error" else "ok"))
    put(
      paste0(fx, "__out"),
      list(
        type = clean(spec$type),
        value = if (it$errored) NULL else clean(it$raw),
        error = it$error,
        printed = it$printed,
        conditions = it$conditions,
        files = files,
        ggsave = saved$calls
      )
    )
    # One item per PDF, so a verdict names the PDF that changed. The raw
    # file size is printed and not saved, because it moves with the clock.
    for (p in names(pdf)) {
      r <- pdf[[p]]
      content <- vapply(
        r$streams,
        function(s) isTRUE(s$decompressed) && s$size > 0L,
        TRUE
      )
      cat(
        "PDF_RECORD",
        fx,
        p,
        "raw_size",
        r$raw_size,
        "size",
        r$size,
        "md5",
        r$md5,
        "streams",
        r$n_streams,
        "content_streams",
        sum(content),
        "masked",
        paste(r$masked, collapse = "|"),
        "\n"
      )
      if (!any(content)) {
        reach_fail(fx, "no PDF content stream")
      }
      r$raw_size <- NULL
      put(paste0(fx, "__pdf__", p), r)
    }
    check(fx, it, length(files$path) > 0L)
    return(invisible(it))
  }
  rec <- readRDS(rec_file)
  for (k in seq_along(rec$fig)) {
    a <- unserialize(rec$fig[[k]])
    fig_call(sprintf("fig_rec_%03d", k), a$plan, a$spec)
  }
  # The synthetic survival inputs reuse the recorded survival plan.
  surv_rec <- Filter(
    function(r) identical(unserialize(r)$spec$type, "survival"),
    rec$fig
  )
  if (!length(surv_rec)) {
    reach_fail("fig_survival", "no recorded survival call")
  }
  s0 <- unserialize(surv_rec[[1L]])
  surv_plan <- function() unserialize(surv_rec[[1L]])$plan
  sp <- function(...) utils::modifyList(s0$spec, list(...))
  syn_surv <- list(
    ylim_survival = list(sp(ylim = c(0.2, 1), ylim_scale = "survival"), "ok"),
    ylim_failure = list(
      sp(ylim = c(0, 0.8), ylim_scale = "cumulative_failure"),
      "ok"
    ),
    title_index = list(sp(title = "Synthetic title", .index = 3L), "ok"),
    no_label = list(sp(label = NULL), "ok"),
    two_enrollments = list(sp(enrollment = c("01", "02")), "error"),
    no_age_group = list(sp(age_group = NULL), "error"),
    no_match = list(sp(age_group = NA), "error"),
    empty_estimands = list(sp(estimands = character(0)), "error"),
    ylim_character = list(sp(ylim = c("0", "1")), "error"),
    ylim_length = list(sp(ylim = c(0, 0.5, 1)), "error"),
    ylim_infinite = list(sp(ylim = c(0, Inf)), "error"),
    ylim_decreasing = list(sp(ylim = c(0.5, 0.1)), "error"),
    ylim_no_scale = list(sp(ylim = c(0, 0.5)), "error"),
    ylim_bad_scale = list(sp(ylim = c(0, 0.5), ylim_scale = "odds"), "error"),
    estimand_bad = list(sp(estimands = "ate"), "error"),
    estimand_itt_absent = list(sp(estimands = "itt"), "error")
  )
  for (n in names(syn_surv)) {
    fig_call(
      paste0("fig_syn_survival_", n),
      surv_plan(),
      syn_surv[[n]][[1L]],
      syn_surv[[n]][[2L]]
    )
  }
  # A survival curve with no numbers at risk: .xp_plan() stores one.
  fig_call(
    "fig_syn_survival_no_at_risk",
    .xp_plan("new"),
    list(
      type = "survival",
      enrollment = "01",
      outcome = "osd_a",
      follow_up = 52L,
      age_group = "50_59",
      label = "s"
    ),
    "error"
  )
  # The forest and CONSORT inputs, on .xp_plan().
  ex2 <- list(
    "Exposure A" = c("ETT00001", "ETT00002"),
    "Exposure B" = c("ETT00003", "ETT00004")
  )
  roles_plan <- function() {
    p <- .xp_plan("new")
    p$spec$outcomes <- list(
      list(id = "osd_a", name = "Outcome A", role = "primary"),
      list(id = "osd_b", name = "Outcome B", role = "secondary")
    )
    return(p)
  }
  conf90_plan <- function() {
    p <- .xp_plan("new")
    p$spec$study$implementation$conf_level <- 0.9
    return(p)
  }
  # Not modifyList(), which merges a list-valued field such as `exposures`
  # into the default instead of replacing it.
  fo <- function(...) {
    x <- list(type = "forest", exposures = ex2, label = "forest")
    extra <- list(...)
    x[names(extra)] <- extra
    return(x)
  }
  syn_plot <- list(
    forest_pp_itt = list(.xp_plan, fo(estimands = c("pp", "itt")), "ok"),
    forest_outcome = list(.xp_plan, fo(group_by = "outcome"), "ok"),
    forest_outcome_roles = list(
      roles_plan,
      fo(group_by = "outcome", estimands = "itt"),
      "ok"
    ),
    forest_rd = list(
      .xp_plan,
      fo(risk_difference = TRUE, estimands = c("pp", "itt"), .index = 2L),
      "ok"
    ),
    forest_roles_default = list(roles_plan, fo(), "ok"),
    forest_roles_headers = list(
      roles_plan,
      fo(
        label_format = "{outcome_name}",
        role_headers = list(
          primary = "Primary outcome",
          secondary = "Secondary outcomes"
        ),
        title = "Synthetic forest",
        desc_header = "Outcome"
      ),
      "ok"
    ),
    forest_inert = list(
      .xp_plan,
      fo(n_boot = 10L, seed = 1L, conf_level = 0.9),
      "ok"
    ),
    # The stored intervals are at 95%, so the renderer refuses a 90% header
    # and writes no image.
    forest_conf90 = list(conf90_plan, fo(risk_difference = TRUE), "error"),
    forest_no_exposures = list(
      .xp_plan,
      list(type = "forest", label = "forest"),
      "error"
    ),
    forest_unnamed = list(
      .xp_plan,
      fo(exposures = list("ETT00001", "ETT00002")),
      "error"
    ),
    forest_blank_name = list(
      .xp_plan,
      fo(exposures = stats::setNames(list("ETT00001"), "")),
      "error"
    ),
    forest_zero_ids = list(
      .xp_plan,
      fo(exposures = list(A = character(0))),
      "error"
    ),
    forest_unknown_id = list(
      .xp_plan,
      fo(exposures = list(A = "ETT99999")),
      "error"
    ),
    forest_bad_group_by = list(.xp_plan, fo(group_by = "trial"), "error"),
    forest_bad_estimand = list(.xp_plan, fo(estimands = "ate"), "error"),
    consort = list(.xp_plan, list(type = "consort", enrollment = "01"), "ok"),
    consort_index = list(
      .xp_plan,
      list(type = "consort", enrollment = "01", label = "flow", .index = 1L),
      "ok"
    ),
    # Enrollment 02 of .xp_plan() stores no matching block, and the DOT
    # build fails on it, so no image is rendered.
    consort_02 = list(
      .xp_plan,
      list(type = "consort", enrollment = "02", label = "flow", .index = 1L),
      "error"
    ),
    consort_unknown = list(
      .xp_plan,
      list(type = "consort", enrollment = "99"),
      "error"
    ),
    unknown_type = list(.xp_plan, list(type = "histogram"), "error")
  )
  for (n in names(syn_plot)) {
    fig_call(
      paste0("fig_syn_", n),
      syn_plot[[n]][[1L]](),
      syn_plot[[n]][[2L]],
      syn_plot[[n]][[3L]]
    )
  }
  # Reach of the figure branches, read from the saved items.
  fig_items <- items[
    startsWith(names(items), "fig_") & endsWith(names(items), "__out")
  ]
  fig_ok <- Filter(function(z) is.null(z$error), fig_items)
  fig_paths <- unlist(lapply(fig_ok, function(z) z$files$path))
  fig_err <- unlist(lapply(fig_items, function(z) z$error))
  n_ggsave <- sum(vapply(fig_ok, function(z) length(z$ggsave), 1L))
  kinds <- unique(unlist(lapply(fig_ok, function(z) {
    return(vapply(z$ggsave, function(g) g$plot$kind, ""))
  })))
  warned <- sum(vapply(fig_ok, function(z) length(z$conditions) > 0L, TRUE))
  cat(
    "FIGURE_REACH files",
    length(fig_paths),
    "png",
    sum(endsWith(fig_paths, ".png")),
    "pdf",
    sum(endsWith(fig_paths, ".pdf")),
    "ggsave",
    n_ggsave,
    "kinds",
    paste(sort(kinds), collapse = ","),
    "warned",
    warned,
    "\n"
  )
  # Every survival and forest image comes from a plot that ggsave() was
  # given, and that plot has at least one layer with rows.
  for (fx in names(fig_ok)) {
    z <- fig_ok[[fx]]
    if (!identical(z$type, "survival") && !identical(z$type, "forest")) {
      next
    }
    pngs <- z$files$path[endsWith(z$files$path, ".png")]
    drawn <- vapply(
      z$ggsave,
      function(g) {
        return(any(vapply(
          g$plot$plots,
          function(pl) {
            return(any(vapply(
              pl$layer_data,
              function(ld) length(ld$list[[1L]]) > 0L,
              TRUE
            )))
          },
          TRUE
        )))
      },
      TRUE
    )
    if (!length(pngs) || sum(drawn) < length(pngs)) {
      reach_fail(fx, "an image without a recorded plot")
    }
  }
  if (warned == 0L) {
    reach_fail("fig_inert", "no call warned")
  }
  for (needle in c(
    "needs exactly one",
    "needs exactly 1 matching ETT",
    "has an empty 'estimands'",
    "must be two increasing finite numbers",
    "requires 'ylim_scale'",
    "'ylim_scale' must be",
    "survival estimand must be",
    "no stored survival curve",
    "carries no numbers at risk",
    "forest figure requires 'exposures'",
    "must be a fully named list",
    "resolved to zero ETT ids",
    "contains unknown ETT ids",
    "forest group_by must be",
    "forest estimand must be",
    "no enrollment counts for",
    "unknown figure type",
    "wrote no image at",
    "was not rendered"
  )) {
    if (!any(grepl(needle, fig_err, fixed = TRUE))) {
      reach_fail("fig_errors", paste("no item holds", needle))
    }
  }

  # ---- .write_effect_modification ------------------------------------------
  style_fields <- function(s) {
    fl <- names(s$getRefClass()$fields())
    out <- lapply(fl, function(f) s$field(f))
    names(out) <- fl
    return(clean(out))
  }
  workbook_content <- function(wb) {
    path <- tempfile(fileext = ".xlsx")
    on.exit(unlink(path), add = TRUE)
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
    sheets <- openxlsx::getSheetNames(path)
    cells <- lapply(sheets, function(s) {
      return(tryCatch(
        clean(as.list(openxlsx::read.xlsx(
          path,
          sheet = s,
          colNames = FALSE,
          skipEmptyRows = FALSE,
          skipEmptyCols = FALSE
        ))),
        error = function(e) paste("read error:", conditionMessage(e))
      ))
    })
    names(cells) <- sheets
    merged <- lapply(wb$worksheets, function(w) w$mergeCells)
    styles <- lapply(wb$styleObjects, function(o) {
      return(list(
        sheet = o$sheet,
        rows = o$rows,
        cols = o$cols,
        style = style_fields(o$style)
      ))
    })
    return(list(
      sheet_names = sheets,
      cells = cells,
      merged = clean(merged),
      col_widths = clean(wb$colWidths),
      styles = styles
    ))
  }
  n_nonempty <- function(content) {
    v <- unlist(lapply(content$cells, function(z) z$list), use.names = FALSE)
    return(sum(!is.na(v) & nzchar(as.character(v))))
  }
  em_call <- function(tag, plan, sheet_name, title, expect = NULL) {
    wb <- openxlsx::createWorkbook()
    it <- run(ns$.write_effect_modification(wb, sheet_name, plan, title))
    content <- if (it$errored) NULL else workbook_content(wb)
    fx <- reg(tag, expect %||% (if (it$errored) "error" else "ok"))
    put(
      paste0(fx, "__out"),
      list(
        value = if (it$errored) NULL else clean(it$raw),
        error = it$error,
        printed = it$printed,
        conditions = it$conditions,
        workbook = content
      )
    )
    check(fx, it, !is.null(content) && n_nonempty(content) > 0L)
    return(invisible(it))
  }
  for (k in seq_along(rec$em)) {
    a <- unserialize(rec$em[[k]])
    em_call(sprintf("em_rec_%03d", k), a$plan, a$sheet_name, a$title)
  }
  # A withheld estimand. `slot` names a stored horizon record of ETT00001,
  # and `level` names a stratum record inside it, or is NULL for the
  # ETT-level record.
  withheld_plan <- function(slot, level = NULL) {
    p <- .xp_plan("new")
    res <- p$results_ett
    rec <- res$ETT00001[[slot]]
    status <- list(withheld = TRUE, status = "below minimum-events rule: P6")
    if (is.null(level)) {
      rec <- utils::modifyList(rec, status)
    } else {
      rec[[level]] <- utils::modifyList(rec[[level]], status)
    }
    res$ETT00001[[slot]] <- rec
    p$results_ett <- res
    return(p)
  }
  no_ett_plan <- function() {
    p <- .xp_plan("new")
    p$ett <- p$ett[0L]
    return(p)
  }
  syn_em <- list(
    title = list(.xp_plan, "Effect modification", "Effect modification", "ok"),
    no_title = list(.xp_plan, "EM", NULL, "ok"),
    conf90 = list(conf90_plan, "EM", "Synthetic", "ok"),
    itt_untrunc = list(
      function() .xp_plan("new", itt_untrunc = TRUE),
      "EM",
      NULL,
      "ok"
    ),
    no_subgroups = list(
      function() .xp_plan("new", subgroups = FALSE),
      "EM",
      "Effect modification",
      "ok"
    ),
    legacy = list(function() .xp_plan("legacy"), "EM", NULL, NULL),
    no_ett = list(no_ett_plan, "EM", "Effect modification", "ok"),
    withheld_ett_pp = list(
      function() withheld_plan("horizon_pp"),
      "EM",
      NULL,
      "ok"
    ),
    withheld_ett_itt = list(
      function() withheld_plan("horizon_itt"),
      "EM",
      NULL,
      "ok"
    ),
    withheld_level_pp = list(
      function() withheld_plan("hsub_rd_age_band_pp", "younger"),
      "EM",
      NULL,
      "ok"
    ),
    withheld_level_itt = list(
      function() withheld_plan("hsub_rd_age_band_itt", "older"),
      "EM",
      NULL,
      "ok"
    )
  )
  for (n in names(syn_em)) {
    z <- syn_em[[n]]
    em_call(paste0("em_syn_", n), z[[1L]](), z[[2L]], z[[3L]], z[[4L]])
  }
  # Reach of the sheet branches, read from the saved items.
  em_items <- items[startsWith(names(items), "em_")]
  em_cells <- unlist(lapply(em_items, function(z) {
    return(unlist(lapply(z$workbook$cells, function(c) c$list)))
  }))
  em_cells <- as.character(em_cells[!is.na(em_cells)])
  ci_seen <- sort(unique(grep("% CI$", em_cells, value = TRUE)))
  cat(
    "EM_REACH cells",
    length(em_cells),
    "NE",
    sum(em_cells == "NE"),
    "ci",
    paste(ci_seen, collapse = ","),
    "\n"
  )
  for (needle in c(
    "No ETTs to report.",
    "No subgroups configured",
    "NE",
    "PP 95% CI",
    "ITT 95% CI",
    "PP 90% CI",
    "ITT 90% CI",
    "Effect modification",
    "all"
  )) {
    if (!any(startsWith(em_cells, needle))) {
      reach_fail("em_cells", paste("no cell starts with", needle))
    }
  }
  # Each withheld fixture writes NE in a set of cells of its own, named as
  # "<row>:<column>".
  ne_cols <- function(tag) {
    cl <- items[[paste0(tag, "__out")]]$workbook$cells[[1L]]$list
    hit <- lapply(seq_along(cl), function(j) {
      i <- which(cl[[j]] %in% "NE")
      return(if (length(i)) paste0(i, ":", j) else character(0))
    })
    return(unlist(hit))
  }
  ne_seen <- lapply(
    c(
      "em_syn_withheld_ett_pp",
      "em_syn_withheld_ett_itt",
      "em_syn_withheld_level_pp",
      "em_syn_withheld_level_itt"
    ),
    ne_cols
  )
  cat(
    "EM_NE_COLUMNS",
    vapply(ne_seen, paste, "", collapse = ","),
    "\n"
  )
  if (any(lengths(ne_seen) == 0L) || anyDuplicated(ne_seen)) {
    reach_fail("em_withheld", "a withheld fixture without its own NE cells")
  }
  n_by <- table(unlist(registry))
  cat("OUTCOMES", paste(names(n_by), n_by, collapse = " "), "\n")

  # ---- The structural assertion: every fixture produced its items --------
  if (!setequal(unique(produced), names(registry))) {
    reach_fail(
      "fixture_coverage",
      paste(
        "fixtures without an item:",
        paste(setdiff(names(registry), produced), collapse = ", ")
      )
    )
  }
  cat("FIXTURE_COVERAGE_OK", length(registry), "\n")

  # ---- Content check, then save -------------------------------------------
  for (n in names(items)) {
    it <- list(items[[n]])
    bad <- any(rapply(it, is.environment, how = "unlist")) ||
      any(rapply(it, function(z) typeof(z) == "externalptr", how = "unlist")) ||
      any(rapply(
        it,
        function(z) inherits(z, c("function", "formula")),
        how = "unlist"
      ))
    if (isTRUE(bad)) {
      stop(
        "item ",
        n,
        " holds an environment, a pointer, a function or a formula"
      )
    }
  }
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- Three processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_p6_")
dir.create(tmp)
base_root <- file.path(tmp, "base")
dir.create(base_root)
st <- system2(
  "sh",
  c(
    "-c",
    shQuote(sprintf(
      "git -C %s archive 168b9a45 | tar -x -C %s",
      shQuote(repo),
      shQuote(base_root)
    ))
  )
)
stopifnot(st == 0L, file.exists(file.path(base_root, "DESCRIPTION")))

script <- function(fn_name, fn, call) {
  path <- file.path(tmp, paste0(fn_name, ".R"))
  writeLines(
    c(
      paste(fn_name, "<-", paste(deparse(fn), collapse = "\n")),
      "a <- commandArgs(TRUE)",
      call
    ),
    path
  )
  return(path)
}
rec_r <- script("recorder", recorder, "recorder(a[1], a[2], a[3])")
drv_r <- script("driver", driver, "driver(a[1], a[2], a[3], a[4])")
rscript <- file.path(R.home("bin"), "Rscript")
# Every process reads the test files of the current tree, so the fixtures are
# the same and only the package code differs. The recorder runs the baseline
# package.
test_root <- file.path(current, "tests", "testthat")
rec_file <- file.path(tmp, "recorded.rds")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(base_root),
    shQuote(test_root),
    shQuote(rec_file)
  )
)
if (st != 0L || !file.exists(rec_file)) {
  cat("RECORDER_FAILED\n")
  quit(status = 1L)
}
out <- c(base = file.path(tmp, "base.qs2"), now = file.path(tmp, "now.qs2"))
roots <- c(base = base_root, now = current)
for (k in names(out)) {
  st <- system2(
    rscript,
    c(
      shQuote(drv_r),
      shQuote(roots[[k]]),
      shQuote(test_root),
      shQuote(rec_file),
      shQuote(out[[k]])
    )
  )
  if (st != 0L || !file.exists(out[[k]])) {
    cat("DRIVER_FAILED", k, "\n")
    quit(status = 1L)
  }
}
b <- qs2::qs_read(out[["base"]])
n <- qs2::qs_read(out[["now"]])
unlink(tmp, recursive = TRUE)
if (!identical(b$registry, n$registry)) {
  cat("GOLDEN_DIFFERS:\n  registry\n")
  quit(status = 1L)
}
b <- b$items
n <- n$items
all_names <- union(names(b), names(n))
diff <- all_names[
  !vapply(all_names, function(k) identical(b[[k]], n[[k]]), logical(1))
]
# The first differing path inside an item, to name what changed.
first_diff <- function(x, y, path = "") {
  if (identical(x, y)) {
    return(NULL)
  }
  if (is.list(x) && is.list(y) && length(x) == length(y)) {
    for (i in seq_along(x)) {
      nm <- names(x)[i]
      d <- first_diff(
        x[[i]],
        y[[i]],
        paste0(path, "/", if (is.null(nm) || !nzchar(nm)) i else nm)
      )
      if (!is.null(d)) {
        return(d)
      }
    }
  }
  return(path)
}
if (length(diff)) {
  cat("GOLDEN_DIFFERS:", diff, sep = "\n  ")
  cat("\n")
  for (k in diff) {
    cat("FIRST_DIFF", k, first_diff(b[[k]], n[[k]]), "\n")
  }
  quit(status = 1L)
}
pre <- sub("^(fig_rec|fig_syn|em_rec|em_syn)_.*$", "\\1", all_names)
pre[grepl("__pdf__", all_names, fixed = TRUE)] <- "fig_pdf"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
