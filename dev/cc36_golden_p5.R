# Usage: Rscript dev/cc36_golden_p5.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 5 of swereg #36 splits .render_combined_forest_plot() and
# .tte_rd_curve() into helpers. This script compares the outputs of baseline
# commit 168b9a45 with the outputs of the current tree. Each tree runs the
# same driver in its own Rscript process.
#
# The recorded inputs. A recorder process loads the baseline tree and runs the
# nine test files of the phase list with trace() on both targets. The tracer
# saves the arguments of every call. Both drivers replay the same saved
# inputs, one entry per distinct input.
#
# The synthetic inputs. The driver also calls .tte_rd_curve() on the panels
# of test-tte_risk_difference.R (rd_dt() and rd_ok_dt()) for the branches
# below. Each one is a fixture with the outcome it MUST have.
#   - ok: logical and 0/1 treatment, keep_mult on and off, one and three
#     bootstrap batches, a tstart column whose rows span several stop times,
#     a 90% level, an arm with no event, and a panel with no event.
#   - error: every input check of .tte_rd_curve(), one fixture per stop()
#     and one per clause of each compound condition.
#
# The synthetic forest inputs. The driver copies the first recorded call
# whose rows carry a group label, and changes it four ways: outcome roles
# with role headers, a title, a description header and a label format; no
# arm labels; a bound below 0.1; and no plottable row. No listed test reaches
# these branches. No input reaches the fallback without patchwork, because
# patchwork is installed and requireNamespace() is in base R.
#
# .tte_rd_curve() has no horizon argument and no rd_min_persons_at_risk
# argument, so neither is a branch of it. The withholding of the
# minimum-events rule is .tte_rd_withhold_rows(), which s3 calls after it.
#
# The seed. .tte_rd_curve() draws the bootstrap from the R random stream.
# Each driver calls set.seed(<seed>) before each call to it, and records the
# seed in the item. The seed of the k-th call is 20260500 + k in both
# drivers. No number is masked.
#
# The plot content. For each forest call the driver records the returned
# height, width and layout table, every warning and message, and for every
# sub-plot of the patchwork result: ggplot2::layer_data() of every layer,
# the layer mappings and fixed parameters, ggplot2::get_labs(), every theme
# element (S7 objects reduced to their properties), every scale (its limits,
# breaks, labels, expansion and transformation), the built panel ranges,
# breaks and labels, and the facet and coordinate settings. It also records
# the patchwork layout and annotation.
#
# Masks: an absolute path under the per-process R temp directory becomes
# "<RTMP>". Nothing else is masked, and no POSIXct value occurs in these
# outputs.
#
# Reach: every registered fixture MUST produce its items. A success fixture
# MUST return without an error and a non-empty output. An error fixture MUST
# stop, and it never counts as reach. The driver prints
# FIXTURE_COVERAGE_OK <n fixtures>, or REACH_FAIL and exit 1.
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
  rec$rd <- list()
  rec$forest <- list()
  # The formal names, read once before any test runs. A test that mocks a
  # target replaces its namespace binding, so a later read would return the
  # formals of the mock.
  fmls <- lapply(
    c(
      .tte_rd_curve = ".tte_rd_curve",
      .render_combined_forest_plot = ".render_combined_forest_plot"
    ),
    function(f) names(formals(get(f, envir = asNamespace("swereg"))))
  )
  grab <- function(env, fn_name) {
    nms <- fmls[[fn_name]]
    out <- list()
    for (n in nms) {
      v <- tryCatch(
        list(get(n, envir = env)),
        error = function(e) NULL
      )
      if (!is.null(v)) {
        x <- v[[1L]]
        if (data.table::is.data.table(x)) {
          x <- data.table::copy(x)
        }
        out[n] <- list(x)
      }
    }
    return(out)
  }
  assign(
    ".cc36_rec_rd",
    function(env) {
      rec$rd[[length(rec$rd) + 1L]] <- grab(env, ".tte_rd_curve")
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  assign(
    ".cc36_rec_forest",
    function(env) {
      rec$forest[[length(rec$forest) + 1L]] <- grab(
        env,
        ".render_combined_forest_plot"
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
      ".tte_rd_curve",
      tracer = quote(.cc36_rec_rd(environment())),
      where = w,
      print = FALSE
    ))
    suppressMessages(trace(
      ".render_combined_forest_plot",
      tracer = quote(.cc36_rec_forest(environment())),
      where = w,
      print = FALSE
    ))
  }
  files <- c(
    "test-export-correctness-27-2.R",
    "test-forest_rd_column.R",
    "test-issue56_flagged.R",
    "test-tte_mde.R",
    "test-tte_risk_difference.R",
    "test-stored_nnt_bounds_and_at_risk.R",
    "test-tte_nntb.R",
    "test-landmark-estimators.R",
    "test-s3_absolute_scale.R"
  )
  Sys.setenv(NOT_CRAN = "true")
  for (f in files) {
    n0 <- c(length(rec$rd), length(rec$forest))
    suppressWarnings(suppressMessages(testthat::test_file(
      file.path(test_root, f),
      reporter = "silent"
    )))
    cat(
      "RECORDED",
      f,
      "rd",
      length(rec$rd) - n0[1L],
      "forest",
      length(rec$forest) - n0[2L],
      "\n"
    )
  }
  # One entry per distinct input.
  dedupe <- function(x) {
    keys <- vapply(x, rlang::hash, "")
    return(x[!duplicated(keys)])
  }
  out <- list(rd = dedupe(rec$rd), forest = dedupe(rec$forest))
  cat(
    "RECORDED_DISTINCT rd",
    length(out$rd),
    "forest",
    length(out$forest),
    "\n"
  )
  qs2::qs_save(out, out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, test_root, rec_file, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  suppressPackageStartupMessages(library(testthat))
  setwd(dirname(dirname(test_root)))
  Sys.setenv(NOT_CRAN = "true")
  # The panel builders of test-tte_risk_difference.R. Only top-level
  # assignments run.
  for (x in parse(
    file.path(test_root, "test-tte_risk_difference.R"),
    keep.source = FALSE
  )) {
    if (is.call(x) && identical(x[[1L]], as.name("<-"))) {
      eval(x, globalenv())
    }
  }
  ns <- asNamespace("swereg")

  strip_chr <- function(s) {
    return(gsub("/tmp/Rtmp[A-Za-z0-9]+[^ '\"]*", "<RTMP>", s))
  }
  # Content only. An S7 object keeps its class vector and its properties,
  # and loses only its constructor attribute, which is a closure.
  clean <- function(x) {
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
      # An S7 object with no base type: its properties are attributes.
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
  # Every fixture goes in here with the outcome it MUST have: "ok" or
  # "error". Each recorded call names its fixture.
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

  # ---- .tte_rd_curve -------------------------------------------------------
  seed_k <- 0L
  rd_call <- function(fx, a) {
    seed_k <<- seed_k + 1L
    seed <- 20260500L + seed_k
    if (data.table::is.data.table(a$data)) {
      a$data <- data.table::copy(a$data)
    }
    set.seed(seed)
    it <- run(do.call(ns$.tte_rd_curve, a))
    put(
      paste0(fx, "__out"),
      list(
        seed = seed,
        value = if (it$errored) NULL else clean(it$raw),
        error = it$error,
        printed = it$printed,
        conditions = it$conditions
      )
    )
    check(fx, it, data.table::is.data.table(it$raw) && nrow(it$raw) > 0L)
    return(invisible(it))
  }
  rec <- qs2::qs_read(rec_file)
  for (k in seq_along(rec$rd)) {
    a <- rec$rd[[k]]
    # The outcome the fixture MUST have is the outcome of the call. The two
    # drivers MUST agree on it, because the verdict compares the registries.
    if (data.table::is.data.table(a$data)) {
      a$data <- data.table::copy(a$data)
    }
    set.seed(1L)
    probe <- run(do.call(ns$.tte_rd_curve, a))
    rd_call(
      reg(sprintf("rd_rec_%03d", k), if (probe$errored) "error" else "ok"),
      rec$rd[[k]]
    )
  }
  base_args <- function(dt, ...) {
    a <- list(
      data = dt,
      person_id_var = "id",
      id_var = "enrollment_person_trial_id",
      treatment_var = "exposed",
      time_var = "tstop",
      weight_col = "w",
      n_boot = 60L
    )
    extra <- list(...)
    a[names(extra)] <- extra
    return(a)
  }
  # A copy of the panel with one column replaced or removed. The column
  # takes the type of `value`.
  with_col <- function(dt, col, value) {
    dt <- as.data.frame(dt)
    dt[[col]] <- value
    return(data.table::as.data.table(dt))
  }
  spanning <- function() {
    dt <- rd_dt()
    dt <- data.table::copy(dt)
    data.table::set(
      dt,
      j = "tstart",
      value = ifelse(dt$tstop == 8L & dt$exposed, 0L, dt$tstop - 4L)
    )
    return(dt)
  }
  syn_ok <- list(
    base = base_args(rd_dt()),
    keep_mult = base_args(rd_dt(), keep_mult = TRUE),
    three_batches = base_args(rd_dt(), n_boot = 120L, keep_mult = TRUE),
    one_replicate = base_args(rd_dt(), n_boot = 1L),
    numeric_treatment = base_args(
      with_col(rd_dt(), "exposed", as.integer(rd_dt()$exposed))
    ),
    double_n_boot = base_args(rd_dt(), n_boot = 40),
    conf_090 = base_args(rd_dt(), conf_level = 0.9),
    tstart_span = base_args(spanning(), tstart_var = "tstart"),
    ok_panel = base_args(rd_ok_dt(), n_boot = 100L),
    zero_event_arm = base_args(rd_ok_dt(ev_int = 12L, ev_cmp = 0L)),
    no_event = base_args(with_col(rd_dt(), "event", 0L))
  )
  dt_two_persons <- data.table::copy(rd_dt())
  dt_two_persons$id[2L] <- "p9"
  dt_two_persons$enrollment_person_trial_id[2L] <- "p1_tA"
  syn_err <- list(
    missing_column = base_args(rd_dt(), weight_col = "nope"),
    missing_event = base_args(with_col(rd_dt(), "event", NULL)),
    weight_character = base_args(with_col(rd_dt(), "w", "a")),
    weight_na = base_args(with_col(rd_dt(), "w", c(NA, rep(1, 11L)))),
    weight_inf = base_args(with_col(rd_dt(), "w", c(Inf, rep(1, 11L)))),
    weight_negative = base_args(with_col(rd_dt(), "w", c(-1, rep(1, 11L)))),
    event_na = base_args(with_col(rd_dt(), "event", c(NA, rep(0L, 11L)))),
    event_two = base_args(with_col(rd_dt(), "event", c(2L, rep(0L, 11L)))),
    n_boot_length = base_args(rd_dt(), n_boot = c(10L, 20L)),
    n_boot_character = base_args(rd_dt(), n_boot = "10"),
    n_boot_na = base_args(rd_dt(), n_boot = NA_real_),
    n_boot_zero = base_args(rd_dt(), n_boot = 0L),
    n_boot_fraction = base_args(rd_dt(), n_boot = 10.5),
    conf_length = base_args(rd_dt(), conf_level = c(0.9, 0.95)),
    conf_character = base_args(rd_dt(), conf_level = "0.95"),
    conf_na = base_args(rd_dt(), conf_level = NA_real_),
    conf_zero = base_args(rd_dt(), conf_level = 0),
    conf_one = base_args(rd_dt(), conf_level = 1),
    treatment_na = base_args(
      with_col(rd_dt(), "exposed", c(NA, rd_dt()$exposed[-1L]))
    ),
    treatment_two = base_args(
      with_col(rd_dt(), "exposed", c(2L, as.integer(rd_dt()$exposed[-1L])))
    ),
    treatment_character = base_args(
      with_col(rd_dt(), "exposed", as.character(rd_dt()$exposed))
    ),
    one_arm = base_args(with_col(rd_dt(), "exposed", TRUE)),
    no_intervention = base_args(with_col(rd_dt(), "exposed", FALSE)),
    trial_two_persons = base_args(dt_two_persons)
  )
  for (n in names(syn_ok)) {
    rd_call(reg(paste0("rd_syn_", n), "ok"), syn_ok[[n]])
  }
  for (n in names(syn_err)) {
    rd_call(reg(paste0("rd_syn_", n), "error"), syn_err[[n]])
  }
  # Reach of the branches, read from the saved items.
  rd_items <- items[startsWith(names(items), "rd_")]
  rd_values <- lapply(rd_items, function(z) z$value)
  rd_text <- unlist(lapply(rd_items, function(z) c(z$error)))
  status_seen <- unique(unlist(lapply(
    rd_values,
    function(v) {
      if (is.null(v)) {
        return(NULL)
      }
      return(v$list$interval_status)
    }
  )))
  for (s in c("ok", "spans null", "zero-event arm")) {
    if (!s %in% status_seen) {
      reach_fail("rd_status", paste("no item has interval_status", s))
    }
  }
  if (
    !any(vapply(
      rd_values,
      function(v) "mult_intervention" %in% names(v$attributes),
      TRUE
    ))
  ) {
    reach_fail("rd_keep_mult", "no item holds mult_intervention")
  }
  for (needle in c(
    "column(s) not found in data",
    "'event' column not found",
    "must be numeric, finite, non-missing and non-negative",
    "'event' must be a non-missing 0/1 indicator",
    "n_boot must be a positive integer",
    "conf_level must be a single number strictly between 0 and 1",
    "must not be missing",
    "requires a logical (or 0/1)",
    "both arms must be present",
    "must map to exactly one"
  )) {
    if (!any(grepl(needle, rd_text, fixed = TRUE))) {
      reach_fail("rd_errors", paste("no item holds", needle))
    }
  }

  # ---- .render_combined_forest_plot ----------------------------------------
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
  # The synthetic forest inputs: the branches no listed test reaches, built
  # from the first recorded call whose rows carry a group label.
  grouped <- Filter(
    function(a) any(!is.na(a$df$group_label) & nzchar(a$df$group_label)),
    rec$forest
  )
  if (!length(grouped)) {
    reach_fail("forest_synthetic", "no recorded call has grouped rows")
  }
  g0 <- grouped[[1L]]
  roles <- data.table::copy(g0$df)
  roles$outcome_role <- rep_len(
    c("primary", "secondary", "secondary", "other"),
    nrow(roles)
  )
  low <- data.table::copy(g0$df)
  low$lo[1L] <- 0.02
  low$irr[1L] <- 0.05
  none <- data.table::copy(g0$df)
  none$irr <- NA_real_
  syn_forest <- list(
    roles_title = utils::modifyList(
      g0,
      list(
        df = roles,
        role_headers = c(
          primary = "Primary outcome",
          secondary = "Secondary outcomes"
        ),
        title = "Synthetic title",
        desc_header = "Outcome",
        label_format = "{outcome_name} at {follow_up} weeks"
      )
    ),
    no_arm_labels = utils::modifyList(g0, list(arm_labels = NULL)),
    low_bound = utils::modifyList(g0, list(df = low)),
    none_plottable = utils::modifyList(g0, list(df = none))
  )
  forest_inputs <- c(
    stats::setNames(
      rec$forest,
      sprintf("forest_rec_%03d", seq_along(rec$forest))
    ),
    stats::setNames(syn_forest, paste0("forest_syn_", names(syn_forest)))
  )
  for (fx_name in names(forest_inputs)) {
    a <- forest_inputs[[fx_name]]
    for (n in c("df", "rd_lookup")) {
      if (data.table::is.data.table(a[[n]])) {
        a[[n]] <- data.table::copy(a[[n]])
      }
    }
    it <- run(do.call(ns$.render_combined_forest_plot, a))
    fx <- reg(
      fx_name,
      if (startsWith(fx_name, "forest_syn_") || !it$errored) "ok" else "error"
    )
    content <- if (it$errored) {
      NULL
    } else {
      list(
        height = it$raw$height,
        width = it$raw$width,
        text = clean(it$raw$text),
        plot = plot_content(it$raw$plot)
      )
    }
    put(
      paste0(fx, "__out"),
      list(
        value = content,
        error = it$error,
        printed = it$printed,
        conditions = it$conditions
      )
    )
    check(
      fx,
      it,
      !is.null(content) && length(content$plot$plots) > 0L
    )
  }
  # Reach of the forest branches, read from the saved items.
  fo <- Filter(
    Negate(is.null),
    lapply(items[startsWith(names(items), "forest_")], function(z) z$value)
  )
  if (!length(fo)) {
    reach_fail("forest", "no forest call returned")
  }
  n_plots <- vapply(fo, function(v) length(v$plot$plots), 1L)
  row_types <- unique(unlist(lapply(fo, function(v) v$text$list$row_type)))
  titled <- vapply(
    fo,
    function(v) {
      return(is.character(v$plot$annotation$list$title))
    },
    TRUE
  )
  cat(
    "FOREST_REACH plots",
    paste(sort(unique(n_plots)), collapse = ","),
    "row_types",
    paste(sort(row_types), collapse = ","),
    "titled",
    sum(titled),
    "\n"
  )
  if (!all(c(5L, 7L) %in% n_plots)) {
    reach_fail("forest_columns", "the 5- and the 7-panel layouts")
  }
  if (!all(c("data", "header", "subheader") %in% row_types)) {
    reach_fail("forest_rows", "data, header and subheader rows")
  }
  if (sum(titled) == 0L) {
    reach_fail("forest_title", "no call has a title")
  }
  # The scale of the right-hand panel: one call with limits set below 0.1,
  # and one call with the default breaks 0.5, 1 and 2.
  right_scales <- lapply(fo, function(v) {
    pl <- v$plot$plots
    return(pl[[length(pl)]]$scales)
  })
  x_limits_set <- vapply(
    right_scales,
    function(sc) {
      return(any(vapply(
        sc,
        function(z) {
          return("x" %in% z$list[[2L]] && !is.null(z$list[[4L]]))
        },
        TRUE
      )))
    },
    TRUE
  )
  if (!any(x_limits_set)) {
    reach_fail("forest_low_bound", "no call sets the x limits")
  }
  n_by <- table(unlist(registry))
  cat(
    "OUTCOMES",
    paste(names(n_by), n_by, collapse = " "),
    "\n"
  )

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
tmp <- tempfile("cc36_golden_p5_")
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
rec_file <- file.path(tmp, "recorded.qs2")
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
pre <- sub("^(rd_rec|rd_syn|forest_rec|forest_syn)_.*$", "\\1", all_names)
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
