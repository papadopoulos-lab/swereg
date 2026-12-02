# Usage: Rscript dev/cc36_golden_p8.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 8 of swereg #36 moves every RegistryStudy method out of the R6Class()
# call into RegistryStudy$set() calls. This script compares the outputs of
# baseline commit 168b9a45 with the outputs of the current tree. Each tree
# runs the same driver in its own Rscript process.
#
# The class shape. The driver records the sorted public and private method
# names, the formals and the body of each method, the active bindings, the
# non-function fields and the generator flags. A method body MUST be
# identical, because the methods move verbatim.
#
# The recorded inputs. A recorder process loads the baseline tree and runs
# the 33 test files of the phase list. It records the arguments and the
# object state of each direct call to a replayed method. A call from inside
# another traced method is not recorded. The calls come from two sources:
#   - "generator": R6 copies each method into each new object, so trace()
#     cannot reach a generator method by name. The recorder sets a tracer
#     call at the top of each method body with RegistryStudy$set(overwrite =
#     TRUE).
#   - "loaded": a study read from a file keeps the closures it was saved
#     with. The recorder calls trace() on qs2::qs_read(), which every loader
#     uses. For each RegistryStudy in the value, at any depth, it sets the
#     same tracer on that object's own method bindings, and it saves the
#     bytes of the file.
# The recorder prints RECORDED_FROM_GENERATOR and RECORDED_FROM_LOADED, and
# it exits 1 when RECORDED_FROM_LOADED is 0. Both drivers replay the same
# distinct inputs. A generator call runs on a new study that holds the
# recorded field values. A loaded call runs on the study that qs2_read()
# reads from the saved bytes, with the recorded field values.
#
# The replayed methods are 16 moved methods whose replay needs no file on
# disk, plus describe_codes(), summary_table() and print(). The four moved
# methods that need skeleton files get the synthetic fixtures below instead:
# load_skeleton_meta(), skeleton_pipeline_hashes(), assert_skeletons_consistent()
# and process_skeletons().
#
# The synthetic fixtures. The driver builds them as the phase tests build
# them, and it reads the 27.2.6 fixture of test-set_batches.R through
# qs2_read() and registrystudy_load(). Each fixture is registered with the
# outcome it MUST have, "ok" or "error".
#
# The recorded content: the return value, every printed line, every warning,
# message and error text, the study after the call, the path accessors, and
# every file under the study root. A file is recorded by its relative path
# and its content.
#   - An environment, an R6 object included, is recorded as every binding
#     it holds, sorted by name.
#   - A function is recorded in four parts: its body and its formals as
#     deparse() text after removeSource(), every attribute except srcref,
#     and its environment.
#   - An active binding is recorded as its function, and it is not read.
#   - An environment met a second time on the same item becomes
#     list(env_ref = <path of its first record>).
#   - A package namespace, a package environment, the global environment,
#     the base environment and the empty environment become
#     list(named_env = <name>).
#
# Placeholders. A placeholder stands for content that the script did not
# record: list(externalptr_at = <path>), list(read_error = <message>) for a
# qs2 file that qs2_read() cannot read, and the strings "<environment>",
# "<externalptr>", "<Workbook>" and "<unreadable...>". env_ref and named_env
# are not placeholders. The content of an env_ref is recorded at its path,
# and a named_env is a fixed environment of the R session. After both
# drivers finish, the script prints PLACEHOLDERS <n>, and it exits 1 when n
# is not 0.
#
# Recorded initialize calls. Each path argument moves under the replay root.
# A path under the recorder's temp directory keeps its place below that
# directory. Any other absolute path goes below <root>/outside, at the same
# relative place. Both drivers use the same mapping, and each item records
# it. For a path outside the temp directory, the driver lists the files
# under the original path before and after the call, and it exits 1 when the
# lists differ. The driver prints INIT_SKIPPED_OUTSIDE_TMP <n>, the count of
# recorded initialize inputs with no replay item, and it exits 1 when n is
# not 0.
#
# Masks: an absolute path under the per-process R temp directory becomes
# "<RTMP>", and a withr temp directory name under it becomes "<TMPDIR>". A
# POSIXct value becomes "<TIME>", and a printed date-time becomes "<TIME>".
# Nothing else is masked.
#
# The clock. The skeleton manifest holds a digest over the saved_at times of
# the batches. Two runs of the same tree gave two digests, so a mask on the
# time alone cannot make the digest equal. Each driver therefore replaces
# Sys.time() with a clock that starts at 2026-01-01 00:00:00 UTC and adds one
# second per call.
#
# Reach: a success fixture MUST return without an error. An error fixture
# MUST stop, and it never counts as reach. Each replayed method MUST have at
# least one replay that returned without an error. The driver prints
# FIXTURE_COVERAGE_OK <n fixtures>, or REACH_FAIL and exit 1. The verdict is
# GOLDEN_SAME <n items> and exit 0, or the name of each differing item and
# exit 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

REPLAYED <- c(
  "initialize",
  "check_version",
  "register_framework",
  "register_trim",
  "register_randvars",
  "code_registry_fingerprints",
  "randvars_hashes",
  "pipeline_identity",
  "adopt_runtime_state_from",
  "register_codes",
  "register_derived_codes",
  "apply_codes_to_skeleton",
  "set_ids",
  "set_batches",
  "set_matched_sets",
  "skeleton_meta_path",
  "describe_codes",
  "summary_table",
  "print"
)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, test_root, replayed, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  G <- asNamespace("swereg")$RegistryStudy
  rec <- new.env()
  rec$calls <- list()
  rec$loads <- list()
  rec$file <- ""
  rec$skipped <- 0L
  rec$n <- c(generator = 0L, loaded = 0L)
  rec$installed <- 0L
  # The non-function, non-active bindings of an environment.
  data_bindings <- function(env) {
    nm <- ls(env, all.names = TRUE)
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, env), TRUE)]
    nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = env)), TRUE)]
    return(mget(setdiff(nm, ".__enclos_env__"), envir = env))
  }
  # One recorded call. `src` is "generator" for a method of the baseline
  # generator, or "loaded" for a method of a study read from a file.
  assign(
    ".cc36_rec",
    function(method, fm, env, src = "generator", load = NULL, path = NULL) {
      nested <- any(vapply(
        sys.frames(),
        function(f) exists(".cc36_traced", envir = f, inherits = FALSE),
        logical(1)
      ))
      assign(".cc36_traced", TRUE, envir = env)
      if (nested) {
        return(invisible(NULL))
      }
      self <- get("self", envir = env)
      priv <- get("private", envir = env)
      a <- list()
      ex <- list()
      dirs <- list()
      for (nm in setdiff(fm, "...")) {
        if (eval(call("missing", as.name(nm)), env)) {
          next
        }
        v <- tryCatch(
          list(get(nm, envir = env)),
          error = function(e) NULL
        )
        if (is.null(v)) {
          rec$skipped <- rec$skipped + 1L
          return(invisible(NULL))
        }
        a[nm] <- v
        ex[[nm]] <- eval(call("substitute", as.name(nm)), env)
        if (grepl("_dir$", nm) && is.character(v[[1]])) {
          dirs[[nm]] <- list(
            exists = dir.exists(v[[1]]),
            parent = dir.exists(dirname(v[[1]]))
          )
        }
      }
      if (identical(src, "generator")) {
        pub <- names(G$public_fields)
        st <- mget(pub, envir = self)
        pst <- mget(names(G$private_fields), envir = priv)
      } else {
        st <- data_bindings(self)
        pst <- if (is.environment(priv)) data_bindings(priv) else list()
      }
      st[c(grep("_cp$", names(st), value = TRUE), "created_at")] <- NULL
      r <- tryCatch(
        serialize(
          list(
            source = src,
            load = load,
            path = path,
            method = method,
            args = a,
            exprs = ex,
            dirs = dirs,
            state = st,
            private = pst,
            file = rec$file
          ),
          NULL
        ),
        error = function(e) NULL
      )
      if (is.null(r)) {
        rec$skipped <- rec$skipped + 1L
      } else {
        rec$calls[[length(rec$calls) + 1L]] <- r
        rec$n[[src]] <- rec$n[[src]] + 1L
      }
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  # The tracer call set at the top of a method body. A worker process has no
  # .cc36_rec(), so the tracer does nothing there.
  tracer <- function(m, fm, src, load = NULL, path = NULL) {
    return(bquote(
      if (exists(".cc36_rec", envir = globalenv(), inherits = FALSE)) {
        get(".cc36_rec", envir = globalenv())(
          .(m),
          .(fm),
          environment(),
          .(src),
          .(load),
          .(path)
        )
      }
    ))
  }
  for (m in replayed) {
    f <- G$public_methods[[m]]
    if (is.null(f)) {
      stop("no public method ", m)
    }
    body(f) <- call("{", tracer(m, names(formals(f)), "generator"), body(f))
    G$set("public", m, f, overwrite = TRUE)
  }

  # A study read from a file keeps the method closures it was saved with, so
  # the generator tracer never sees its calls. Every file read goes through
  # qs2::qs_read(), which qs2_read(), registrystudy_load() and the tests call.
  # trace() on qs_read() finds each RegistryStudy in the value it returns, at
  # any depth of R6 fields and lists, and sets the same tracer on that
  # object's own method bindings. The file's bytes are saved, so a driver can
  # read the same file through qs2_read().
  find_studies <- function(x, path = character(), seen = list()) {
    if (inherits(x, "RegistryStudy")) {
      return(list(path))
    }
    out <- list()
    if (R6::is.R6(x)) {
      if (any(vapply(seen, identical, TRUE, x))) {
        return(out)
      }
      seen <- c(seen, list(x))
      for (n in sort(ls(x, all.names = TRUE))) {
        if (bindingIsActive(n, x) || n == ".__enclos_env__") {
          next
        }
        v <- get(n, envir = x)
        if (R6::is.R6(v) || (is.list(v) && !is.data.frame(v))) {
          out <- c(out, find_studies(v, c(path, n), seen))
        }
      }
    } else if (is.list(x) && !is.data.frame(x)) {
      for (i in seq_along(x)) {
        v <- x[[i]]
        if (R6::is.R6(v) || (is.list(v) && !is.data.frame(v))) {
          out <- c(out, find_studies(v, c(path, i), seen))
        }
      }
    }
    return(out)
  }
  install <- function(s, load, path) {
    for (m in sort(ls(s, all.names = TRUE))) {
      if (bindingIsActive(m, s) || m == ".__enclos_env__") {
        next
      }
      f <- get(m, envir = s)
      if (!is.function(f) || isTRUE(attr(f, "cc36"))) {
        next
      }
      body(f) <- call(
        "{",
        tracer(m, names(formals(f)), "loaded", load, path),
        body(f)
      )
      attr(f, "cc36") <- TRUE
      locked <- bindingIsLocked(m, s)
      if (locked) {
        unlockBinding(m, s)
      }
      assign(m, f, envir = s)
      if (locked) {
        lockBinding(m, s)
      }
    }
    rec$installed <- rec$installed + 1L
    return(invisible(NULL))
  }
  assign(
    ".cc36_loaded",
    function(obj, file) {
      paths <- find_studies(obj)
      if (!length(paths) || !is.character(file) || !file.exists(file)) {
        return(invisible(NULL))
      }
      bytes <- readBin(file, "raw", file.info(file)$size)
      id <- digest::digest(bytes, serialize = FALSE)
      rec$loads[[id]] <- bytes
      for (p in paths) {
        s <- obj
        for (k in p) {
          s <- s[[k]]
        }
        install(s, id, p)
      }
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  suppressMessages(trace(
    "qs_read",
    exit = quote(.cc36_loaded(returnValue(), file)),
    where = asNamespace("qs2"),
    print = FALSE
  ))

  fs <- Sys.glob(file.path(test_root, "test-*.R"))
  fs <- unique(c(
    basename(fs)[vapply(
      fs,
      function(f) {
        any(grepl("RegistryStudy", readLines(f, warn = FALSE), fixed = TRUE))
      },
      TRUE
    )],
    "test-vignette-methods.R",
    "test-n_workers_entry_points.R",
    "test-mirai_error_contract.R",
    "test-tte_stage.R"
  ))
  Sys.setenv(NOT_CRAN = "true")
  for (f in fs) {
    n0 <- rec$n
    rec$file <- f
    utils::capture.output(suppressWarnings(suppressMessages(
      testthat::test_file(file.path(test_root, f), reporter = "silent")
    )))
    cat(
      "RECORDED",
      f,
      "generator",
      rec$n[["generator"]] - n0[["generator"]],
      "loaded",
      rec$n[["loaded"]] - n0[["loaded"]],
      "\n"
    )
  }
  keys <- vapply(
    rec$calls,
    function(r) {
      x <- unserialize(r)
      x$file <- NULL
      return(rlang::hash(x))
    },
    ""
  )
  out <- rec$calls[!duplicated(keys)]
  src <- vapply(out, function(r) unserialize(r)$source, "")
  cat(
    "RECORDED_FILES",
    length(fs),
    "RECORDED_CALLS",
    length(rec$calls),
    "RECORDED_DISTINCT",
    length(out),
    "RECORDED_SKIPPED",
    rec$skipped,
    "\n"
  )
  cat(
    "RECORDED_FROM_GENERATOR",
    rec$n[["generator"]],
    "distinct",
    sum(src == "generator"),
    "\n"
  )
  cat(
    "RECORDED_FROM_LOADED",
    rec$n[["loaded"]],
    "distinct",
    sum(src == "loaded"),
    "studies_traced",
    rec$installed,
    "files",
    length(rec$loads),
    "\n"
  )
  if (rec$n[["loaded"]] == 0L) {
    cat("RECORDED_FROM_LOADED is 0\n")
    quit(status = 1L)
  }
  saveRDS(list(calls = out, loads = rec$loads), out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, test_root, rec_file, out_file, work) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  Sys.setenv(NOT_CRAN = "true")
  ns <- asNamespace("swereg")
  G <- ns$RegistryStudy
  rtmp <- normalizePath(tempdir())
  # Byte code is serialised with a closure, and the JIT compiles a closure
  # after its first calls. The driver turns the JIT off, so a saved object
  # holds no byte code.
  invisible(compiler::enableJIT(0L))
  # pkgload sets a srcref, with the source path and mtime, on every function
  # it loads. A saved R6 object serialises its methods, so that srcref
  # changes the size of a saved file from one tree to the other. An
  # installed package carries no srcref, so the driver removes it from each
  # R6 method.
  for (nm in ls(ns, all.names = TRUE)) {
    g <- get(nm, envir = ns)
    if (inherits(g, "R6ClassGenerator")) {
      for (slot in c("public_methods", "private_methods", "active")) {
        if (length(g[[slot]])) {
          g[[slot]] <- lapply(g[[slot]], utils::removeSource)
        }
      }
    }
  }
  clock <- new.env()
  clock$t <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  unlockBinding("Sys.time", baseenv())
  assign(
    "Sys.time",
    function() {
      clock$t <- clock$t + 1
      return(clock$t)
    },
    envir = baseenv()
  )
  lockBinding("Sys.time", baseenv())
  dir.create(work)

  # ---- Masks and content ---------------------------------------------------
  time_re <- "[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]+)?( [A-Z]{2,5})?"
  strip_chr <- function(s) {
    s <- gsub(rtmp, "<RTMP>", s, fixed = TRUE)
    s <- gsub("/tmp/Rtmp[A-Za-z0-9]+", "<RTMP>", s)
    s <- gsub("<RTMP>/file[0-9a-f]+", "<RTMP>/<TMPDIR>", s)
    return(gsub(time_re, "<TIME>", s))
  }
  # Content, as the header states. An active binding is recorded as its
  # function and is not read: reading it runs code, and several RegistryStudy
  # bindings resolve or create directories. as.list() reads active bindings,
  # so the bindings are read one by one. data.table's .internal.selfref
  # attribute is not recorded, because it holds no data.
  clean <- function(x) {
    st <- new.env()
    st$envs <- list()
    st$paths <- character()
    return(clean_at(x, "", st))
  }
  named_env <- function(x) {
    if (identical(x, globalenv())) {
      return("R_GlobalEnv")
    }
    if (identical(x, baseenv())) {
      return("base")
    }
    if (identical(x, emptyenv())) {
      return("R_EmptyEnv")
    }
    if (isNamespace(x)) {
      return(paste0("namespace:", getNamespaceName(x)))
    }
    nm <- environmentName(x)
    if (startsWith(nm, "package:")) {
      return(nm)
    }
    return(NULL)
  }
  clean_at <- function(x, path, st) {
    if (is.environment(x)) {
      nme <- named_env(x)
      if (!is.null(nme)) {
        return(list(named_env = nme))
      }
      for (i in seq_along(st$envs)) {
        if (identical(st$envs[[i]], x)) {
          return(list(env_ref = st$paths[[i]]))
        }
      }
      st$envs[[length(st$envs) + 1L]] <- x
      st$paths[[length(st$paths) + 1L]] <- path
      nm <- sort(ls(x, all.names = TRUE))
      vals <- lapply(nm, function(n) {
        p <- paste0(path, "/", n)
        if (bindingIsActive(n, x)) {
          f <- activeBindingFunction(n, x)
          return(list(active = clean_at(f, p, st)))
        }
        return(clean_at(get(n, envir = x), p, st))
      })
      at <- attributes(x)
      return(list(
        env = vals,
        names = nm,
        attributes = if (length(at)) clean_at(at, paste0(path, "@"), st)
      ))
    }
    if (inherits(x, "POSIXt")) {
      return("<TIME>")
    }
    if (is.primitive(x)) {
      return(list(fn_primitive = deparse(x)))
    }
    if (is.function(x)) {
      f <- utils::removeSource(x)
      at <- attributes(x)
      at$srcref <- NULL
      return(list(
        fn_body = strip_chr(deparse(body(f))),
        fn_formals = strip_chr(deparse(formals(f))),
        fn_attributes = if (length(at)) clean_at(at, paste0(path, "@"), st),
        fn_env = clean_at(environment(x), paste0(path, "<env>"), st)
      ))
    }
    if (inherits(x, "formula")) {
      return(strip_chr(deparse(x)))
    }
    if (typeof(x) == "externalptr") {
      return(list(externalptr_at = path))
    }
    if (is.language(x)) {
      return(deparse(x))
    }
    if (is.list(x)) {
      at <- attributes(x)
      nm <- names(x)
      y <- lapply(seq_along(x), function(i) {
        k <- if (is.null(nm) || !nzchar(nm[i])) i else nm[i]
        return(clean_at(.subset2(x, i), paste0(path, "/", k), st))
      })
      at$names <- NULL
      at$.internal.selfref <- NULL
      if (!length(at)) {
        return(list(list = y, names = nm))
      }
      return(list(
        list = y,
        names = nm,
        attributes = clean_at(at, paste0(path, "@"), st)
      ))
    }
    at <- attributes(x)
    if (is.character(x)) {
      x <- strip_chr(unclass(x))
    }
    if (!is.null(at)) {
      attributes(x) <- NULL
      return(list(value = x, attributes = clean_at(at, paste0(path, "@"), st)))
    }
    return(x)
  }
  # Every file under `root`, by relative path, with its content. A qs2 file
  # is read back through qs2_read(). A read that fails becomes
  # list(read_error = <message>), and it counts as a placeholder.
  files_of <- function(root) {
    fs <- sort(list.files(root, recursive = TRUE, all.files = TRUE))
    out <- lapply(fs, function(f) {
      p <- file.path(root, f)
      if (grepl("\\.qs2$", f)) {
        v <- tryCatch(ns$qs2_read(p), error = function(e) {
          structure(list(read_error = conditionMessage(e)), class = "cc36_read_error")
        })
        if (inherits(v, "cc36_read_error")) {
          return(list(read_error = strip_chr(v$read_error)))
        }
        return(clean(v))
      }
      return(strip_chr(readLines(p, warn = FALSE)))
    })
    names(out) <- fs
    return(out)
  }
  paths_of <- function(s) {
    return(clean(list(
      data_rawbatch_dir = s$data_rawbatch_dir,
      data_skeleton_dir = s$data_skeleton_dir,
      data_meta_dir = s$data_meta_dir,
      data_raw_dir = s$data_raw_dir,
      data_summaries_dir = s$data_summaries_dir,
      meta_file = s$meta_file,
      skeleton_files = s$skeleton_files,
      expected_skeleton_file_count = s$expected_skeleton_file_count,
      skeleton_meta_path_1 = s$skeleton_meta_path(1L)
    )))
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
      value = if (errored) NULL else clean(value),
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
    return(invisible(x))
  }

  # ---- The fixture registry -----------------------------------------------
  registry <- list()
  produced <- character()
  # Run one call on a registered fixture, check it against the outcome the
  # fixture MUST have, and save it. An error is never reach.
  call_fx <- function(fx, expect, expr) {
    if (!is.null(registry[[fx]])) {
      stop("duplicate fixture ", fx)
    }
    registry[[fx]] <<- expect
    it <- run(expr)
    put(fx, it)
    if (identical(expect, "ok") && it$errored) {
      reach_fail(fx, paste("errored:", it$error))
    }
    if (identical(expect, "error") && (!it$errored || !nzchar(it$error))) {
      reach_fail(fx, "did not stop")
    }
    produced <<- c(produced, fx)
    return(invisible(it))
  }
  # A fixture function gets an empty environment whose parent is the global
  # environment. Its environment is recorded with it, and the driver frame
  # holds the items, so a function made in that frame would record them.
  fx_fn <- function(f) {
    environment(f) <- new.env(parent = globalenv())
    return(f)
  }
  root_of <- function(tag) {
    d <- file.path(work, tag)
    dir.create(d, recursive = TRUE)
    return(d)
  }

  # ---- Class shape --------------------------------------------------------
  src <- function(f) utils::removeSource(f)
  pub <- G$public_methods
  prv <- G$private_methods
  put("shape_public_names", sort(names(pub)))
  put("shape_private_names", sort(names(prv)))
  put(
    "shape_public_formals",
    lapply(pub[sort(names(pub))], function(f) {
      deparse(formals(f))
    })
  )
  put(
    "shape_private_formals",
    lapply(prv[sort(names(prv))], function(f) {
      deparse(formals(f))
    })
  )
  put(
    "shape_public_bodies",
    lapply(pub[sort(names(pub))], function(f) {
      deparse(body(src(f)))
    })
  )
  put(
    "shape_private_bodies",
    lapply(prv[sort(names(prv))], function(f) {
      deparse(body(src(f)))
    })
  )
  put("shape_active_names", names(G$active))
  put("shape_active_bodies", lapply(G$active, function(f) deparse(src(f))))
  put("shape_public_fields", deparse(G$public_fields))
  put("shape_private_fields", deparse(G$private_fields))
  put(
    "shape_generator",
    list(
      classname = G$classname,
      cloneable = G$cloneable,
      lock_objects = G$lock_objects,
      lock_class = G$lock_class,
      portable = G$portable
    )
  )

  # ---- Replay of the recorded inputs --------------------------------------
  rec_all <- readRDS(rec_file)
  recorded <- rec_all$calls
  loads <- rec_all$loads
  rec_ok <- stats::setNames(integer(length(REPLAYED)), REPLAYED)
  n_src <- c(generator = 0L, loaded = 0L)
  ok_src <- c(generator = 0L, loaded = 0L)
  n_outside <- 0L
  for (k in seq_along(recorded)) {
    r <- unserialize(recorded[[k]])
    tag <- sprintf("rec_%04d_%s_%s", k, r$source, r$method)
    n_src[[r$source]] <- n_src[[r$source]] + 1L
    root <- root_of(tag)
    old_wd <- setwd(root)
    if (identical(r$method, "initialize")) {
      # Each recorded path moves under the replay root. A path under the
      # recorder's temp directory keeps its place below that directory. Any
      # other absolute path goes below <root>/outside, at the same relative
      # place, so the replay never writes outside the temp root. A directory
      # and a parent that existed at the call exist here too. The item
      # records the mapping. For each path outside the temp directory, the
      # driver lists the files under the original path before and after the
      # call, and the two lists MUST be equal.
      a <- r$args
      mapping <- list()
      outside <- character()
      for (nm in grep("_dir$", names(a), value = TRUE)) {
        p <- a[[nm]]
        if (!is.character(p)) {
          next
        }
        inside <- grepl("^/tmp/Rtmp[A-Za-z0-9]+/", p)
        q <- p
        q[inside] <- sub("^/tmp/Rtmp[A-Za-z0-9]+/", paste0(root, "/"), p[inside])
        q[!inside] <- ifelse(
          startsWith(p[!inside], "/"),
          paste0(root, "/outside", p[!inside]),
          file.path(root, p[!inside])
        )
        outside <- c(outside, p[!inside])
        ex <- r$dirs[[nm]]
        for (i in seq_along(q)) {
          if (isTRUE(ex$parent[i])) {
            dir.create(dirname(q[i]), recursive = TRUE, showWarnings = FALSE)
          }
          if (isTRUE(ex$exists[i])) {
            dir.create(q[i], recursive = TRUE, showWarnings = FALSE)
          }
        }
        mapping[[nm]] <- list(
          from = strip_chr(p),
          to = strip_chr(q),
          outside = !inside
        )
        a[[nm]] <- q
      }
      list_outside <- function(paths) {
        out <- lapply(unique(paths), function(p) {
          return(list(
            exists = file.exists(p),
            files = sort(list.files(p, recursive = TRUE, all.files = TRUE))
          ))
        })
        names(out) <- unique(paths)
        return(out)
      }
      before <- list_outside(outside)
      s <- NULL
      it <- run(s <- do.call(G$new, a))
      it$mapping <- mapping
      it$fields <- if (R6::is.R6(s)) clean(s)
      it$paths <- if (R6::is.R6(s)) run(paths_of(s))
      after <- list_outside(outside)
      if (length(outside)) {
        n_outside <- n_outside + 1L
        it$outside_before <- before
        it$outside_after <- after
        cat(
          "OUTSIDE_PATHS", tag, paste(names(before), collapse = " "),
          "BEFORE", paste(vapply(before, function(z) {
            paste0("exists=", z$exists, ",files=", length(z$files))
          }, ""), collapse = " "),
          "AFTER", paste(vapply(after, function(z) {
            paste0("exists=", z$exists, ",files=", length(z$files))
          }, ""), collapse = " "),
          "\n"
        )
        if (!identical(before, after)) {
          reach_fail(tag, "the replay changed a path outside the temp root")
        }
      }
    } else {
      it_load <- NULL
      if (identical(r$source, "loaded")) {
        # A study read from a file: write the recorded bytes, read them
        # through qs2_read(), and take the study at its recorded path. Its
        # directories move under the replay root, as for a new study.
        lf <- file.path(root, "loaded.qs2")
        writeBin(loads[[r$load]], lf)
        obj <- NULL
        it_load <- run(obj <- ns$qs2_read(lf))
        if (it_load$errored) {
          it <- list(load = it_load, errored = TRUE)
          it$files <- files_of(root)
          setwd(old_wd)
          put(tag, it)
          next
        }
        s <- obj
        for (key in r$path) {
          s <- s[[key]]
        }
        for (cp in c("data_rawbatch_cp", "data_skeleton_cp", "data_meta_cp")) {
          if (exists(cp, envir = s, inherits = FALSE)) {
            assign(
              cp,
              ns$CandidatePath$new(
                file.path(root, "rb"),
                sub("_cp$", "_dir", cp)
              ),
              envir = s
            )
          }
        }
        for (cp in c("data_raw_cp", "data_summaries_cp")) {
          if (exists(cp, envir = s, inherits = FALSE)) {
            assign(cp, NULL, envir = s)
          }
        }
      } else {
        s <- G$new(data_rawbatch_dir = file.path(root, "rb"))
      }
      for (nm in names(r$state)) {
        assign(nm, r$state[[nm]], envir = s)
      }
      pe <- s$.__enclos_env__$private
      for (nm in names(r$private)) {
        assign(nm, r$private[[nm]], envir = pe)
      }
      # Each argument is a variable in `e`, under the name the test wrote
      # where that was a name, so substitute() sees the same symbol.
      e <- new.env(parent = globalenv())
      e$.cc36_s <- s
      cl <- list(call("$", as.name(".cc36_s"), as.name(r$method)))
      for (nm in names(r$args)) {
        ex <- r$exprs[[nm]]
        sym <- if (is.name(ex)) as.character(ex) else paste0(".cc36_a_", nm)
        assign(sym, r$args[[nm]], envir = e)
        cl[[nm]] <- as.name(sym)
      }
      if (
        identical(r$method, "register_codes") &&
          is.null(r$args$label) &&
          !is.name(r$exprs$fn)
      ) {
        e$.cc36_label <- deparse(r$exprs$fn)
        cl$label <- as.name(".cc36_label")
      }
      it <- run(eval(as.call(cl), e))
      it$load <- it_load
      it$fields <- clean(s)
      it$args_after <- clean(mget(
        setdiff(ls(e, all.names = TRUE), ".cc36_s"),
        envir = e
      ))
    }
    it$files <- files_of(root)
    setwd(old_wd)
    put(tag, it)
    if (!it$errored) {
      rec_ok[[r$method]] <- rec_ok[[r$method]] + 1L
      ok_src[[r$source]] <- ok_src[[r$source]] + 1L
    }
  }
  cat(
    "REPLAYED_FROM_GENERATOR",
    n_src[["generator"]],
    "ok",
    ok_src[["generator"]],
    "REPLAYED_FROM_LOADED",
    n_src[["loaded"]],
    "ok",
    ok_src[["loaded"]],
    "\n"
  )
  if (ok_src[["loaded"]] == 0L) {
    reach_fail("replay", "no successful replay of a call on a loaded study")
  }
  # Every recorded initialize input MUST have a replay item.
  n_init <- sum(vapply(recorded, function(z) {
    identical(unserialize(z)$method, "initialize")
  }, TRUE))
  n_init_items <- sum(grepl("_initialize$", names(items)) & startsWith(names(items), "rec_"))
  n_skip_init <- n_init - n_init_items
  cat(
    "REPLAYED",
    length(recorded),
    "INIT_SKIPPED_OUTSIDE_TMP",
    n_skip_init,
    "INIT_REPLAYED_WITH_OUTSIDE_PATHS",
    n_outside,
    "\n"
  )
  if (n_skip_init != 0L) {
    reach_fail("replay", "an initialize input was not replayed")
  }
  cat("REPLAY_OK", paste(names(rec_ok), rec_ok, collapse = " "), "\n")
  if (any(rec_ok == 0L)) {
    reach_fail(
      "replay",
      paste(
        "no successful replay of",
        paste(names(rec_ok)[rec_ok == 0L], collapse = ", ")
      )
    )
  }

  # ---- The fixtures of the phase tests ------------------------------------
  # The 27.2.6 framework, the saved store and the fresh study of
  # test-set_batches.R, taken from that file so that they stay identical.
  sb <- parse(file.path(test_root, "test-set_batches.R"), keep.source = FALSE)
  for (ex in sb) {
    if (
      is.call(ex) &&
        identical(ex[[1]], as.name("<-")) &&
        as.character(ex[[2]]) %in%
          c(".sb_fixture_framework", ".sb_saved_store", ".sb_fresh")
    ) {
      eval(ex, globalenv())
    }
  }
  stopifnot(
    exists(".sb_fixture_framework", envir = globalenv()),
    exists(".sb_saved_store", envir = globalenv()),
    exists(".sb_fresh", envir = globalenv())
  )
  fixture <- file.path(test_root, "fixtures", "registrystudy_27_2_6")
  copy_fixture <- function(tag) {
    d <- root_of(tag)
    file.copy(list.files(fixture, full.names = TRUE), d, copy.date = TRUE)
    return(d)
  }

  # A fresh study with the defaults.
  d <- root_of("f_defaults")
  s <- NULL
  call_fx("f_defaults_new", "ok", s <- G$new(data_rawbatch_dir = d))
  call_fx("f_defaults_fields", "ok", clean(s))
  call_fx("f_defaults_paths", "ok", paths_of(s))
  call_fx("f_defaults_print", "ok", print(s))
  call_fx("f_defaults_describe", "ok", s$describe_codes())
  call_fx("f_defaults_summary_table", "ok", s$summary_table())
  call_fx("f_defaults_check_version", "ok", s$check_version())
  call_fx("f_defaults_fingerprints", "ok", s$code_registry_fingerprints())
  call_fx("f_defaults_randvars_hashes", "ok", s$randvars_hashes())
  call_fx("f_defaults_identity", "ok", s$pipeline_identity())
  call_fx("f_defaults_summary", "ok", s$summary)
  call_fx("f_defaults_hashes", "ok", s$skeleton_pipeline_hashes())
  call_fx("f_defaults_err_consistent", "error", s$assert_skeletons_consistent())
  call_fx("f_defaults_meta_missing", "ok", s$load_skeleton_meta(1L))
  call_fx("f_defaults_files", "ok", files_of(d))

  # Every directory argument, as the print and meta_file tests pass them.
  d <- root_of("f_dirs")
  for (sub in c("rb", "sk", "meta", "raw", "sum")) {
    dir.create(file.path(d, sub))
  }
  call_fx(
    "f_dirs_new",
    "ok",
    s <- G$new(
      data_rawbatch_dir = c(file.path(d, "rb"), file.path(d, "rb2")),
      group_names = c("grp1", "grp2"),
      data_skeleton_dir = file.path(d, "sk"),
      data_meta_dir = file.path(d, "meta"),
      data_raw_dir = c("/nonexistent/path", file.path(d, "raw")),
      data_summaries_dir = file.path(d, "sum"),
      batch_size = 2L,
      seed = 7L,
      id_col = "id",
      population_by_specs = list(c("saab", "age"))
    )
  )
  call_fx("f_dirs_fields", "ok", clean(s))
  call_fx("f_dirs_paths", "ok", paths_of(s))
  call_fx("f_dirs_print", "ok", print(s))
  call_fx("f_dirs_set_ids", "ok", s$set_ids(c(5:1, 3L, 9L)))
  call_fx("f_dirs_after_set_ids", "ok", clean(s))
  call_fx("f_dirs_print_ids", "ok", print(s))

  # The code registry of the describe_codes and print tests, a derived entry
  # and the registration errors.
  d <- root_of("f_codes")
  s <- G$new(data_rawbatch_dir = d)
  call_fx(
    "f_codes_diag",
    "ok",
    s$register_codes(
      codes = list("stroke_any" = c("I60", "I61", "I63")),
      fn = add_diagnoses,
      groups = list(
        ov = "outpatient",
        sv = "inpatient",
        dors = "dors",
        can = "cancer"
      ),
      combine_as = "osdc"
    )
  )
  call_fx(
    "f_codes_rx",
    "ok",
    s$register_codes(
      codes = list("rx_c10aa" = c("C10AA")),
      fn = add_rx,
      fn_args = list(source = "atc"),
      groups = list("lmed")
    )
  )
  call_fx(
    "f_codes_op",
    "ok",
    s$register_codes(
      codes = list("op_hysterectomy" = c("LCD", "LCC")),
      fn = add_operations,
      groups = list(c("inpatient", "outpatient")),
      label = "operations"
    )
  )
  call_fx(
    "f_codes_derived",
    "ok",
    s$register_derived_codes(
      codes = list(cvd = c("stroke_any")),
      from = c("osdc"),
      as = "derived"
    )
  )
  call_fx(
    "f_codes_err_group",
    "error",
    s$register_codes(
      codes = list("x_any" = "X"),
      fn = add_diagnoses,
      groups = list("nogroup")
    )
  )
  call_fx(
    "f_codes_err_clash",
    "error",
    s$register_codes(
      codes = list("rx_c10aa" = c("C10AA")),
      fn = add_rx,
      fn_args = list(source = "atc"),
      groups = list("lmed")
    )
  )
  call_fx(
    "f_codes_err_derived",
    "error",
    s$register_derived_codes(codes = list(), from = "osdc", as = "x")
  )
  call_fx("f_codes_fields", "ok", clean(s))
  call_fx("f_codes_describe", "ok", s$describe_codes())
  call_fx("f_codes_summary_table", "ok", s$summary_table())
  call_fx("f_codes_print", "ok", print(s))
  call_fx("f_codes_fingerprints", "ok", s$code_registry_fingerprints())
  call_fx("f_codes_identity", "ok", s$pipeline_identity())
  sk <- create_skeleton(1:3, 2019L, "2020-04")
  bd <- list(
    lmed = data.table::data.table(
      lopnr = c(1L, 2L),
      atc = c("C10AA01", "A10"),
      edatum = as.Date(c("2020-01-01", "2020-01-08")),
      fddd = c(30, 30)
    )
  )
  s_rx <- G$new(data_rawbatch_dir = root_of("f_apply"), group_names = "lmed")
  s_rx$register_codes(
    codes = list("rx_c10aa" = c("C10AA")),
    fn = add_rx,
    fn_args = list(source = "atc"),
    groups = list("lmed")
  )
  call_fx("f_apply", "ok", s_rx$apply_codes_to_skeleton(sk, bd))
  call_fx("f_apply_skeleton_after", "ok", sk)

  # Registration, version and validation errors.
  d <- root_of("f_err")
  s <- G$new(data_rawbatch_dir = d)
  fw <- fx_fn(function(batch_data, config) data.table::data.table(id = 1:3))
  call_fx("f_err_framework", "error", s$register_framework("not a function"))
  call_fx("f_framework_ok", "ok", s$register_framework(fw))
  call_fx(
    "f_trim_ok",
    "ok",
    s$register_trim(fx_fn(function(skeleton, batch_data, config) skeleton))
  )
  call_fx(
    "f_err_trim_twice",
    "error",
    s$register_trim(fx_fn(function(skeleton, batch_data, config) skeleton))
  )
  call_fx(
    "f_randvars_ok",
    "ok",
    s$register_randvars("step_a", fx_fn(function(skeleton, batch_data, config) NULL))
  )
  call_fx(
    "f_err_randvars_dup",
    "error",
    s$register_randvars("step_a", fx_fn(function(skeleton, batch_data, config) NULL))
  )
  call_fx(
    "f_err_randvars_name",
    "error",
    s$register_randvars("", fx_fn(function(skeleton, batch_data, config) NULL))
  )
  call_fx(
    "f_err_randvars_names",
    "error",
    s$register_randvars(c("a", "b"), fx_fn(function(skeleton, batch_data, config) {
      NULL
    }))
  )
  call_fx(
    "f_err_hashes_fields",
    "ok",
    list(clean(s), s$randvars_hashes(), s$pipeline_identity())
  )
  call_fx("f_err_adopt", "error", s$adopt_runtime_state_from(list()))
  call_fx("f_err_batches_type", "error", s$set_batches("x"))
  call_fx("f_err_batches_empty", "error", s$set_batches(list(1:3, integer())))
  call_fx("f_err_batches_dup", "error", s$set_batches(list(c(1L, 1L, 2L))))
  call_fx("f_err_process_workers", "error", s$process_skeletons(n_workers = 0L))
  call_fx("f_err_readonly", "error", s$data_rawbatch_dir <- "x")
  call_fx(
    "f_err_init_specs",
    "error",
    G$new(data_rawbatch_dir = root_of("f_err_specs"), population_by_specs = "x")
  )
  s0 <- G$new(data_rawbatch_dir = root_of("f_err_noframework"))
  call_fx(
    "f_err_process_noframework",
    "error",
    s0$process_skeletons(n_workers = 1L)
  )
  assign(".schema_version", 0L, envir = s0$.__enclos_env__$private)
  call_fx("f_err_check_version", "error", s0$check_version())

  # Matched sets on an empty store.
  d <- root_of("f_matched")
  s <- G$new(data_rawbatch_dir = d, group_names = "persons", batch_size = 3L)
  roster <- data.table::data.table(
    lopnr = c(1:6, 2L),
    set_id = c("a", "a", "a", "b", "b", "b", "c"),
    role = c("case", "ctrl", "ctrl", "case", "ctrl", "ctrl", "case"),
    skeleton_id = 11:17
  )
  call_fx(
    "f_matched_set",
    "ok",
    s$set_matched_sets(roster, sets_per_batch = 2L)
  )
  call_fx("f_matched_fields", "ok", clean(s))
  call_fx("f_matched_print", "ok", print(s))
  call_fx(
    "f_matched_err_sets",
    "error",
    s$set_matched_sets(roster, sets_per_batch = 0L)
  )
  call_fx("f_batches_ok", "ok", s$set_batches(list(c(3L, 1L), c(2L, 1L))))
  call_fx("f_batches_fields", "ok", clean(s))

  # The process_skeletons fixtures of test-registrystudy.R: the population
  # framework and two randvars steps, run in one process.
  d <- root_of("f_pipe")
  s <- G$new(
    data_rawbatch_dir = d,
    group_names = c("grp1"),
    batch_size = 3L,
    population_by_specs = list(c("saab", "age"))
  )
  s$set_ids(1:6)
  utils::capture.output(s$save_rawbatch(
    "grp1",
    data.table::data.table(lopnr = 1:6, val = letters[1:6])
  ))
  s$register_framework(fx_fn(function(batch_data, config) {
    ids <- batch_data[["grp1"]]$lopnr
    data.table::rbindlist(list(
      data.table::data.table(
        id = ids,
        isoyear = 2000L,
        isoyearweek = "2000-**",
        is_isoyear = TRUE,
        personyears = 1,
        saab = c("Male", "Female", "Male")[seq_along(ids)],
        age = c(25L, 30L, 25L)[seq_along(ids)]
      ),
      data.table::data.table(
        id = rep(ids, each = 3L),
        isoyear = 2020L,
        isoyearweek = rep(c("2020-01", "2020-02", "2020-03"), length(ids)),
        is_isoyear = FALSE,
        personyears = 1 / 52.25,
        saab = rep(c("Male", "Female", "Male")[seq_along(ids)], each = 3L),
        age = rep(c(45L, 50L, 45L)[seq_along(ids)], each = 3L)
      )
    ))
  }))
  s$register_randvars(
    "add_flag",
    fx_fn(function(skeleton, batch_data, config) {
      skeleton[, flag := TRUE]
      invisible(skeleton)
    })
  )
  call_fx("f_pipe_process", "ok", s$process_skeletons(n_workers = 1L))
  if (is.null(s$skeleton_manifest) || length(s$skeleton_files) != 2L) {
    reach_fail("f_pipe_process", "no manifest, or not 2 skeleton files")
  }
  call_fx("f_pipe_fields", "ok", clean(s))
  call_fx("f_pipe_paths", "ok", paths_of(s))
  call_fx("f_pipe_files", "ok", files_of(d))
  call_fx("f_pipe_hashes", "ok", s$skeleton_pipeline_hashes())
  call_fx(
    "f_pipe_hashes_subset",
    "ok",
    s$skeleton_pipeline_hashes(files = s$skeleton_files[1L])
  )
  call_fx("f_pipe_consistent", "ok", s$assert_skeletons_consistent())
  call_fx("f_pipe_meta_1", "ok", s$load_skeleton_meta(1L))
  call_fx("f_pipe_meta_9", "ok", s$load_skeleton_meta(9L))
  call_fx("f_pipe_meta_path", "ok", s$skeleton_meta_path(2L))
  call_fx("f_pipe_population", "ok", s$population(by = c("age", "saab")))
  call_fx("f_pipe_err_population", "error", s$population(by = "isoyear"))
  call_fx("f_pipe_summary", "ok", s$summary)
  call_fx("f_pipe_print", "ok", print(s))
  call_fx("f_pipe_summary_table", "ok", s$summary_table())
  call_fx("f_pipe_rerun", "ok", s$process_skeletons(n_workers = 1L))
  call_fx("f_pipe_rerun_files", "ok", files_of(d))
  s$register_randvars(
    "add_two",
    fx_fn(function(skeleton, batch_data, config) {
      skeleton[, two := 2L]
      invisible(skeleton)
    })
  )
  call_fx(
    "f_pipe_subset",
    "ok",
    s$process_skeletons(batches = 1L, n_workers = 1L)
  )
  call_fx("f_pipe_subset_files", "ok", files_of(d))
  call_fx("f_pipe_err_consistent", "error", s$assert_skeletons_consistent())
  call_fx("f_pipe_hashes_mixed", "ok", s$skeleton_pipeline_hashes())

  # The 27.2.6 study, loaded through the real loaders.
  call_fx(
    "fx_loaded",
    "ok",
    ns$qs2_read(file.path(fixture, "registrystudy.qs2"))
  )
  call_fx("fx_loaded_registrystudy_load", "ok", registrystudy_load(fixture))
  old <- ns$qs2_read(file.path(fixture, "registrystudy.qs2"))

  # Path 1 of test-set_batches.R: adopt the runtime state of the 27.2.6 study.
  d <- copy_fixture("fx_adopt")
  s <- G$new(data_rawbatch_dir = d, group_names = "grp1", batch_size = 3L)
  s$register_framework(.sb_fixture_framework)
  call_fx(
    "fx_adopt",
    "ok",
    s$adopt_runtime_state_from(ns$qs2_read(file.path(d, "registrystudy.qs2")))
  )
  call_fx("fx_adopt_fields", "ok", clean(s))
  call_fx("fx_adopt_hashes", "ok", s$skeleton_pipeline_hashes())
  call_fx("fx_adopt_process", "ok", s$process_skeletons(n_workers = 1L))
  call_fx("fx_adopt_after", "ok", clean(s))
  call_fx("fx_adopt_files", "ok", files_of(d))

  # Path 2: no adopt; set_ids() rebuilds the composition.
  d <- copy_fixture("fx_set_ids")
  s <- G$new(data_rawbatch_dir = d, group_names = "grp1", batch_size = 3L)
  s$register_framework(.sb_fixture_framework)
  call_fx("fx_set_ids", "ok", s$set_ids(1:6))
  call_fx("fx_set_ids_fields", "ok", clean(s))
  call_fx("fx_set_ids_process", "ok", s$process_skeletons(n_workers = 1L))
  call_fx("fx_set_ids_files", "ok", files_of(d))

  # set_batches() with the 27.2.6 composition writes the 27.2.6 rawbatches.
  d <- root_of("fx_set_batches")
  s <- G$new(data_rawbatch_dir = d, group_names = "grp1", batch_size = 3L)
  call_fx("fx_set_batches", "ok", s$set_batches(unname(old$batch_id_list)))
  call_fx(
    "fx_set_batches_save",
    "ok",
    s$save_rawbatch(
      "grp1",
      data.table::data.table(lopnr = 1:6, val = letters[1:6])
    )
  )
  call_fx("fx_set_batches_files", "ok", files_of(d))

  # The guard of a fresh study (test-set_batches.R).
  env <- environment()
  dsb <- .sb_saved_store(list(1:3, 4:6), env = env)
  f <- .sb_fresh(dsb)
  call_fx("g_err_set_batches", "error", f$set_batches(list(1:2, 3:6)))
  call_fx("g_err_set_ids", "error", f$set_ids(1:6))
  call_fx(
    "g_err_set_matched_sets",
    "error",
    f$set_matched_sets(
      data.table::data.table(
        lopnr = 1:6,
        set_id = c("a", "a", "a", "b", "b", "b"),
        role = "case",
        skeleton_id = 11:16
      ),
      sets_per_batch = 1L
    )
  )
  call_fx("g_failed_fields", "ok", clean(f))
  call_fx("g_accept", "ok", f$set_batches(list(1:3, 4:6)))
  call_fx("g_accept_fields", "ok", clean(f))
  dsb2 <- .sb_saved_store(list(1:3, 4:6), meta = FALSE, env = env)
  f2 <- .sb_fresh(dsb2)
  call_fx("g_err_no_meta", "error", f2$set_batches(list(1:3, 4:6)))

  # ---- Reach and coverage ---------------------------------------------------
  must_hold <- list(
    f_pipe_files = c(
      "skeleton_00001.qs2",
      "skeleton_00002.qs2",
      "meta_00001.qs2",
      "summary.qs2",
      "registrystudy.qs2"
    ),
    fx_adopt_files = c("skeleton_00001.qs2", "registrystudy.qs2"),
    fx_set_batches_files = c(
      "00001_rawbatch_grp1.qs2",
      "00002_rawbatch_grp1.qs2"
    )
  )
  for (fx in names(must_hold)) {
    miss <- setdiff(must_hold[[fx]], items[[fx]]$value$names)
    if (length(miss)) {
      reach_fail(fx, paste("missing files:", paste(miss, collapse = ", ")))
    }
  }
  n_by <- table(unlist(registry))
  cat("OUTCOMES", paste(names(n_by), n_by, collapse = " "), "\n")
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
  for (nm in names(items)) {
    it <- list(items[[nm]])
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
        nm,
        " holds an environment, a pointer, a function or a formula"
      )
    }
  }
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- Three processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_p8_")
dir.create(tmp)
base_root <- file.path(tmp, "base")
dir.create(base_root)
st <- system2(
  "sh",
  c(
    "-c",
    shQuote(sprintf(
      "git -C %s archive 168b9a45 | tar -x -C %s 2>/dev/null",
      shQuote(repo),
      shQuote(base_root)
    ))
  )
)
stopifnot(file.exists(file.path(base_root, "DESCRIPTION")))

script <- function(fn_name, fn, call) {
  path <- file.path(tmp, paste0(fn_name, ".R"))
  writeLines(
    c(
      paste("REPLAYED <-", paste(deparse(REPLAYED), collapse = "\n")),
      paste(fn_name, "<-", paste(deparse(fn), collapse = "\n")),
      "a <- commandArgs(TRUE)",
      call
    ),
    path
  )
  return(path)
}
rec_r <- script("recorder", recorder, "recorder(a[1], a[2], REPLAYED, a[3])")
drv_r <- script("driver", driver, "driver(a[1], a[2], a[3], a[4], a[5])")
rscript <- file.path(R.home("bin"), "Rscript")
# Every process reads the test files of the current tree, so the fixtures are
# the same and only the package code differs. The recorder runs the baseline
# package.
test_root <- file.path(current, "tests", "testthat")
rec_file <- file.path(tmp, "recorded.rds")
# CC36_P8_REC, for development only: a recorded file to reuse, or the path
# to save a new one to. The discriminator runs without it.
reuse <- Sys.getenv("CC36_P8_REC")
if (nzchar(reuse) && file.exists(reuse)) {
  file.copy(reuse, rec_file)
  cat("RECORDED_REUSED", reuse, "\n")
} else {
  st <- system2(
    rscript,
    c(shQuote(rec_r), shQuote(base_root), shQuote(test_root), shQuote(rec_file))
  )
  if (st != 0L || !file.exists(rec_file)) {
    cat("RECORDER_FAILED\n")
    quit(status = 1L)
  }
  if (nzchar(reuse)) {
    file.copy(rec_file, reuse)
  }
}
out <- c(base = file.path(tmp, "base.qs2"), now = file.path(tmp, "now.qs2"))
# Both drivers write under the same work directory, one after the other. A
# saved study holds its paths, so the size of a saved file depends on them.
work <- file.path(tmp, "work")
roots <- c(base = base_root, now = current)
for (k in names(out)) {
  st <- system2(
    rscript,
    c(
      shQuote(drv_r),
      shQuote(roots[[k]]),
      shQuote(test_root),
      shQuote(rec_file),
      shQuote(out[[k]]),
      shQuote(work)
    )
  )
  if (nzchar(Sys.getenv("CC36_P8_KEEP"))) {
    kd <- file.path(Sys.getenv("CC36_P8_KEEP"), k)
    dir.create(kd, showWarnings = FALSE)
    file.copy(file.path(work, "f_pipe"), kd, recursive = TRUE)
  }
  unlink(work, recursive = TRUE)
  if (st != 0L || !file.exists(out[[k]])) {
    cat("DRIVER_FAILED", k, "\n")
    quit(status = 1L)
  }
}
b <- qs2::qs_read(out[["base"]])
n <- qs2::qs_read(out[["now"]])
keep <- Sys.getenv("CC36_P8_KEEP")
if (nzchar(keep)) {
  file.copy(out, keep, overwrite = TRUE)
}
unlink(tmp, recursive = TRUE)
if (!identical(b$registry, n$registry)) {
  cat("GOLDEN_DIFFERS:\n  registry\n")
  quit(status = 1L)
}
b <- b$items
n <- n$items
# Every placeholder left in the saved items of both runs: an external
# pointer, a package or system environment recorded by name, a qs2 file that
# could not be read, and the placeholder strings of earlier scripts.
ph_paths <- character()
count_ph <- function(x, path) {
  if (is.character(x)) {
    hit <- !is.na(x) &
      (x %in% c("<environment>", "<externalptr>", "<Workbook>") |
        startsWith(x, "<unreadable"))
    if (any(hit)) {
      ph_paths <<- c(ph_paths, rep(path, sum(hit)))
    }
    return(invisible(NULL))
  }
  if (is.list(x)) {
    nm <- names(x)
    for (i in seq_along(x)) {
      k <- if (is.null(nm) || !nzchar(nm[i])) as.character(i) else nm[i]
      if (k %in% c("externalptr_at", "read_error")) {
        ph_paths <<- c(ph_paths, paste0(path, "/", k, "=", paste(x[[i]], collapse = " ")))
        next
      }
      count_ph(x[[i]], paste0(path, "/", k))
    }
  }
  return(invisible(NULL))
}
for (side in c("base", "now")) {
  items_side <- if (side == "base") b else n
  for (k in names(items_side)) {
    count_ph(items_side[[k]], paste0(side, ":", k))
  }
}
cat("PLACEHOLDERS", length(ph_paths), "\n")
if (length(ph_paths)) {
  cat("PLACEHOLDER_AT:", utils::head(unique(ph_paths), 20), sep = "\n  ")
  cat("\n")
  quit(status = 1L)
}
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
pre <- sub("^(shape|rec|f|fx|g)_.*$", "\\1", all_names)
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
