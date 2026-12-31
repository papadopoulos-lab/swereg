# A plan with a sequential and a clone-censor-weight enrollment, from two
# skeleton files to s3.

# `n` women over 156 weeks from 2018-01. A third start treatment in weeks 10 to
# 50. `rd_x` changes over time, raises the hazard of a stop, of a start among the
# others, of loss, of death and of both outcomes, and is sometimes missing. Two
# women have a rare condition.
cst_skeleton <- function(n = 700L, seed = 1L) {
  set.seed(seed)
  calendar <- cstime::dates_by_isoyearweek$isoyearweek
  calendar <- calendar[which(calendar == "2018-01") + 0:155]
  starter <- seq_len(n) %% 3L == 0L
  start <- ifelse(starter, 9L + sample(41L, n, TRUE), 1000L)
  x <- stats::rbinom(n, 1, 0.5)
  age <- stats::runif(n, 50, 60)
  on <- rep(FALSE, n)
  gone <- rep(FALSE, n)
  hit <- function(p) stats::runif(n) < p
  weeks <- list()
  for (week in seq_along(calendar)) {
    begins <- week == start | (!starter & week > 60L & hit(0.002 + 0.004 * x))
    on <- (on & !hit(0.015 + 0.03 * x)) | begins
    dead <- hit(0.0005 + 0.001 * x)
    weeks[[week]] <- data.table::data.table(
      id = seq_len(n),
      isoyearweek = calendar[week],
      isoyear = as.integer(substr(calendar[week], 1L, 4L)),
      is_isoyear = FALSE,
      rd_tx = ifelse(on, "treated", "control"),
      rd_x = ifelse(hit(0.02), NA, x),
      rd_age_continuous = age,
      osd_a = hit(0.003 + 0.004 * x),
      osd_b = hit(0.006),
      osd_rare = week == 1L & seq_len(n) %in% c(1L, 3L),
      rd_death_any_cause = dead
    )[!gone]
    gone <- gone | dead | hit(0.001 + 0.002 * x)
    x <- ifelse(hit(0.05), 1 - x, x)
  }
  sk <- data.table::rbindlist(weeks)
  data.table::setkey(sk, id, isoyearweek)
  return(sk[])
}

cst_enrollment <- function(id, design = NULL, minima = c(8L, 30L)) {
  out <- spr_enrollment(id, age_max = 80, seed = 1L)
  out$design <- design
  if (identical(design, "clone_censor_weight")) {
    out$treatment$regimes <- lapply(minima, function(m) {
      return(list(
        id = paste0("min", m),
        name = paste(m, "weeks"),
        min_weeks = m
      ))
    })
  }
  return(out)
}

# Follow-up ends for all in 2019-26, so the later entry periods do not allow 52
# weeks. The horizon of 26 weeks takes its decision from 52 weeks. Only the
# minimum-events rule sees 104 weeks.
cst_spec <- function(enrollments, min_events = 0) {
  spec <- spr_spec_list(list(
    min_n = 10L,
    decided_by = enrollments[[1L]]$id,
    candidates = spr_var("osd_rare")
  ))
  outcome <- function(name, v) {
    return(list(name = name, implementation = list(variable = v)))
  }
  earlier <- function(v) {
    return(list(
      name = paste("No earlier", v),
      implementation = list(
        source_variable = v,
        window = "lifetime_before_baseline"
      )
    ))
  }
  spec$inclusion_criteria$isoyears <- c(2018L, 2018L)
  spec$exclusion_criteria <- c(
    spec$exclusion_criteria,
    list(earlier("osd_a"), earlier("osd_b"))
  )
  spec$confounders <- list(
    list(name = "Age", implementation = list(variable = "rd_age_continuous")),
    list(name = "X", implementation = list(variable = "rd_x")),
    spr_computed("Rare condition", "osd_rare")
  )
  spec$subgroups <- list(list(
    name = "X",
    implementation = list(variable = "rd_x")
  ))
  spec$outcomes <- list(outcome("A", "osd_a"), outcome("B", "osd_b"))
  spec$follow_up <- list(
    list(label = "6 months", weeks = 26L),
    list(label = "1 year", weeks = 52L)
  )
  spec$feasibility_follow_up_weeks <- 104L
  spec$min_expected_events_per_arm_per_year <- min_events
  spec$admin_censoring_isoyearweek <- "2019-26"
  spec$enrollments <- enrollments
  # What the study documents need. A test that exports adds the primary result.
  study <- doc_study(list())$study
  fields <- c("background", "research_question", "registration")
  spec$study[fields] <- study[fields]
  return(spec)
}

cst_sources <- function() {
  src <- doc_sources()
  src$variables <- rbind(
    src$variables,
    data.frame(
      variable = c("rd_x", "osd_rare"),
      label = c("Risk factor", "Rare condition"),
      source = "Example register",
      definition = "Weekly record",
      codes = NA
    )
  )
  return(src)
}

# Run the stages in a new directory, and return the plan. The directory goes when
# `envir` ends. `prepare` can change the plan before s1.

# The text that the stages of the last run printed.
cst_log <- new.env()

cst_run <- function(
  spec,
  sk = cst_skeleton(),
  stages = c("s1", "s2", "s3"),
  envir = parent.frame(),
  prepare = function(plan) return(NULL)
) {
  root <- withr::local_tempdir(.local_envir = envir)
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (d in dirs) {
    dir.create(d)
  }
  files <- file.path(dirs[2], c("skel_a.qs2", "skel_b.qs2"))
  half <- sk$id <= stats::median(sk$id)
  qs2::qs_save(sk[half], files[1])
  qs2::qs_save(sk[!half], files[2])
  spr_write_spec(spec, dirs[1])
  plan <- suppressMessages(tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = files, data_meta_dir = dirs[4]),
    candidate_dir_spec = dirs[1],
    candidate_dir_tteplan = dirs[2],
    candidate_dir_results = dirs[3],
    spec_version = "v001",
    check_skeletons = FALSE
  ))
  plan$document_sources <- cst_sources()
  prepare(plan)
  dev <- .swereg_dev_path()
  cst_log$text <- utils::capture.output(suppressWarnings(suppressMessages({
    if ("s1" %in% stages) {
      plan$s1_generate_enrollments_and_ipw(
        n_workers = 2L,
        swereg_dev_path = dev,
        check_skeletons = FALSE
      )
    }
    if ("s2" %in% stages) {
      plan$s2_generate_analysis_files_and_ipcw_pp(
        n_workers = 2L,
        swereg_dev_path = dev
      )
    }
    if ("s3" %in% stages) {
      plan$s3_analyze(n_workers = 2L, swereg_dev_path = dev)
    }
  })))
  return(plan)
}
