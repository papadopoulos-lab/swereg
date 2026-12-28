# Run from the package root. Each arm has an independent random stream.
# The direct simulations draw events without using a swereg estimator.
library(data.table)
source("tests/testthat/helper-tte_period.R")
setDTthreads(1L)

simulate_panel <- function(scenario, estimand, n = 2e6) {
  arm <- function(a) {
    l <- rnorm(n)
    u <- rnorm(n)
    on <- rep(a, n)
    active <- rep(TRUE, n)
    limit <- scenario %in% c("limit_s3", "limit_s4")
    loss <- if (scenario == "limit_s3") {
      plogis(-2.4 + 0.9 * l)
    } else {
      plogis(-3 + 0.8 * u)
    }
    s4 <- scenario %in% c("s4", "limit_s4")
    feedback <- scenario == "feedback"
    lor <- switch(scenario, harmful = 0.7, null = 0, -0.7)
    lp <- if (scenario == "rare") -6 else -3.5
    base <- switch(
      scenario,
      s1 = 0,
      unmeasured = 0.4 * (l + u),
      if (s4) 0.4 * l + 0.6 * u else 0.4 * l
    )
    events <- at_risk <- numeric(20)
    for (j in 1:20) {
      if (j > 1 && feedback) {
        l <- 0.7 * l - 0.4 * on + rnorm(n, sd = 0.5)
      }
      if (estimand == "itt") {
        if (j == 1 && s4) {
          on <- runif(n) < plogis(-2 + 4 * a + l)
        }
        if (j > 1) {
          x <- if (s4) {
            -3.3 + 0.8 * l + 6.6 * on
          } else if (feedback) {
            -3 + 0.8 * l + 6 * on
          } else {
            -3 + 0.4 * l * (scenario != "s1") + 8 * on
          }
          on <- runif(n) < plogis(x)
        }
      }
      if (feedback) {
        base <- 0.5 * l
      }
      at_risk[j] <- sum(active)
      y <- runif(n) < plogis(lp + lor * on + base)
      events[j] <- sum(active & y)
      active <- active & !y
      if (limit) active <- active & runif(n) >= loss
    }
    surv <- cumprod(1 - events / at_risk)
    variance <- surv^2 * cumsum(events / (at_risk * (at_risk - events)))
    return(list(risk = 1 - surv, variance = variance))
  }
  a <- arm(1)
  b <- arm(0)
  h <- c(5L, 10L, 20L)
  return(data.table(
    h = h,
    n = n,
    simulated = (a$risk - b$risk)[h],
    se = sqrt(a$variance + b$variance)[h]
  ))
}

# Independent geometric waiting times before and after discontinuation.
simulate_plan <- function(scenario, estimand, n = 2e6) {
  arm <- function(a) {
    hz <- 0.0025 * (1 + (scenario == "B") * rbinom(n, 1, 0.3))
    duration <- if (a == 0) {
      0
    } else if (estimand == "itt" && scenario == "DISC") {
      1 + rgeom(n, 0.04)
    } else {
      52
    }
    treated <- pmin(52, duration)
    return(mean(rgeom(n, 2 * hz) < treated | rgeom(n, hz) < 52 - treated))
  }
  p <- c(arm(0), arm(1))
  return(data.table(
    h = 52L,
    n = n,
    simulated = diff(p),
    se = sqrt(sum(p * (1 - p)) / n)
  ))
}

# Simulate the switching history and event of each trial under both arms.
simulate_period <- function(scenario, estimand) {
  cfg <- per_config(scenario)
  people <- per_people(cfg, 40000L, 53L)
  p <- per_probs(cfg, people)
  n <- nrow(people)
  arm <- function(a) {
    on <- rep(a, n)
    if (estimand == "itt") {
      on <- xor(on, runif(n) < p$zero)
    }
    event <- rep(FALSE, n)
    for (week in 1:52) {
      event <- event | runif(n) < ifelse(on, p$event_on, p$event_off)
      if (estimand == "itt") on <- runif(n) < ifelse(on, 1 - p$stop, p$begin)
    }
    return(event)
  }
  d <- arm(TRUE) - arm(FALSE)
  stratum <- interaction(people$enrollment_period_id, people$sim_arm)
  var_sum <- vapply(
    split(d, stratum),
    function(x) return(length(x) * var(x)),
    numeric(1)
  )
  return(data.table(
    h = 52L,
    n = n,
    simulated = mean(d),
    se = sqrt(sum(var_sum)) / n
  ))
}

grid <- rbind(
  CJ(
    scenario = c(
      "s1",
      "s2",
      "s3",
      "s4",
      "rare",
      "harmful",
      "null",
      "unmeasured",
      "feedback",
      "A",
      "B",
      "DISC",
      "none",
      "both",
      "mix",
      "effect"
    ),
    estimand = c("pp", "itt")
  ),
  data.table(scenario = c("limit_s3", "limit_s4"), estimand = "itt")
)
grid <- grid[!(scenario == "unmeasured" & estimand == "itt")]
cells <- parallel::mclapply(
  seq_len(nrow(grid)),
  function(i) {
    seed <- 83000L + i
    set.seed(seed)
    sc <- grid$scenario[i]
    est <- grid$estimand[i]
    x <- if (sc %in% .PER_SITUATIONS) {
      simulate_period(sc, est)
    } else if (sc %in% c("A", "B", "DISC")) {
      simulate_plan(sc, est)
    } else {
      simulate_panel(sc, est)
    }
    return(data.table(scenario = sc, estimand = est, seed = seed, x))
  },
  mc.cores = 6L,
  mc.preschedule = FALSE
)
stopifnot(all(vapply(cells, is.data.frame, logical(1))))
fwrite(rbindlist(cells), "tests/testthat/fixtures/rd-simulated.csv")
