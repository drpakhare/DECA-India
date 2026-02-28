# ============================================================================
# DCEA COMPUTATION ENGINE
# Core functions for Distributional Cost-Effectiveness Analysis
# Based on: Cookson R, Drummond M, Weatherly H (2009);
#           Asaria M, Griffin S, Cookson R (2016) - DCEA Tutorial
# ============================================================================

# --- Baseline QALE Estimation ---
# Computes Quality-Adjusted Life Expectancy from stratified LE + utility data
calculate_baseline_qale <- function(life_expectancy, utility_weights = NULL) {
  if (is.null(utility_weights)) {
    # Default age-sex-adjusted utility from GBD
    utility_weights <- rep(0.85, length(life_expectancy))
  }
  qale <- life_expectancy * utility_weights
  return(qale)
}

# --- Net Health Benefit ---
# NHB_i = delta_E_i - (delta_C_i / k) - h_opp_i
# k = cost-effectiveness threshold (INR per QALY)
calculate_nhb <- function(delta_E, delta_C, threshold, h_opp = 0) {
  nhb <- delta_E - (delta_C / threshold) - h_opp
  return(nhb)
}

# --- Opportunity Cost Allocation ---
# Distributes the health opportunity cost of programme spending across subgroups
# Based on who bears the displacement cost when resources are diverted
allocate_opportunity_costs <- function(total_programme_cost, threshold,
                                       scenario = "proportional",
                                       utilization_shares = NULL,
                                       pop_weights = NULL,
                                       n_subgroups = 5) {

  # Total health displaced in QALYs
  total_h_displaced <- total_programme_cost / threshold

  if (scenario == "uniform") {
    # Equal per-capita displacement
    shares <- rep(1 / n_subgroups, n_subgroups)

  } else if (scenario == "proportional" && !is.null(utilization_shares)) {
    # Proportional to public healthcare utilization
    shares <- utilization_shares / sum(utilization_shares)

  } else if (scenario == "pro_poor") {
    # Displacement falls disproportionately on poorer quintiles
    # (they depend more on public system that gets displaced)
    raw <- rev(1:n_subgroups)  # Q1 gets most
    shares <- raw / sum(raw)

  } else if (scenario == "pro_rich") {
    # Displacement falls more on richer quintiles
    raw <- 1:n_subgroups
    shares <- raw / sum(raw)

  } else {
    shares <- rep(1 / n_subgroups, n_subgroups)
  }

  if (!is.null(pop_weights)) {
    h_opp_per_capita <- (shares * total_h_displaced) / pop_weights
  } else {
    h_opp_per_capita <- shares * total_h_displaced
  }

  return(list(
    shares = shares,
    h_opp_total = total_h_displaced,
    h_opp_per_capita = h_opp_per_capita
  ))
}

# --- Atkinson Inequality Index ---
# A(epsilon) = 1 - (EDE / mean)
# EDE = Equally Distributed Equivalent health
calculate_atkinson <- function(health, epsilon, pop_weights = NULL) {
  n <- length(health)
  if (is.null(pop_weights)) pop_weights <- rep(1 / n, n)

  health <- pmax(as.numeric(health), 0.01)
  mu <- sum(pop_weights * health)
  if (mu <= 0) mu <- 1

  if (abs(epsilon - 1) < 1e-8) {
    # Geometric mean case
    log_h <- log(health)
    ede <- exp(sum(pop_weights * log_h))
  } else {
    power <- 1 - epsilon
    ede <- (sum(pop_weights * health^power))^(1 / power)
  }

  if (is.na(ede) || !is.finite(ede)) ede <- mu
  A <- max(0, min(1, 1 - ede / mu))

  return(list(A = A, ede = ede, mean = mu))
}

# --- Kolm Absolute Inequality Index ---
calculate_kolm <- function(health, kappa, pop_weights = NULL) {
  n <- length(health)
  if (is.null(pop_weights)) pop_weights <- rep(1 / n, n)

  mu <- sum(pop_weights * health)
  K <- (1 / kappa) * log(sum(pop_weights * exp(kappa * (mu - health))))

  return(list(K = K, mean = mu))
}

# --- Equity Weights (Atkinson social welfare) ---
# w_i = h_i^(-epsilon) normalized
compute_equity_weights <- function(health, epsilon, pop_weights = NULL) {
  n <- length(health)
  if (is.null(pop_weights)) pop_weights <- rep(1 / n, n)

  health <- pmax(as.numeric(health), 0.01)

  if (abs(epsilon) < 1e-8) {
    w <- rep(1, n)
  } else {
    w <- health^(-epsilon)
    w <- w / sum(pop_weights * w)
  }

  if (any(is.na(w)) || any(!is.finite(w))) w <- rep(1, n)
  return(w)
}

# --- Equity-Weighted Net Health Benefit ---
calculate_ew_nhb <- function(nhb, eq_weights, pop_weights = NULL) {
  n <- length(nhb)
  if (is.null(pop_weights)) pop_weights <- rep(1 / n, n)
  ew_nhb <- sum(pop_weights * eq_weights * nhb)
  return(ew_nhb)
}

# --- Social Welfare Function (Atkinson) ---
# W = sum(pi * h_i^(1-epsilon)) / (1-epsilon) for epsilon != 1
# W = sum(pi * log(h_i)) for epsilon = 1
social_welfare <- function(health, epsilon, pop_weights = NULL) {
  n <- length(health)
  if (is.null(pop_weights)) pop_weights <- rep(1 / n, n)

  health <- pmax(as.numeric(health), 0.01)

  if (abs(epsilon - 1) < 1e-8) {
    W <- sum(pop_weights * log(health))
  } else {
    W <- sum(pop_weights * health^(1 - epsilon)) / (1 - epsilon)
  }
  return(W)
}

# --- Full DCEA Run ---
# Runs the complete analysis pipeline and returns all results
run_dcea <- function(baseline_qale, delta_E, delta_C, pop_weights,
                     threshold, epsilon, opp_cost_scenario = "proportional",
                     utilization_shares = NULL,
                     discount_rate = 0.03, time_horizon = 10) {

  n <- length(baseline_qale)
  if (is.null(pop_weights)) pop_weights <- rep(1 / n, n)
  if (is.null(utilization_shares)) utilization_shares <- rep(1 / n, n)

  # Total programme cost (sum across subgroups, weighted by population)
  total_cost <- sum(pop_weights * delta_C)

  # Opportunity costs
  opp <- allocate_opportunity_costs(
    total_programme_cost = total_cost,
    threshold = threshold,
    scenario = opp_cost_scenario,
    utilization_shares = utilization_shares,
    pop_weights = pop_weights,
    n_subgroups = n
  )

  # Net Health Benefit per subgroup
  nhb <- calculate_nhb(delta_E, delta_C, threshold, opp$h_opp_per_capita)

  # Post-intervention health distribution
  health_post <- baseline_qale + delta_E - opp$h_opp_per_capita

  # Equity weights based on post-intervention health
  eq_weights <- compute_equity_weights(health_post, epsilon, pop_weights)

  # Equity-weighted NHB
  ew_nhb <- calculate_ew_nhb(nhb, eq_weights, pop_weights)

  # Inequality indices
  ineq_pre <- calculate_atkinson(baseline_qale, epsilon, pop_weights)
  ineq_post <- calculate_atkinson(health_post, epsilon, pop_weights)

  # Social welfare
  sw_pre <- social_welfare(baseline_qale, epsilon, pop_weights)
  sw_post <- social_welfare(health_post, epsilon, pop_weights)

  # ICER
  total_qaly <- sum(pop_weights * delta_E)
  icer <- ifelse(total_qaly > 0, total_cost / total_qaly, Inf)

  # Sensitivity across epsilon values
  eps_range <- seq(0, 3, by = 0.25)
  sens_epsilon <- data.frame(
    epsilon = eps_range,
    A_pre = sapply(eps_range, function(e) calculate_atkinson(baseline_qale, e, pop_weights)$A),
    A_post = sapply(eps_range, function(e) calculate_atkinson(health_post, e, pop_weights)$A),
    ew_nhb = sapply(eps_range, function(e) {
      w <- compute_equity_weights(health_post, e, pop_weights)
      calculate_ew_nhb(nhb, w, pop_weights)
    })
  )
  sens_epsilon$delta_A <- sens_epsilon$A_post - sens_epsilon$A_pre

  return(list(
    # Core results
    nhb = nhb,
    ew_nhb = ew_nhb,
    icer = icer,
    total_cost = total_cost,
    total_qaly = total_qaly,

    # Health distributions
    health_pre = baseline_qale,
    health_post = health_post,

    # Equity
    eq_weights = eq_weights,
    ineq_pre = ineq_pre,
    ineq_post = ineq_post,
    sw_pre = sw_pre,
    sw_post = sw_post,

    # Opportunity costs
    opp_costs = opp,

    # Inputs preserved
    delta_E = delta_E,
    delta_C = delta_C,
    pop_weights = pop_weights,
    threshold = threshold,
    epsilon = epsilon,

    # Sensitivity
    sens_epsilon = sens_epsilon
  ))
}

# --- Probabilistic Sensitivity Analysis ---
run_psa <- function(baseline_qale, delta_E_mean, delta_E_se,
                    delta_C_mean, delta_C_se,
                    pop_weights, threshold, epsilon,
                    opp_cost_scenario = "proportional",
                    utilization_shares = NULL,
                    n_sim = 1000) {

  n <- length(baseline_qale)
  results <- data.frame(
    sim = 1:n_sim,
    total_nhb = NA_real_,
    ew_nhb = NA_real_,
    A_pre = NA_real_,
    A_post = NA_real_,
    icer = NA_real_
  )

  for (s in 1:n_sim) {
    dE <- pmax(rnorm(n, delta_E_mean, delta_E_se), 0)
    dC <- pmax(rnorm(n, delta_C_mean, delta_C_se), 0)

    res <- run_dcea(baseline_qale, dE, dC, pop_weights,
                    threshold, epsilon, opp_cost_scenario,
                    utilization_shares)

    results$total_nhb[s] <- sum(pop_weights * res$nhb)
    results$ew_nhb[s] <- res$ew_nhb
    results$A_pre[s] <- res$ineq_pre$A
    results$A_post[s] <- res$ineq_post$A
    results$icer[s] <- res$icer
  }

  results$delta_A <- results$A_post - results$A_pre

  return(results)
}

cat("DCEA engine loaded.\n")
