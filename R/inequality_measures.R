# ============================================================================
# HEALTH INEQUALITY MEASURES ENGINE
# Standard summary measures of health inequality (HEAT-equivalent)
# Based on: WHO HEAT Technical Notes; Harper & Lynch (2006);
#           Wagstaff, Paci & van Doorslaer (1991)
# ============================================================================

# --- Slope Index of Inequality (SII) ---
# Absolute measure for ordered dimensions (e.g., wealth quintiles)
# Fitted via weighted least squares regression of health on relative rank
calculate_sii <- function(health_values, population_shares = NULL) {
  n <- length(health_values)
  if (is.null(population_shares)) population_shares <- rep(1/n, n)
  # Ensure matching lengths
  if (length(population_shares) != n) {
    population_shares <- rep(1/n, n)
  }
  population_shares <- population_shares / sum(population_shares)

  # Midpoint of cumulative population share (relative rank)
  cum_shares <- cumsum(population_shares)
  midpoints <- cum_shares - population_shares / 2

  # Build data frame for robust lm fitting (handles NAs gracefully)
  df_fit <- data.frame(health = health_values, rank = midpoints, wt = population_shares)
  df_fit <- df_fit[complete.cases(df_fit), ]

  if (nrow(df_fit) < 2) {
    return(list(value = NA, interpretation = "Insufficient data for SII"))
  }

  fit <- lm(health ~ rank, data = df_fit, weights = wt)
  sii <- as.numeric(coef(fit)[2])

  return(list(
    value = sii,
    interpretation = paste0("SII = ", round(sii, 2),
                           ": absolute difference in health between",
                           " most and least advantaged (fitted)")
  ))
}

# --- Relative Index of Inequality (RII) ---
# Relative measure: SII divided by mean
calculate_rii <- function(health_values, population_shares = NULL) {
  if (is.null(population_shares)) population_shares <- rep(1/length(health_values), length(health_values))
  population_shares <- population_shares / sum(population_shares)

  sii_result <- calculate_sii(health_values, population_shares)
  mean_health <- sum(health_values * population_shares)
  rii <- sii_result$value / mean_health

  return(list(
    value = rii,
    interpretation = paste0("RII = ", round(rii, 3),
                           ": SII as proportion of the mean")
  ))
}

# --- Concentration Index ---
# Measures systematic inequality across the socioeconomic distribution
# CI = (2/mu) * cov(h_i, R_i) where R_i is fractional rank
calculate_concentration_index <- function(health_values, population_shares = NULL) {
  n <- length(health_values)
  if (is.null(population_shares)) population_shares <- rep(1/n, n)
  population_shares <- population_shares / sum(population_shares)

  mean_health <- sum(health_values * population_shares)

  cum_shares <- cumsum(population_shares)
  midpoints <- cum_shares - population_shares / 2

  # CI = (2 / mu) * sum(p_i * h_i * R_i) - 1
  ci <- (2 / mean_health) * sum(population_shares * health_values * midpoints) - 1

  return(list(
    value = ci,
    interpretation = paste0("CI = ", round(ci, 4),
                           ifelse(ci < 0, " (concentrated among disadvantaged)",
                                  ifelse(ci > 0, " (concentrated among advantaged)",
                                         " (no inequality)")))
  ))
}

# --- Atkinson Index ---
# Measures inequality with aversion parameter epsilon
# A(epsilon) = 1 - (EDE / mu) for epsilon != 1
# A(1) = 1 - geometric_mean / arithmetic_mean
calculate_atkinson_ineq <- function(health_values, population_shares = NULL, epsilon = 1) {
  n <- length(health_values)
  if (is.null(population_shares)) population_shares <- rep(1/n, n)
  population_shares <- population_shares / sum(population_shares)

  mean_health <- sum(health_values * population_shares)

  if (any(health_values <= 0)) {
    return(list(value = NA, ede = NA,
                interpretation = "Cannot compute: requires positive health values"))
  }

  if (abs(epsilon - 1) < 1e-10) {
    # Geometric mean
    log_mean <- sum(population_shares * log(health_values))
    ede <- exp(log_mean)
  } else {
    power_mean <- sum(population_shares * health_values^(1 - epsilon))
    ede <- power_mean^(1 / (1 - epsilon))
  }

  atkinson <- 1 - (ede / mean_health)

  return(list(
    value = atkinson,
    ede = ede,
    mean = mean_health,
    interpretation = paste0("A(", epsilon, ") = ", round(atkinson, 4),
                           "; EDE = ", round(ede, 2),
                           " (", round(atkinson * 100, 1), "% health lost to inequality)")
  ))
}

# --- Theil Index ---
# Measures inequality (generalised entropy, alpha=1)
# T = sum(p_i * (h_i/mu) * ln(h_i/mu))
calculate_theil <- function(health_values, population_shares = NULL) {
  n <- length(health_values)
  if (is.null(population_shares)) population_shares <- rep(1/n, n)
  population_shares <- population_shares / sum(population_shares)

  mean_health <- sum(health_values * population_shares)

  if (any(health_values <= 0)) {
    return(list(value = NA, interpretation = "Cannot compute: requires positive values"))
  }

  ratios <- health_values / mean_health
  theil <- sum(population_shares * ratios * log(ratios))

  return(list(
    value = theil,
    interpretation = paste0("Theil = ", round(theil, 4),
                           " (0 = equality; higher = more inequality)")
  ))
}

# --- Population Attributable Risk (PAR) ---
# Absolute measure: difference between overall mean and best-performing group
calculate_par <- function(health_values, population_shares = NULL,
                         type = "favourable") {
  if (is.null(population_shares)) population_shares <- rep(1/length(health_values), length(health_values))
  population_shares <- population_shares / sum(population_shares)

  mean_health <- sum(health_values * population_shares)

  if (type == "favourable") {
    # For indicators where higher is better (e.g., life expectancy)
    reference <- max(health_values)
    par_value <- reference - mean_health
  } else {
    # For indicators where lower is better (e.g., mortality)
    reference <- min(health_values)
    par_value <- mean_health - reference
  }

  return(list(
    value = par_value,
    reference = reference,
    interpretation = paste0("PAR = ", round(par_value, 2),
                           ": gap between mean and best-performing group")
  ))
}

# --- Population Attributable Fraction (PAF) ---
# Relative version of PAR: PAR / mean (or PAR / reference)
calculate_paf <- function(health_values, population_shares = NULL,
                         type = "favourable") {
  par_result <- calculate_par(health_values, population_shares, type)
  if (is.null(population_shares)) population_shares <- rep(1/length(health_values), length(health_values))
  population_shares <- population_shares / sum(population_shares)
  mean_health <- sum(health_values * population_shares)

  if (type == "favourable") {
    paf <- par_result$value / par_result$reference
  } else {
    paf <- par_result$value / mean_health
  }

  return(list(
    value = paf,
    interpretation = paste0("PAF = ", round(paf * 100, 1),
                           "% of health could be gained by reaching best group level")
  ))
}

# --- Absolute Gap (Range / Difference) ---
# Simple absolute difference between best and worst group
calculate_absolute_gap <- function(health_values) {
  gap <- max(health_values) - min(health_values)
  return(list(
    value = gap,
    best = max(health_values),
    worst = min(health_values),
    interpretation = paste0("Gap = ", round(gap, 2),
                           " (range: ", round(min(health_values), 2),
                           " to ", round(max(health_values), 2), ")")
  ))
}

# --- Relative Gap (Ratio) ---
# Ratio of best to worst performing group
calculate_relative_gap <- function(health_values) {
  ratio <- max(health_values) / min(health_values)
  return(list(
    value = ratio,
    interpretation = paste0("Ratio = ", round(ratio, 2),
                           ":1 (best vs worst)")
  ))
}

# --- Master: Compute All Inequality Measures ---
compute_all_inequality <- function(health_values, population_shares = NULL,
                                   epsilon = 1, type = "favourable",
                                   labels = NULL) {
  results <- list(
    absolute_gap = calculate_absolute_gap(health_values),
    relative_gap = calculate_relative_gap(health_values),
    par = calculate_par(health_values, population_shares, type),
    paf = calculate_paf(health_values, population_shares, type),
    sii = calculate_sii(health_values, population_shares),
    rii = calculate_rii(health_values, population_shares),
    ci = calculate_concentration_index(health_values, population_shares),
    atkinson = calculate_atkinson_ineq(health_values, population_shares, epsilon),
    theil = calculate_theil(health_values, population_shares)
  )

  # Summary data frame
  summary_df <- data.frame(
    Measure = c("Absolute Gap (Range)", "Relative Gap (Ratio)",
                "PAR", "PAF",
                "SII", "RII",
                "Concentration Index",
                paste0("Atkinson (e=", epsilon, ")"),
                "Theil Index"),
    Value = c(
      round(results$absolute_gap$value, 3),
      round(results$relative_gap$value, 3),
      round(results$par$value, 3),
      round(results$paf$value, 3),
      round(results$sii$value, 3),
      round(results$rii$value, 3),
      round(results$ci$value, 4),
      round(results$atkinson$value, 4),
      round(results$theil$value, 4)
    ),
    Type = c("Absolute", "Relative", "Absolute", "Relative",
             "Absolute", "Relative", "Relative", "Relative", "Relative"),
    Category = c("Simple", "Simple", "Reference-based", "Reference-based",
                 "Regression-based", "Regression-based",
                 "Disproportionality", "Social welfare", "Generalised entropy"),
    stringsAsFactors = FALSE
  )

  results$summary <- summary_df
  return(results)
}

# --- Concentration Curve Data ---
# Returns data for plotting the concentration curve
concentration_curve_data <- function(health_values, population_shares = NULL) {
  n <- length(health_values)
  if (is.null(population_shares)) population_shares <- rep(1/n, n)
  population_shares <- population_shares / sum(population_shares)

  # Cumulative population share
  cum_pop <- c(0, cumsum(population_shares))

  # Cumulative health share
  health_weighted <- health_values * population_shares
  total_health <- sum(health_weighted)
  cum_health <- c(0, cumsum(health_weighted) / total_health)

  data.frame(
    cum_population = cum_pop,
    cum_health = cum_health,
    stringsAsFactors = FALSE
  )
}

# --- Equiplot Data ---
# Returns tidy data for HEAT-style equiplot visualization
equiplot_data <- function(indicator_values, dimension_labels, indicator_name = "Health") {
  data.frame(
    subgroup = factor(dimension_labels, levels = dimension_labels),
    value = indicator_values,
    indicator = indicator_name,
    stringsAsFactors = FALSE
  )
}
