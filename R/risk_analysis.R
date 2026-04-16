# ===========================================================================
# Module 4 -- Risk and uncertainty analysis (pure ASCII)
# ===========================================================================

#' Sensitivity analysis for SWC project appraisal
#'
#' Performs one-at-a-time (OAT) sensitivity analysis varying costs, benefits,
#' and discount rate by specified ranges. Returns an 8-scenario table suitable
#' for a tornado diagram.
#'
#' Required by NABARD (2019) for watershed project appraisal and recommended
#' by World Bank (1998) for agricultural investment projects.
#'
#' @param investment Numeric. Base capital investment.
#' @param annual_benefit Numeric. Base annual benefit.
#' @param annual_omc Numeric. Base annual O&M cost. Default \code{0}.
#' @param life Integer. Project life (years). Default \code{20}.
#' @param discount_rate Numeric. Base discount rate. Default \code{0.12}.
#' @param cost_range_pct Numeric. Variation applied to costs (per cent).
#'   Default \code{20}.
#' @param benefit_range_pct Numeric. Variation applied to benefit (per cent).
#'   Default \code{20}.
#' @param rate_range_pct Numeric. Percentage points added/subtracted from
#'   discount rate. Default \code{3}.
#'
#' @return A list of class \code{"swcEcon_sens"} with \code{scenarios}
#'   (data frame), \code{base_bcr}, \code{base_npv}, and \code{summary}.
#'
#' @references
#' NABARD (2019). \emph{Operational Guidelines: Watershed Development Fund}.
#' National Bank for Agriculture and Rural Development, Mumbai.
#'
#' World Bank (1998). \emph{Handbook on Economic Analysis of Investment
#' Operations}. World Bank, Washington DC.
#'
#' @examples
#' sensitivity_analysis(investment = 20, annual_benefit = 6,
#'                       annual_omc = 0.8, life = 20,
#'                       discount_rate = 0.12)
#'
#' @export
sensitivity_analysis <- function(investment, annual_benefit, annual_omc = 0,
                                 life = 20L, discount_rate = 0.12,
                                 cost_range_pct = 20,
                                 benefit_range_pct = 20,
                                 rate_range_pct = 3) {
  .check_positive(investment, "investment")
  .check_positive(annual_benefit, "annual_benefit")
  .check_rate(discount_rate)

  base_bcr <- calc_bcr(investment, annual_benefit, annual_omc,
                       life, discount_rate)$bcr
  base_npv <- calc_npv(investment, annual_benefit, annual_omc,
                       life, discount_rate)$npv

  fb <- function(inv, ben, omc, r)
    calc_bcr(inv, ben, omc, life, r)$bcr
  fn <- function(inv, ben, omc, r)
    calc_npv(inv, ben, omc, life, r)$npv

  cr <- cost_range_pct    / 100
  br <- benefit_range_pct / 100
  rr <- rate_range_pct    / 100

  scenarios <- data.frame(
    scenario = c("Base case",
                 paste0("Cost +", cost_range_pct, "%"),
                 paste0("Cost -", cost_range_pct, "%"),
                 paste0("Benefit -", benefit_range_pct, "%"),
                 paste0("Benefit +", benefit_range_pct, "%"),
                 paste0("Rate +", rate_range_pct, "pp"),
                 paste0("Rate -", rate_range_pct, "pp"),
                 "All adverse"),
    bcr = round(c(
      base_bcr,
      fb(investment*(1+cr), annual_benefit, annual_omc*(1+cr), discount_rate),
      fb(investment*(1-cr), annual_benefit, annual_omc*(1-cr), discount_rate),
      fb(investment, annual_benefit*(1-br), annual_omc, discount_rate),
      fb(investment, annual_benefit*(1+br), annual_omc, discount_rate),
      fb(investment, annual_benefit, annual_omc, min(discount_rate+rr, 0.99)),
      fb(investment, annual_benefit, annual_omc, max(discount_rate-rr, 0.001)),
      fb(investment*(1+cr), annual_benefit*(1-br), annual_omc*(1+cr),
         min(discount_rate+rr, 0.99))), 3),
    stringsAsFactors = FALSE)

  scenarios$npv <- round(c(
    base_npv,
    fn(investment*(1+cr), annual_benefit, annual_omc*(1+cr), discount_rate),
    fn(investment*(1-cr), annual_benefit, annual_omc*(1-cr), discount_rate),
    fn(investment, annual_benefit*(1-br), annual_omc, discount_rate),
    fn(investment, annual_benefit*(1+br), annual_omc, discount_rate),
    fn(investment, annual_benefit, annual_omc, min(discount_rate+rr, 0.99)),
    fn(investment, annual_benefit, annual_omc, max(discount_rate-rr, 0.001)),
    fn(investment*(1+cr), annual_benefit*(1-br), annual_omc*(1+cr),
       min(discount_rate+rr, 0.99))), 3)

  scenarios$robust <- scenarios$bcr >= 1.0
  n_rob <- sum(scenarios$robust); n_tot <- nrow(scenarios)
  msg <- if (all(scenarios$robust)) "Robust: BCR >= 1.0 in all scenarios."
         else sprintf("Sensitive: %d of %d scenarios show BCR < 1.0.",
                      n_tot - n_rob, n_tot)

  structure(
    list(scenarios = scenarios, base_bcr = base_bcr,
         base_npv  = base_npv, summary  = msg,
         inputs = list(investment = investment,
                       annual_benefit = annual_benefit,
                       annual_omc = annual_omc, life = life,
                       discount_rate = discount_rate)),
    class = "swcEcon_sens")
}

#' @export
print.swcEcon_sens <- function(x, ...) {
  cat("== Sensitivity Analysis (swcEcon) ==\n")
  cat(sprintf("Base BCR: %.3f | Base NPV: %.3f\n\n", x$base_bcr, x$base_npv))
  df <- x$scenarios
  df$status <- ifelse(df$robust, "OK", "FAIL")
  print(df[, c("scenario", "bcr", "npv", "status")], row.names = FALSE)
  cat(sprintf("\n%s\n", x$summary))
  invisible(x)
}

#' Switching value analysis for SWC projects
#'
#' Computes how much costs can rise (or benefits fall) before BCR = 1.0.
#' A higher switching value indicates greater robustness to estimation error
#' (Gittinger 1982; World Bank 1998).
#'
#' @param investment Numeric. Capital investment.
#' @param annual_benefit Numeric. Annual gross benefit.
#' @param annual_omc Numeric. Annual O&M cost. Default \code{0}.
#' @param life Integer. Project life (years). Default \code{20}.
#' @param discount_rate Numeric. Discount rate. Default \code{0.12}.
#'
#' @return A list of class \code{"swcEcon_sv"} with switching values and
#'   interpretations.
#'
#' @references
#' Gittinger, J.P. (1982). \emph{Economic Analysis of Agricultural
#' Projects}, 2nd ed. Johns Hopkins University Press. ISBN: 9780801825439.
#'
#' World Bank (1998). \emph{Handbook on Economic Analysis of Investment
#' Operations}. World Bank, Washington DC.
#'
#' @examples
#' calc_switching_value(investment = 20, annual_benefit = 6,
#'                       annual_omc = 0.8, life = 20,
#'                       discount_rate = 0.12)
#'
#' @export
calc_switching_value <- function(investment, annual_benefit, annual_omc = 0,
                                 life = 20L, discount_rate = 0.12) {
  .check_positive(investment, "investment")
  .check_rate(discount_rate)
  base_bcr <- calc_bcr(investment, annual_benefit, annual_omc,
                        life, discount_rate)$bcr

  sv_cost <- tryCatch({
    f <- function(d) calc_bcr(investment*(1+d), annual_benefit,
                               annual_omc*(1+d), life, discount_rate)$bcr - 1
    if (f(0) <= 0) 0 else stats::uniroot(f, c(0, 10))$root * 100
  }, error = function(e) NA_real_)

  sv_ben <- tryCatch({
    f <- function(d) calc_bcr(investment, annual_benefit*(1-d),
                               annual_omc, life, discount_rate)$bcr - 1
    if (f(0) <= 0) 0 else stats::uniroot(f, c(0, 0.9999))$root * 100
  }, error = function(e) NA_real_)

  interp <- function(sv, label) {
    if (is.na(sv)) return("Could not be computed")
    if (sv >= 30) sprintf("%.1f%% -- robust (%s)", sv, label)
    else if (sv >= 15) sprintf("%.1f%% -- moderate risk (%s)", sv, label)
    else sprintf("%.1f%% -- sensitive (%s)", sv, label)
  }

  structure(
    list(base_bcr          = round(base_bcr, 4),
         sv_cost_pct       = round(sv_cost, 1),
         sv_benefit_pct    = round(sv_ben, 1),
         sv_cost_interp    = interp(sv_cost, "cost can rise this much"),
         sv_benefit_interp = interp(sv_ben,  "benefit can fall this much"),
         inputs = list(investment = investment, life = life,
                       discount_rate = discount_rate)),
    class = "swcEcon_sv")
}

#' @export
print.swcEcon_sv <- function(x, ...) {
  cat("== Switching Value Analysis (swcEcon) ==\n")
  cat(sprintf("  Base BCR         : %.4f\n", x$base_bcr))
  cat(sprintf("  Cost switch val  : %s\n", x$sv_cost_interp))
  cat(sprintf("  Benefit switch v : %s\n", x$sv_benefit_interp))
  invisible(x)
}

#' Monte Carlo simulation for SWC project risk analysis
#'
#' Stochastic simulation of BCR and NPV distributions. Investment, benefit,
#' and O&M costs are sampled from truncated Normal distributions; project
#' life from a discrete Uniform; discount rate from a continuous Uniform.
#' Follows Pouliquen (1970) as recommended by World Bank (1998).
#'
#' @param inv_mean Numeric. Mean capital investment. Default \code{20}.
#' @param inv_cv Numeric. CV for investment. Default \code{0.10}.
#' @param ben_mean Numeric. Mean annual benefit. Default \code{6}.
#' @param ben_cv Numeric. CV for benefit. Default \code{0.15}.
#' @param omc_mean Numeric. Mean annual O&M. Default \code{0}.
#' @param omc_cv Numeric. CV for O&M. Default \code{0.20}.
#' @param life_min Integer. Minimum project life. Default \code{15}.
#' @param life_max Integer. Maximum project life. Default \code{25}.
#' @param r_min Numeric. Minimum discount rate. Default \code{0.10}.
#' @param r_max Numeric. Maximum discount rate. Default \code{0.14}.
#' @param n_sim Integer. Number of simulations. Default \code{5000}.
#' @param seed Integer or \code{NULL}. Random seed. Default \code{42}.
#'
#' @return A list of class \code{"swcEcon_mc"} with simulated BCR and NPV
#'   vectors, probability estimates, and summary statistics.
#'
#' @references
#' ADB (2017). \emph{Guidelines for the Economic Analysis of Projects}.
#' Asian Development Bank, Manila.
#' \url{https://www.adb.org/documents/guidelines-economic-analysis-projects}
#'
#' Pouliquen, L.Y. (1970). \emph{Risk Analysis in Project Appraisal}.
#' World Bank Occasional Papers No. 11. Johns Hopkins University Press.
#'
#' World Bank (1998). \emph{Handbook on Economic Analysis of Investment
#' Operations}. World Bank, Washington DC.
#'
#' @examples
#' \donttest{
#' mc <- monte_carlo_swc(inv_mean = 20, ben_mean = 6, omc_mean = 0.8,
#'                        n_sim = 1000, seed = 42)
#' print(mc)
#' }
#'
#' @export
monte_carlo_swc <- function(inv_mean = 20, inv_cv = 0.10,
                             ben_mean = 6,  ben_cv = 0.15,
                             omc_mean = 0,  omc_cv = 0.20,
                             life_min = 15L, life_max = 25L,
                             r_min = 0.10,  r_max = 0.14,
                             n_sim = 5000L, seed = 42L) {
  if (!is.null(seed)) set.seed(as.integer(seed))
  trunc_pos <- function(mu, cv, n) {
    if (mu <= 0 || cv <= 0) return(rep(mu, n))
    x <- stats::rnorm(n, mu, mu * cv)
    x[x < mu * 0.1] <- mu * 0.1
    x
  }
  inv_s  <- trunc_pos(inv_mean, inv_cv, n_sim)
  ben_s  <- trunc_pos(ben_mean, ben_cv, n_sim)
  omc_s  <- if (omc_mean > 0) trunc_pos(omc_mean, omc_cv, n_sim)
             else rep(0, n_sim)
  life_s <- sample(seq(as.integer(life_min), as.integer(life_max)),
                   n_sim, replace = TRUE)
  r_s    <- stats::runif(n_sim, r_min, r_max)

  sim_bcr <- mapply(function(inv, ben, omc, lf, r) {
    ts  <- seq_len(lf)
    pvb <- sum(ben / (1 + r)^ts)
    pvc <- inv + sum(omc / (1 + r)^ts)
    pvb / pvc
  }, inv_s, ben_s, omc_s, life_s, r_s)

  sim_npv <- mapply(function(inv, ben, omc, lf, r)
    sum((ben - omc) / (1 + r)^seq_len(lf)) - inv,
    inv_s, ben_s, omc_s, life_s, r_s)

  structure(
    list(bcr_sim    = sim_bcr,
         npv_sim    = sim_npv,
         p_bcr_gt1  = round(mean(sim_bcr >= 1.0), 4),
         p_npv_gt0  = round(mean(sim_npv >= 0.0), 4),
         median_bcr = round(stats::median(sim_bcr), 4),
         p5_bcr     = round(stats::quantile(sim_bcr, 0.05), 4),
         p95_bcr    = round(stats::quantile(sim_bcr, 0.95), 4),
         n_sim      = n_sim,
         inputs = list(inv_mean = inv_mean, ben_mean = ben_mean,
                       omc_mean = omc_mean, r_min = r_min, r_max = r_max,
                       life_min = life_min, life_max = life_max, seed = seed)),
    class = "swcEcon_mc")
}

#' @export
print.swcEcon_mc <- function(x, ...) {
  cat("== Monte Carlo Simulation (swcEcon) ==\n")
  cat(sprintf("  Simulations  : %d\n",     x$n_sim))
  cat(sprintf("  P(BCR > 1)   : %.1f%%\n", x$p_bcr_gt1 * 100))
  cat(sprintf("  P(NPV > 0)   : %.1f%%\n", x$p_npv_gt0 * 100))
  cat(sprintf("  Median BCR   : %.4f\n",   x$median_bcr))
  cat(sprintf("  BCR 5th pct  : %.4f\n",   x$p5_bcr))
  cat(sprintf("  BCR 95th pct : %.4f\n",   x$p95_bcr))
  invisible(x)
}
