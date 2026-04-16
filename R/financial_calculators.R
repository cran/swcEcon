# ===========================================================================
# Module 1 -- Financial appraisal calculators
# All pure ASCII. No non-ASCII characters anywhere in this file.
# ===========================================================================

#' Benefit-cost ratio for SWC watershed projects
#'
#' Computes the discounted Benefit-Cost Ratio (BCR) for a SWC project.
#' BCR is the ratio of present value of benefits to present value of costs.
#'
#' \deqn{BCR = \frac{\sum_{t=1}^{n} B_t/(1+r)^t + S/(1+r)^n}{
#'             I_0 + \sum_{t=1}^{n} C_t/(1+r)^t}}
#'
#' Decision rules (Gittinger 1982; GoI 2008): BCR > 1.0 is viable;
#' BCR >= 1.5 meets NABARD threshold for watershed funding (NABARD 2019);
#' BCR < 1.0 is not viable at the chosen discount rate.
#'
#' @param investment Numeric. Capital investment (INR lakh or consistent unit).
#' @param annual_benefit Numeric. Annual gross benefit. Scalar or vector of
#'   length \code{life}.
#' @param annual_omc Numeric. Annual O&M cost. Default \code{0}.
#' @param life Integer. Project design life (years). Default \code{20}.
#' @param discount_rate Numeric. Annual discount rate as proportion
#'   (e.g. \code{0.12} for 12 per cent). Default \code{0.12}.
#' @param residual_value Numeric. Salvage value at project end. Default \code{0}.
#' @param benefit_lag Integer. Gestation years before benefits begin. Default \code{0}.
#'
#' @return A named list of class \code{"swcEcon_bcr"} with elements:
#'   \code{bcr}, \code{pv_benefits}, \code{pv_costs}, \code{verdict},
#'   and \code{inputs}.
#'
#' @references
#' Gittinger, J.P. (1982). \emph{Economic Analysis of Agricultural
#' Projects}, 2nd ed. Johns Hopkins University Press. ISBN: 9780801825439.
#'
#' GoI (2008). \emph{Guidelines for Economic Analysis of Projects}.
#' Planning Commission of India, New Delhi.
#'
#' NABARD (2019). \emph{Operational Guidelines: Watershed Development Fund}.
#' National Bank for Agriculture and Rural Development, Mumbai.
#'
#' @examples
#' calc_bcr(investment = 20, annual_benefit = 6,
#'          annual_omc = 0.8, life = 20, discount_rate = 0.12)
#'
#' # With 2-year gestation period
#' calc_bcr(investment = 35, annual_benefit = 9, annual_omc = 1.2,
#'          life = 20, discount_rate = 0.12, benefit_lag = 2)
#'
#' @export
calc_bcr <- function(investment, annual_benefit, annual_omc = 0,
                     life = 20L, discount_rate = 0.12,
                     residual_value = 0, benefit_lag = 0L) {
  .check_positive(investment, "investment")
  .check_rate(discount_rate)
  if (life < 1L) stop("'life' must be >= 1.", call. = FALSE)
  n  <- as.integer(life); r <- discount_rate
  bv <- .expand_vec(annual_benefit, n, "annual_benefit")
  ov <- .expand_vec(annual_omc, n, "annual_omc")
  ts <- seq_len(n); df <- (1 + r)^ts
  if (benefit_lag > 0L)
    bv[seq_len(min(as.integer(benefit_lag), n))] <- 0
  pvb <- sum(bv / df) + residual_value / (1 + r)^n
  pvc <- investment + sum(ov / df)
  bcr <- pvb / pvc
  structure(
    list(bcr         = round(bcr, 4),
         pv_benefits = round(pvb, 4),
         pv_costs    = round(pvc, 4),
         verdict     = .verdict_bcr(bcr),
         inputs      = list(investment = investment,
                            annual_benefit = annual_benefit,
                            annual_omc = annual_omc, life = life,
                            discount_rate = discount_rate,
                            residual_value = residual_value,
                            benefit_lag = benefit_lag)),
    class = "swcEcon_bcr")
}

#' @export
print.swcEcon_bcr <- function(x, ...) {
  cat("== Benefit-Cost Ratio (swcEcon) ==\n")
  cat(sprintf("  BCR           : %.4f\n", x$bcr))
  cat(sprintf("  PV Benefits   : %.4f\n", x$pv_benefits))
  cat(sprintf("  PV Costs      : %.4f\n", x$pv_costs))
  cat(sprintf("  Discount rate : %.1f%%\n", x$inputs$discount_rate * 100))
  cat(sprintf("  Project life  : %d yr\n", x$inputs$life))
  cat(sprintf("  Verdict       : %s\n", x$verdict))
  invisible(x)
}

#' Net present value for SWC watershed projects
#'
#' Computes the Net Present Value (NPV) by discounting annual net benefits.
#'
#' \deqn{NPV = \sum_{t=1}^{n}\frac{B_t - C_t}{(1+r)^t}
#'             + \frac{S}{(1+r)^n} - I_0}
#'
#' @param investment Numeric. Capital investment.
#' @param annual_benefit Numeric. Annual gross benefit.
#' @param annual_omc Numeric. Annual O&M cost. Default \code{0}.
#' @param life Integer. Project life (years). Default \code{20}.
#' @param discount_rate Numeric. Discount rate. Default \code{0.12}.
#' @param residual_value Numeric. Salvage value. Default \code{0}.
#'
#' @return A list of class \code{"swcEcon_npv"} with \code{npv},
#'   \code{cashflows} (data frame), and \code{decision}.
#'
#' @references
#' Gittinger, J.P. (1982). \emph{Economic Analysis of Agricultural
#' Projects}, 2nd ed. Johns Hopkins University Press. ISBN: 9780801825439.
#'
#' Squire, L. and van der Tak, H.G. (1975). \emph{Economic Analysis of
#' Projects}. Johns Hopkins University Press. ISBN: 9780801816697.
#'
#' @examples
#' r <- calc_npv(investment = 20, annual_benefit = 6,
#'               annual_omc = 0.8, life = 20, discount_rate = 0.12)
#' print(r)
#' head(r$cashflows)
#'
#' @export
calc_npv <- function(investment, annual_benefit, annual_omc = 0,
                     life = 20L, discount_rate = 0.12, residual_value = 0) {
  .check_positive(investment, "investment")
  .check_rate(discount_rate)
  n  <- as.integer(life); r <- discount_rate
  bv <- .expand_vec(annual_benefit, n, "annual_benefit")
  ov <- .expand_vec(annual_omc, n, "annual_omc")
  ts <- seq_len(n); df <- (1 + r)^ts; nv <- bv - ov
  pv <- nv / df; cpv <- cumsum(pv) - investment
  npv <- sum(pv) - investment + residual_value / (1 + r)^n
  structure(
    list(npv = round(npv, 4),
         cashflows = data.frame(year   = ts,
                                benefit = round(bv, 4),
                                omc    = round(ov, 4),
                                net    = round(nv, 4),
                                pv_net = round(pv, 4),
                                cum_pv = round(cpv, 4)),
         decision = if (npv > 0) "Accept (NPV > 0)" else "Reject (NPV <= 0)",
         inputs   = list(investment = investment, life = n,
                         discount_rate = discount_rate)),
    class = "swcEcon_npv")
}

#' @export
print.swcEcon_npv <- function(x, ...) {
  cat("== Net Present Value (swcEcon) ==\n")
  cat(sprintf("  NPV           : %.4f\n", x$npv))
  cat(sprintf("  Discount rate : %.1f%%\n", x$inputs$discount_rate * 100))
  cat(sprintf("  Decision      : %s\n", x$decision))
  invisible(x)
}

#' Internal rate of return for SWC watershed projects
#'
#' Computes the IRR -- the discount rate at which NPV equals zero --
#' using the bisection algorithm of Brent (1973).
#'
#' Benchmarks: 12 per cent (Planning Commission, GoI 2008);
#' 12--15 per cent (NABARD 2019); 10--15 per cent (World Bank 1998).
#'
#' @param investment Numeric. Capital investment.
#' @param annual_benefit Numeric. Annual gross benefit.
#' @param annual_omc Numeric. Annual O&M cost. Default \code{0}.
#' @param life Integer. Project life (years). Default \code{20}.
#' @param lower Numeric. Lower search bound. Default \code{0}.
#' @param upper Numeric. Upper search bound. Default \code{2}.
#'
#' @return A list of class \code{"swcEcon_irr"} with \code{irr},
#'   \code{irr_pct}, \code{converged}, and benchmark comparisons.
#'
#' @references
#' Brent, R.P. (1973). \emph{Algorithms for Minimization Without
#' Derivatives}. Prentice-Hall. ISBN: 9780130223715.
#'
#' GoI (2008). \emph{Guidelines for Economic Analysis of Projects}.
#' Planning Commission of India, New Delhi.
#'
#' NABARD (2019). \emph{Operational Guidelines: Watershed Development Fund}.
#' National Bank for Agriculture and Rural Development, Mumbai.
#'
#' @examples
#' calc_irr(investment = 20, annual_benefit = 6,
#'          annual_omc = 0.8, life = 20)
#'
#' @export
calc_irr <- function(investment, annual_benefit, annual_omc = 0,
                     life = 20L, lower = 0, upper = 2) {
  .check_positive(investment, "investment")
  n  <- as.integer(life)
  bv <- .expand_vec(annual_benefit, n, "annual_benefit")
  ov <- .expand_vec(annual_omc, n, "annual_omc")
  nv <- bv - ov; ts <- seq_len(n)
  fn <- function(r) sum(nv / (1 + r)^ts) - investment
  lo <- lower + 1e-9; hi <- upper - 1e-9
  if (sign(fn(lo)) == sign(fn(hi)))
    return(structure(
      list(irr = NA_real_, irr_pct = NA_real_, converged = FALSE,
           message = "No unique IRR in search interval."),
      class = "swcEcon_irr"))
  for (i in seq_len(120L)) {
    mid <- (lo + hi) / 2
    if ((hi - lo) < 1e-9) break
    if (fn(mid) > 0) lo <- mid else hi <- mid
  }
  irr <- (lo + hi) / 2
  structure(
    list(irr      = round(irr, 6),
         irr_pct  = round(irr * 100, 2),
         converged = TRUE,
         vs_goi_12pct    = if (irr >= 0.12) "Above GoI 12% benchmark"
                           else "Below GoI 12% benchmark",
         vs_nabard_15pct = if (irr >= 0.15) "Above NABARD 15% threshold"
                           else "Below NABARD 15% threshold",
         inputs = list(investment = investment, life = n)),
    class = "swcEcon_irr")
}

#' @export
print.swcEcon_irr <- function(x, ...) {
  cat("== Internal Rate of Return (swcEcon) ==\n")
  if (!isTRUE(x$converged)) { cat("  IRR: Not found\n"); return(invisible(x)) }
  cat(sprintf("  IRR             : %.2f%%\n", x$irr_pct))
  cat(sprintf("  vs GoI 12%%      : %s\n", x$vs_goi_12pct))
  cat(sprintf("  vs NABARD 15%%   : %s\n", x$vs_nabard_15pct))
  invisible(x)
}

#' Payback period for SWC projects
#'
#' Computes simple and discounted payback periods and assesses adoption
#' likelihood. PBP is the strongest predictor of voluntary SWC uptake
#' among smallholders in rainfed India (Joshi et al. 2005).
#'
#' @param investment Numeric. Capital investment.
#' @param annual_benefit Numeric. Annual gross benefit.
#' @param annual_omc Numeric. Annual O&M cost. Default \code{0}.
#' @param life Integer. Project life (years). Default \code{20}.
#' @param discount_rate Numeric. Discount rate. Default \code{0.12}.
#'
#' @return A list of class \code{"swcEcon_pbp"} with \code{simple_pbp},
#'   \code{discounted_pbp}, and \code{adoption}.
#'
#' @references
#' Joshi, P.K., Jha, A.K., Wani, S.P., Joshi, L. and Shiyani, R.L.
#' (2005). \emph{Meta-Analysis to Assess Impact of Watershed Program and
#' People's Participation}. IWMI Research Report 8. ISBN: 9290906677.
#'
#' Singh, A.J., Lal, P. and Sharma, S.K. (2006). Economics of adoption of
#' improved technologies in rainfed farming systems.
#' \emph{Indian Journal of Agricultural Economics}, \bold{61}(3), 420--435.
#'
#' @examples
#' calc_pbp(investment = 20, annual_benefit = 6, annual_omc = 0.8)
#'
#' @export
calc_pbp <- function(investment, annual_benefit, annual_omc = 0,
                     life = 20L, discount_rate = 0.12) {
  .check_positive(investment, "investment")
  .check_rate(discount_rate)
  n  <- as.integer(life)
  bv <- .expand_vec(annual_benefit, n, "annual_benefit")
  ov <- .expand_vec(annual_omc, n, "annual_omc")
  nv <- bv - ov; ts <- seq_len(n)
  spbp <- if (mean(nv) > 0) investment / mean(nv) else Inf
  cpv  <- cumsum(nv / (1 + discount_rate)^ts)
  dpbp <- if (any(cpv >= investment)) which(cpv >= investment)[1L] else Inf
  adopt <- if (spbp <= 3)       "Very likely adoption (PBP <= 3 yr)"
           else if (spbp <= 5)  "Likely adoption (PBP 3-5 yr)"
           else if (spbp <= 8)  "Uncertain (PBP 5-8 yr)"
           else                  "Unlikely voluntary adoption (PBP > 8 yr)"
  structure(
    list(simple_pbp     = round(spbp, 2),
         discounted_pbp = dpbp,
         adoption       = adopt,
         inputs = list(investment = investment, life = n,
                       discount_rate = discount_rate)),
    class = "swcEcon_pbp")
}

#' @export
print.swcEcon_pbp <- function(x, ...) {
  cat("== Payback Period (swcEcon) ==\n")
  cat(sprintf("  Simple PBP     : %.2f yr\n", x$simple_pbp))
  cat(sprintf("  Discounted PBP : %s yr\n",
              if (is.finite(x$discounted_pbp)) x$discounted_pbp
              else "> project life"))
  cat(sprintf("  Adoption       : %s\n", x$adoption))
  invisible(x)
}

#' Marginal rate of return (CIMMYT method)
#'
#' Computes MRR following CIMMYT (1988): the return per unit of additional
#' investment when switching from current practice to a SWC technology.
#'
#' \deqn{MRR = \frac{NB_{with} - NB_{without}}{C_{with} - C_{without}}
#'             \times 100}
#'
#' A minimum acceptable MRR of 100 per cent is recommended by CIMMYT (1988).
#'
#' @param nb_with Numeric. Net benefit per ha with SWC technology.
#' @param nb_without Numeric. Net benefit per ha without SWC.
#' @param cost_with Numeric. Variable cost per ha with SWC.
#' @param cost_without Numeric. Variable cost per ha without SWC.
#' @param min_mrr Numeric. Minimum acceptable MRR (per cent). Default \code{100}.
#'
#' @return A list of class \code{"swcEcon_mrr"} with \code{mrr},
#'   \code{marginal_benefit}, \code{marginal_cost}, and \code{recommendation}.
#'
#' @references
#' CIMMYT (1988). \emph{From Agronomic Data to Farmer Recommendations}.
#' CIMMYT, Mexico DF. ISBN: 9686127127.
#'
#' Byerlee, D. and Collinson, M. (1980). \emph{Planning Technologies
#' Appropriate to Farmers}. CIMMYT, Mexico DF.
#'
#' @examples
#' calc_mrr(nb_with = 18000, nb_without = 11000,
#'          cost_with = 16000, cost_without = 11500)
#'
#' @export
calc_mrr <- function(nb_with, nb_without, cost_with, cost_without,
                     min_mrr = 100) {
  dnb <- nb_with - nb_without
  dc  <- cost_with - cost_without
  if (abs(dc) < .Machine$double.eps) {
    if (dnb > 0) return(structure(
      list(mrr = Inf, marginal_benefit = dnb, marginal_cost = dc,
           recommendation = "Dominates: higher benefit, same cost. Adopt."),
      class = "swcEcon_mrr"))
    stop("Marginal cost is zero and benefit is not positive.", call. = FALSE)
  }
  mrr <- dnb / dc * 100
  rec <- if (dc <= 0 && dnb > 0) "Dominates current practice."
         else if (mrr >= min_mrr)
           sprintf("Recommend adoption: MRR (%.0f%%) >= minimum (%.0f%%)",
                   mrr, min_mrr)
         else
           sprintf("Do not recommend: MRR (%.0f%%) < minimum (%.0f%%)",
                   mrr, min_mrr)
  structure(
    list(mrr              = round(mrr, 2),
         marginal_benefit = round(dnb, 2),
         marginal_cost    = round(dc, 2),
         recommendation   = rec,
         inputs = list(nb_with = nb_with, nb_without = nb_without,
                       cost_with = cost_with, cost_without = cost_without,
                       min_mrr = min_mrr)),
    class = "swcEcon_mrr")
}

#' @export
print.swcEcon_mrr <- function(x, ...) {
  cat("== Marginal Rate of Return -- CIMMYT (swcEcon) ==\n")
  cat(sprintf("  MRR              : %.2f%%\n", x$mrr))
  cat(sprintf("  Marginal benefit : %.2f\n",   x$marginal_benefit))
  cat(sprintf("  Marginal cost    : %.2f\n",   x$marginal_cost))
  cat(sprintf("  Recommendation   : %s\n",     x$recommendation))
  invisible(x)
}

#' Modified benefit-cost ratio
#'
#' Computes the Modified BCR: \eqn{MBCR = (TB - OC) / CC} (Gittinger 1982).
#'
#' @param total_benefit Numeric. Total benefit over project life.
#' @param operating_cost Numeric. Total operating costs over life.
#' @param capital_cost Numeric. Initial capital investment.
#'
#' @return A list of class \code{"swcEcon_mbcr"} with \code{mbcr} and
#'   \code{interpretation}.
#'
#' @references
#' Gittinger, J.P. (1982). \emph{Economic Analysis of Agricultural
#' Projects}, 2nd ed. Johns Hopkins University Press. ISBN: 9780801825439.
#'
#' @examples
#' calc_mbcr(total_benefit = 80, operating_cost = 12, capital_cost = 20)
#'
#' @export
calc_mbcr <- function(total_benefit, operating_cost, capital_cost) {
  .check_positive(capital_cost, "capital_cost")
  mbcr   <- (total_benefit - operating_cost) / capital_cost
  interp <- if (mbcr > 1) "MBCR > 1: capital investment recoverable"
             else "MBCR <= 1: net benefits do not cover capital outlay"
  structure(list(mbcr = round(mbcr, 4), interpretation = interp),
            class = "swcEcon_mbcr")
}

#' @export
print.swcEcon_mbcr <- function(x, ...) {
  cat(sprintf("  MBCR : %.4f -- %s\n", x$mbcr, x$interpretation))
  invisible(x)
}
