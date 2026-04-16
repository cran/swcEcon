# ===========================================================================
# Module 2 -- Soil loss and water valuation (pure ASCII)
# ===========================================================================

#' Economic cost of soil loss using the USLE
#'
#' Estimates annual economic cost of soil loss using the Universal Soil
#' Loss Equation (Wischmeier and Smith 1978) and converts the reduction
#' achieved by a SWC measure to monetary value.
#'
#' \deqn{A = R \cdot K \cdot LS \cdot C \cdot P \quad (t/ha/yr)}
#'
#' The annual economic benefit = (A_pre - A_post) x area x nutrient cost.
#'
#' @param R Numeric. Rainfall erosivity factor (MJ mm / ha hr yr). Use
#'   \code{\link{rainfall_erosivity_india}} for Indian district values.
#' @param K Numeric. Soil erodibility factor. Use
#'   \code{\link{usle_india_soils}} for Indian soil orders.
#' @param LS Numeric. Slope length-gradient factor (dimensionless).
#' @param C_pre Numeric. Cover-management factor before SWC.
#' @param C_post Numeric. Cover-management factor after SWC.
#' @param P_pre Numeric. Support practice factor before SWC. Default \code{1.0}.
#' @param P_post Numeric. Support practice factor after SWC. Default \code{0.5}.
#' @param area_ha Numeric. Treatment area (ha). Default \code{1}.
#' @param nutrient_cost_per_t Numeric. Nutrient replacement cost per tonne
#'   of soil (INR/t). Default \code{1000}.
#' @param years Numeric. Annualisation multiplier. Default \code{1}.
#'
#' @return A list of class \code{"swcEcon_soil"} with \code{soil_loss_pre},
#'   \code{soil_loss_post}, \code{soil_saved_ha}, \code{soil_saved_total},
#'   \code{annual_benefit_inr}, and \code{pct_reduction}.
#'
#' @references
#' Wischmeier, W.H. and Smith, D.D. (1978). \emph{Predicting Rainfall
#' Erosion Losses}. USDA Agriculture Handbook No. 537. ISBN: 0160016258.
#'
#' Singh, G., Babu, R., Narain, P., Bhushan, L.S. and Abrol, I.P. (1992).
#' Soil erosion rates in India. \emph{Journal of Soil and Water
#' Conservation}, \bold{47}(1), 97--99.
#'
#' Katyal, J.C. and Sharma, B.D. (1991). Nutrients in soil fertility.
#' \emph{Fertiliser News}, \bold{36}(4), 13--24.
#'
#' @examples
#' data(usle_india_soils)
#' K <- usle_india_soils[usle_india_soils$soil_series == "Vertisols", "k_mean"]
#' calc_soil_loss_cost(R = 720, K = K, LS = 4.2,
#'                     C_pre = 0.35, C_post = 0.18,
#'                     P_pre = 1.0, P_post = 0.5, area_ha = 500)
#'
#' @export
calc_soil_loss_cost <- function(R, K, LS, C_pre, C_post,
                                P_pre = 1.0, P_post = 0.5,
                                area_ha = 1,
                                nutrient_cost_per_t = 1000,
                                years = 1) {
  for (nm in c("R", "K", "LS", "C_pre", "C_post", "area_ha"))
    .check_positive(get(nm), nm)
  A_pre  <- R * K * LS * C_pre  * P_pre
  A_post <- R * K * LS * C_post * P_post
  saved_ha    <- max(A_pre - A_post, 0)
  saved_total <- saved_ha * area_ha
  benefit_inr <- saved_total * nutrient_cost_per_t * years
  pct_red     <- if (A_pre > 0) (A_pre - A_post) / A_pre * 100 else 0
  structure(
    list(soil_loss_pre      = round(A_pre, 3),
         soil_loss_post     = round(A_post, 3),
         soil_saved_ha      = round(saved_ha, 3),
         soil_saved_total   = round(saved_total, 2),
         annual_benefit_inr = round(benefit_inr, 0),
         pct_reduction      = round(pct_red, 1),
         inputs = list(R = R, K = K, LS = LS, C_pre = C_pre,
                       C_post = C_post, P_pre = P_pre, P_post = P_post,
                       area_ha = area_ha,
                       nutrient_cost_per_t = nutrient_cost_per_t)),
    class = "swcEcon_soil")
}

#' @export
print.swcEcon_soil <- function(x, ...) {
  cat("== USLE Soil Loss Economics (swcEcon) ==\n")
  cat(sprintf("  Soil loss pre  : %.3f t/ha/yr\n", x$soil_loss_pre))
  cat(sprintf("  Soil loss post : %.3f t/ha/yr\n", x$soil_loss_post))
  cat(sprintf("  Soil saved     : %.3f t/ha/yr (%.1f%% reduction)\n",
              x$soil_saved_ha, x$pct_reduction))
  cat(sprintf("  Annual benefit : INR %.0f\n", x$annual_benefit_inr))
  invisible(x)
}

#' Nutrient replacement cost from soil erosion
#'
#' Estimates the annual economic cost of NPK nutrients lost through
#' soil erosion based on soil nutrient content and fertiliser prices.
#'
#' @param soil_loss_t_ha Numeric. Annual soil loss (t/ha/yr).
#' @param area_ha Numeric. Catchment area (ha).
#' @param n_kg_per_t Numeric. N per tonne of soil (kg/t). Default \code{0.5}.
#' @param p_kg_per_t Numeric. P per tonne (kg/t). Default \code{0.08}.
#' @param k_kg_per_t Numeric. K per tonne (kg/t). Default \code{1.2}.
#' @param n_price Numeric. N fertiliser price (INR/kg). Default \code{20}.
#' @param p_price Numeric. P fertiliser price (INR/kg). Default \code{50}.
#' @param k_price Numeric. K fertiliser price (INR/kg). Default \code{25}.
#'
#' @return A named list with nutrient quantities lost and replacement costs.
#'
#' @references
#' Katyal, J.C. and Sharma, B.D. (1991). Nutrients in soil fertility.
#' \emph{Fertiliser News}, \bold{36}(4), 13--24.
#'
#' @examples
#' data(usle_india_soils)
#' s <- usle_india_soils[usle_india_soils$soil_series == "Alfisols", ]
#' calc_nutrient_cost(soil_loss_t_ha = 12, area_ha = 200,
#'                    n_kg_per_t = s$n_kg_per_t,
#'                    p_kg_per_t = s$p_kg_per_t,
#'                    k_kg_per_t = s$k_kg_per_t)
#'
#' @export
calc_nutrient_cost <- function(soil_loss_t_ha, area_ha,
                               n_kg_per_t = 0.5, p_kg_per_t = 0.08,
                               k_kg_per_t = 1.2, n_price = 20,
                               p_price = 50, k_price = 25) {
  .check_positive(soil_loss_t_ha, "soil_loss_t_ha")
  .check_positive(area_ha, "area_ha")
  total_t <- soil_loss_t_ha * area_ha
  n_lost <- total_t * n_kg_per_t
  p_lost <- total_t * p_kg_per_t
  k_lost <- total_t * k_kg_per_t
  cost_n <- n_lost * n_price
  cost_p <- p_lost * p_price
  cost_k <- k_lost * k_price
  total  <- cost_n + cost_p + cost_k
  list(n_lost_kg       = round(n_lost, 1),
       p_lost_kg       = round(p_lost, 1),
       k_lost_kg       = round(k_lost, 1),
       cost_n_inr      = round(cost_n, 0),
       cost_p_inr      = round(cost_p, 0),
       cost_k_inr      = round(cost_k, 0),
       total_cost_inr  = round(total, 0),
       cost_per_ha_inr = round(total / area_ha, 0))
}

#' Groundwater recharge and runoff harvesting value
#'
#' Estimates annual economic value of water benefits from a SWC
#' watershed intervention.
#'
#' Runoff volume (m3/yr) = RC x P x A x 10.
#' Annual water benefit = (Q_harvest + Q_recharge) x water_value.
#'
#' @param area_ha Numeric. Watershed area (ha).
#' @param rainfall_mm Numeric. Mean annual rainfall (mm).
#' @param rc_pre Numeric. Runoff coefficient before SWC (0--1). Default \code{0.35}.
#' @param rc_post Numeric. Runoff coefficient after SWC (0--1). Default \code{0.20}.
#' @param harvest_pct Numeric. Percentage of reduced runoff harvested. Default \code{45}.
#' @param gw_recharge_pct Numeric. Percentage percolating to groundwater. Default \code{20}.
#' @param water_value_m3 Numeric. Value of water (INR/m3). Default \code{3.5}.
#'
#' @return A list of class \code{"swcEcon_water"} with runoff volumes and
#'   \code{annual_benefit_inr}.
#'
#' @references
#' Joshi, P.K., Jha, A.K., Wani, S.P., Joshi, L. and Shiyani, R.L.
#' (2005). \emph{Meta-Analysis to Assess Impact of Watershed Program and
#' People's Participation}. IWMI Research Report 8. ISBN: 9290906677.
#'
#' @examples
#' data(rainfall_erosivity_india)
#' rf <- rainfall_erosivity_india[
#'   rainfall_erosivity_india$district == "Pune", "annual_rf_mm"]
#' calc_water_value(area_ha = 500, rainfall_mm = rf,
#'                  rc_pre = 0.35, rc_post = 0.20)
#'
#' @export
calc_water_value <- function(area_ha, rainfall_mm, rc_pre = 0.35,
                             rc_post = 0.20, harvest_pct = 45,
                             gw_recharge_pct = 20, water_value_m3 = 3.5) {
  .check_positive(area_ha, "area_ha")
  .check_positive(rainfall_mm, "rainfall_mm")
  q_pre      <- rc_pre  * rainfall_mm * area_ha * 10
  q_post     <- rc_post * rainfall_mm * area_ha * 10
  q_reduced  <- max(q_pre - q_post, 0)
  q_harvest  <- q_reduced * harvest_pct / 100
  q_recharge <- q_reduced * gw_recharge_pct / 100
  benefit    <- (q_harvest + q_recharge) * water_value_m3
  structure(
    list(runoff_pre_m3      = round(q_pre, 0),
         runoff_post_m3     = round(q_post, 0),
         runoff_reduced_m3  = round(q_reduced, 0),
         water_harvested_m3 = round(q_harvest, 0),
         gw_recharge_m3     = round(q_recharge, 0),
         annual_benefit_inr = round(benefit, 0),
         inputs = list(area_ha = area_ha, rainfall_mm = rainfall_mm,
                       rc_pre = rc_pre, rc_post = rc_post,
                       water_value_m3 = water_value_m3)),
    class = "swcEcon_water")
}

#' @export
print.swcEcon_water <- function(x, ...) {
  cat("== Water Valuation (swcEcon) ==\n")
  cat(sprintf("  Runoff reduced  : %s m3/yr\n",
              format(x$runoff_reduced_m3, big.mark = ",")))
  cat(sprintf("  Water harvested : %s m3/yr\n",
              format(x$water_harvested_m3, big.mark = ",")))
  cat(sprintf("  GW recharge     : %s m3/yr\n",
              format(x$gw_recharge_m3, big.mark = ",")))
  cat(sprintf("  Annual benefit  : INR %s\n",
              format(x$annual_benefit_inr, big.mark = ",")))
  invisible(x)
}

#' Additional crop income from SWC-enabled irrigation
#'
#' @param irrig_area_ha Numeric. Additional irrigated area (ha).
#' @param yield_increase_t_ha Numeric. Yield increase (t/ha).
#' @param crop_price_inr_t Numeric. Farm-gate crop price (INR/t).
#' @param input_cost_inr_ha Numeric. Additional input cost (INR/ha).
#'   Default \code{8000}.
#'
#' @return A named list with gross, additional cost, and net benefit.
#'
#' @references
#' Joshi, P.K., Jha, A.K., Wani, S.P., Joshi, L. and Shiyani, R.L.
#' (2005). \emph{Meta-Analysis to Assess Impact of Watershed Program and
#' People's Participation}. IWMI Research Report 8. ISBN: 9290906677.
#'
#' @examples
#' calc_irrigation_benefit(irrig_area_ha = 80, yield_increase_t_ha = 1.6,
#'                          crop_price_inr_t = 18000, input_cost_inr_ha = 8000)
#'
#' @export
calc_irrigation_benefit <- function(irrig_area_ha, yield_increase_t_ha,
                                    crop_price_inr_t, input_cost_inr_ha = 8000) {
  .check_positive(irrig_area_ha, "irrig_area_ha")
  .check_positive(yield_increase_t_ha, "yield_increase_t_ha")
  .check_positive(crop_price_inr_t, "crop_price_inr_t")
  gross <- irrig_area_ha * yield_increase_t_ha * crop_price_inr_t
  cost  <- irrig_area_ha * input_cost_inr_ha
  net   <- gross - cost
  list(gross_benefit_inr   = round(gross, 0),
       additional_cost_inr = round(cost, 0),
       net_benefit_inr     = round(net, 0),
       net_benefit_per_ha  = round(net / irrig_area_ha, 0))
}

#' Employment generation ratio for SWC projects
#'
#' Computes the Employment Generation Ratio (EGR) and checks compliance
#' with the MGNREGS 60 per cent labour norm.
#'
#' \deqn{EGR = \frac{\text{Person-days}}{\text{Investment (INR lakh)}}}
#'
#' @param employment_days Numeric. Total person-days generated.
#' @param investment_lakh Numeric. Total investment (INR lakh).
#' @param wages_per_day Numeric. Daily wage rate (INR). Default \code{250}.
#'
#' @return A named list with \code{egr_days_per_lakh}, \code{total_wage_bill_inr},
#'   \code{labour_share_pct}, and \code{mgnregs_60pct_norm}.
#'
#' @references
#' GoI (2023). \emph{Mahatma Gandhi National Rural Employment Guarantee
#' Scheme: Operational Guidelines}, 4th ed. Ministry of Rural Development,
#' New Delhi.
#'
#' NABARD (2019). \emph{Operational Guidelines: Watershed Development Fund}.
#' National Bank for Agriculture and Rural Development, Mumbai.
#'
#' @examples
#' calc_employment(employment_days = 45000, investment_lakh = 50,
#'                 wages_per_day = 250)
#'
#' @export
calc_employment <- function(employment_days, investment_lakh,
                            wages_per_day = 250) {
  .check_positive(employment_days, "employment_days")
  .check_positive(investment_lakh, "investment_lakh")
  egr        <- employment_days / investment_lakh
  wage_bill  <- employment_days * wages_per_day
  labour_pct <- wage_bill / (investment_lakh * 1e5) * 100
  list(egr_days_per_lakh   = round(egr, 1),
       total_wage_bill_inr = round(wage_bill, 0),
       labour_share_pct    = round(labour_pct, 1),
       mgnregs_60pct_norm  = if (labour_pct >= 60)
         "Meets MGNREGS 60% labour norm"
         else "Does NOT meet MGNREGS 60% labour norm")
}
