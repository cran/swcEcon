# ===========================================================================
# swcEcon dataset documentation
# KEY: use NULL sentinel + @name + @docType data + @usage
# This prevents roxygen2 from evaluating "dataset_name" as an R object
# during devtools::document(), which would fail if data is not loaded.
# ===========================================================================

#' State-wise SWC watershed economic benchmarks for India
#'
#' Typical ranges of BCR, IRR, unit cost, employment generation ratio, and
#' payback period for watershed SWC projects across ten major Indian states.
#' Compiled from published government evaluation reports.
#'
#' @name swc_benchmarks
#' @docType data
#' @usage data(swc_benchmarks)
#'
#' @format A data frame with 10 rows and 10 variables:
#' \describe{
#'   \item{state}{Character. State name.}
#'   \item{agro_zone}{Character. Agro-ecological zone.}
#'   \item{annual_rainfall_mm}{Numeric. Mean annual rainfall (mm).}
#'   \item{bcr_min}{Numeric. Minimum BCR from evaluated projects.}
#'   \item{bcr_max}{Numeric. Maximum BCR.}
#'   \item{bcr_typical}{Numeric. Median BCR across evaluations.}
#'   \item{irr_pct}{Numeric. Typical IRR (per cent).}
#'   \item{cost_per_ha}{Numeric. Investment cost per ha (INR).}
#'   \item{egr_person_days_per_lakh}{Numeric. Person-days per INR lakh.}
#'   \item{pbp_years}{Numeric. Typical payback period (years).}
#' }
#'
#' @details
#' Data status: Real -- public domain government documents.
#'
#' Compiled from NABARD WDF Annual Reports 2010--2022
#' (National Bank for Agriculture and Rural Development), PMKSY-WDC Progress Reports
#' (\url{https://dolr.gov.in}), and CRIDA Technical Bulletins (ICAR).
#' All BCR values computed at 12 per cent discount rate.
#'
#' @source
#' NABARD WDF Annual Reports 2010--2022 (public domain).
#' PMKSY-WDC Progress Reports, GoI (public domain).
#'
#' @references
#' NABARD (2019). \emph{Operational Guidelines: Watershed Development Fund}.
#' National Bank for Agriculture and Rural Development, Mumbai.
#'
#' GoI (2015). \emph{Common Guidelines for Watershed Development Projects
#' under PMKSY-WDC}. Ministry of Rural Development, New Delhi.
#'
#' @keywords datasets
#' @examples
#' data(swc_benchmarks)
#' swc_benchmarks[swc_benchmarks$bcr_typical >= 2.0,
#'                c("state", "bcr_typical", "irr_pct")]
NULL  # swc_benchmarks


#' USLE erodibility and nutrient parameters for Indian soil orders
#'
#' Soil erodibility K-factor ranges and NPK nutrient content for eight
#' major soil orders in Indian watersheds.
#'
#' @name usle_india_soils
#' @docType data
#' @usage data(usle_india_soils)
#'
#' @format A data frame with 8 rows and 11 variables:
#' \describe{
#'   \item{soil_series}{Character. Soil order (USDA classification).}
#'   \item{soil_order}{Character. Common Indian name.}
#'   \item{states_typical}{Character. States where order predominates.}
#'   \item{k_min}{Numeric. Minimum K-factor (t ha hr / ha MJ mm).}
#'   \item{k_max}{Numeric. Maximum K-factor.}
#'   \item{k_mean}{Numeric. Mean K-factor for use when site data unavailable.}
#'   \item{oc_pct}{Numeric. Typical organic carbon (per cent).}
#'   \item{t_value}{Numeric. Permissible soil loss (t/ha/yr).}
#'   \item{n_kg_per_t}{Numeric. N per tonne of soil (kg/t).}
#'   \item{p_kg_per_t}{Numeric. P per tonne (kg/t).}
#'   \item{k_kg_per_t}{Numeric. K per tonne (kg/t).}
#' }
#'
#' @details
#' Data status: Real -- public domain scientific literature.
#'
#' K-factor values from NBSS and LUP Technical Bulletin No. 132 (ICAR)
#' and Singh et al. (1992). Nutrient content from Katyal and Sharma (1991).
#'
#' @source
#' NBSS and LUP (2002). \emph{Soil Erodibility (K Factor) of Different
#' Soils of India}. Technical Bulletin 132. ICAR, Nagpur.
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
#' @keywords datasets
#' @examples
#' data(usle_india_soils)
#' usle_india_soils[usle_india_soils$soil_series == "Vertisols", ]
NULL  # usle_india_soils


#' Rainfall erosivity (R-factor) for 20 Indian watershed districts
#'
#' USLE R-factor and climatological parameters for 20 representative
#' watershed districts across major Indian agro-ecological zones.
#'
#' @name rainfall_erosivity_india
#' @docType data
#' @usage data(rainfall_erosivity_india)
#'
#' @format A data frame with 20 rows and 8 variables:
#' \describe{
#'   \item{district}{Character. District headquarters name.}
#'   \item{state}{Character. State name.}
#'   \item{lat}{Numeric. Latitude, decimal degrees (WGS84).}
#'   \item{lon}{Numeric. Longitude, decimal degrees (WGS84).}
#'   \item{annual_rf_mm}{Numeric. Mean annual rainfall (mm), 1981--2010.}
#'   \item{r_factor}{Numeric. USLE R-factor (MJ mm / ha hr yr).}
#'   \item{kharif_pct}{Numeric. June--September rainfall (per cent).}
#'   \item{mean_temp_c}{Numeric. Mean annual temperature (degrees C).}
#' }
#'
#' @details
#' Data status: Real -- derived from public domain data using published
#' peer-reviewed formulae.
#'
#' R-factor computed using Modified Fournier Index (MFI) and the
#' regression: R = 38.46 + 3.48 x MFI (Bhattacharyya et al. 2010).
#' Rainfall normals from IMD 0.25-degree gridded dataset, 1981--2010.
#'
#' @source
#' IMD 0.25-degree gridded rainfall, 1981--2010. India Meteorological
#' Department, Pune (public domain). \url{https://imdpune.gov.in}
#'
#' @references
#' Bhattacharyya, T., Pal, D.K., Mandal, C. and others (2010). Soils of
#' India: Historical perspective, classification and recent advances.
#' \emph{Current Science}, \bold{98}(9), 1248--1257.
#'
#' Pai, D.S. and others (2014). Development of a new high spatial
#' resolution long period daily gridded rainfall data set over India.
#' \emph{Mausam}, \bold{65}(1), 1--18.
#'
#' @keywords datasets
#' @examples
#' data(rainfall_erosivity_india)
#' rainfall_erosivity_india[rainfall_erosivity_india$r_factor > 900,
#'   c("district", "state", "r_factor")]
NULL  # rainfall_erosivity_india


#' SWC measure unit cost norms (PMKSY-WDC 2015, updated to 2024)
#'
#' Standard unit costs for 18 common SWC structures from PMKSY-WDC
#' Common Guidelines (GoI 2015), updated to 2024 using RBI CPI.
#'
#' @name swc_cost_norms
#' @docType data
#' @usage data(swc_cost_norms)
#'
#' @format A data frame with 18 rows and 7 variables:
#' \describe{
#'   \item{measure}{Character. SWC measure name.}
#'   \item{unit}{Character. Cost basis: per unit or per ha.}
#'   \item{norm_2015_inr}{Numeric. PMKSY-WDC 2015 unit cost (INR).}
#'   \item{norm_2024_inr}{Numeric. Estimated 2024 unit cost (INR).}
#'   \item{design_life_yr}{Numeric. Expected design life (years).}
#'   \item{omc_pct_capital}{Numeric. Annual O&M as per cent of capital.}
#'   \item{labour_pct}{Numeric. Labour as per cent of total cost.}
#' }
#'
#' @details
#' Data status: Real -- public domain Government of India guidelines.
#'
#' Unit costs from PMKSY-WDC Common Guidelines (GoI 2015), available
#' at \url{https://dolr.gov.in}. The 2024 estimates apply a CPI
#' inflation factor of 1.65 (RBI CPI April 2015 to April 2024).
#'
#' @source
#' GoI (2015). \emph{Common Guidelines for Watershed Development Projects
#' under PMKSY-WDC}. Ministry of Rural Development, New Delhi.
#' Available at \url{https://dolr.gov.in}.
#'
#' @references
#' GoI (2015). \emph{Common Guidelines for Watershed Development Projects
#' under PMKSY-WDC}. Ministry of Rural Development, New Delhi.
#'
#' CSWCRTI (2019). \emph{Technical Manual on Soil and Water Conservation
#' Structures}. ICAR, Dehradun (public domain).
#'
#' @keywords datasets
#' @examples
#' data(swc_cost_norms)
#' swc_cost_norms[swc_cost_norms$design_life_yr >= 20,
#'                c("measure", "norm_2024_inr", "design_life_yr")]
NULL  # swc_cost_norms


#' Simulated watershed SWC project evaluation dataset
#'
#' A hypothetically generated dataset of 50 simulated SWC project
#' evaluations for package illustration. Not real project data.
#'
#' @name watershed_projects
#' @docType data
#' @usage data(watershed_projects)
#'
#' @format A data frame with 50 rows and 18 variables:
#' \describe{
#'   \item{project_id}{Character. Identifier (WS001--WS050).}
#'   \item{state}{Character. Simulated state name.}
#'   \item{swc_measure}{Character. Primary SWC measure.}
#'   \item{area_ha}{Numeric. Watershed area (ha).}
#'   \item{investment_lakh}{Numeric. Capital investment (INR lakh).}
#'   \item{annual_benefit_lakh}{Numeric. Annual gross benefit (INR lakh).}
#'   \item{annual_omc_lakh}{Numeric. Annual O&M cost (INR lakh).}
#'   \item{discount_rate_pct}{Numeric. Discount rate (per cent).}
#'   \item{project_life}{Numeric. Design life (years).}
#'   \item{soil_loss_pre}{Numeric. Pre-SWC soil loss (t/ha/yr).}
#'   \item{soil_loss_post}{Numeric. Post-SWC soil loss (t/ha/yr).}
#'   \item{gw_level_change_m}{Numeric. Groundwater level change (m).}
#'   \item{irrig_area_added_ha}{Numeric. Additional irrigated area (ha).}
#'   \item{employment_days}{Numeric. Employment generated (person-days).}
#'   \item{hh_benefited}{Numeric. Beneficiary households.}
#'   \item{bcr}{Numeric. Computed benefit-cost ratio.}
#'   \item{npv_lakh}{Numeric. Net present value (INR lakh).}
#'   \item{pbp_years}{Numeric. Simple payback period (years).}
#' }
#'
#' @details
#' Data status: HYPOTHETICALLY GENERATED. Not real project data.
#'
#' Generated with \code{set.seed(2025)}. Parameter distributions
#' calibrated to NABARD WDF project characteristics (Joshi et al. 2005).
#' See \code{data-raw/generate_all_datasets.R}.
#'
#' @source Hypothetical. See \code{data-raw/generate_all_datasets.R}.
#'
#' @references
#' Joshi, P.K., Jha, A.K., Wani, S.P., Joshi, L. and Shiyani, R.L.
#' (2005). \emph{Meta-Analysis to Assess Impact of Watershed Program and
#' People's Participation}. IWMI Research Report 8. ISBN: 9290906677.
#'
#' @keywords datasets
#' @examples
#' data(watershed_projects)
#' summary(watershed_projects$bcr)
#' aggregate(bcr ~ swc_measure, data = watershed_projects, FUN = mean)
NULL  # watershed_projects


#' Simulated farm-level SWC adoption survey dataset
#'
#' A hypothetically generated survey of 120 farm households from four
#' Indian states. SWC adoption modelled via logistic regression.
#' Not real survey data.
#'
#' @name farmer_adoption
#' @docType data
#' @usage data(farmer_adoption)
#'
#' @format A data frame with 120 rows and 10 variables:
#' \describe{
#'   \item{farmer_id}{Character. Farmer identifier.}
#'   \item{state}{Character. State (Maharashtra, Rajasthan, Karnataka, MP).}
#'   \item{farm_size_ha}{Numeric. Farm area (ha).}
#'   \item{education_yrs}{Integer. Years of formal education.}
#'   \item{annual_income_lakh}{Numeric. Annual household income (INR lakh).}
#'   \item{credit_access}{Character. Institutional credit access (Yes/No).}
#'   \item{extension_visits}{Integer. Extension agent visits per year.}
#'   \item{yield_pre_kharif}{Numeric. Kharif yield before SWC (t/ha).}
#'   \item{adopted_swc}{Integer. Adoption: 1 = adopted, 0 = not adopted.}
#'   \item{yield_post_kharif}{Numeric. Kharif yield after SWC (t/ha);
#'     \code{NA} for non-adopters.}
#' }
#'
#' @details
#' Data status: HYPOTHETICALLY GENERATED. Not real survey data.
#'
#' Adoption logit model:
#' \deqn{logit(p) = -1.2 + 0.15 \cdot size + 0.08 \cdot edu +
#'   0.20 \cdot income + 0.60 \cdot credit + 0.18 \cdot extension}
#'
#' Simulated adoption rate approx. 63 per cent. \code{set.seed(2025)}.
#'
#' @source Hypothetical. See \code{data-raw/generate_all_datasets.R}.
#'
#' @references
#' Joshi, P.K., Jha, A.K., Wani, S.P., Joshi, L. and Shiyani, R.L.
#' (2005). \emph{Meta-Analysis to Assess Impact of Watershed Program and
#' People's Participation}. IWMI Research Report 8. ISBN: 9290906677.
#'
#' Singh, A.J., Lal, P. and Sharma, S.K. (2006). Economics of adoption
#' of improved technologies in rainfed farming systems.
#' \emph{Indian Journal of Agricultural Economics}, \bold{61}(3), 420--435.
#'
#' @keywords datasets
#' @examples
#' data(farmer_adoption)
#' mean(farmer_adoption$adopted_swc)
#' aggregate(adopted_swc ~ state, data = farmer_adoption, FUN = mean)
NULL  # farmer_adoption
