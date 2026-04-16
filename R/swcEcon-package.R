#' swcEcon: Economic Analysis of Soil and Water Conservation Measures
#'
#' Provides functions and benchmark datasets for the economic appraisal of
#' soil and water conservation (SWC) measures in watershed development
#' projects. Functions cover financial appraisal (BCR, NPV, IRR, PBP, MRR),
#' soil loss valuation (USLE), water resource valuation, employment
#' generation, sensitivity analysis, switching value, Monte Carlo simulation,
#' a full pipeline runner, and automated HTML report generation.
#'
#' @references
#' Brent, R.P. (1973). \emph{Algorithms for Minimization Without
#' Derivatives}. Prentice-Hall. ISBN: 9780130223715.
#'
#' CIMMYT (1988). \emph{From Agronomic Data to Farmer Recommendations}.
#' CIMMYT, Mexico DF. ISBN: 9686127127.
#'
#' Gittinger, J.P. (1982). \emph{Economic Analysis of Agricultural
#' Projects}, 2nd ed. Johns Hopkins University Press. ISBN: 9780801825439.
#'
#' GoI (2015). \emph{Common Guidelines for Watershed Development Projects
#' under PMKSY-WDC}. Ministry of Rural Development, New Delhi.
#'
#' Joshi, P.K., Jha, A.K., Wani, S.P., Joshi, L. and Shiyani, R.L. (2005).
#' \emph{Meta-Analysis to Assess Impact of Watershed Program and People's
#' Participation}. IWMI Research Report 8. ISBN: 9290906677.
#'
#' NABARD (2019). \emph{Operational Guidelines: Watershed Development Fund}.
#' National Bank for Agriculture and Rural Development, Mumbai.
#'
#' Squire, L. and van der Tak, H.G. (1975). \emph{Economic Analysis of
#' Projects}. Johns Hopkins University Press. ISBN: 9780801816697.
#'
#' Wischmeier, W.H. and Smith, D.D. (1978). \emph{Predicting Rainfall
#' Erosion Losses}. USDA Agriculture Handbook No. 537. ISBN: 0160016258.
#'
"_PACKAGE"

#' @importFrom stats rnorm runif median quantile uniroot sd var
#'   complete.cases na.omit pnorm setNames optimize
#' @importFrom graphics plot hist barplot lines abline legend par axis
#'   title mtext
#' @importFrom grDevices dev.off png
#' @importFrom utils head tail write.csv
NULL
