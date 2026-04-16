# ===========================================================================
# Module 5 -- Pipeline and HTML report (pure ASCII)
# ===========================================================================

#' Run the complete swcEcon economic appraisal pipeline
#'
#' Runs BCR, NPV, IRR, payback period, switching value, and optionally
#' sensitivity analysis and Monte Carlo simulation in a single call.
#'
#' @param investment Numeric. Capital investment.
#' @param annual_benefit Numeric. Annual gross benefit.
#' @param annual_omc Numeric. Annual O&M cost. Default \code{0}.
#' @param life Integer. Project life (years). Default \code{20}.
#' @param discount_rate Numeric. Discount rate. Default \code{0.12}.
#' @param project_name Character. Project label. Default \code{"SWC Project"}.
#' @param include_sensitivity Logical. Run sensitivity analysis. Default \code{TRUE}.
#' @param include_monte_carlo Logical. Run Monte Carlo. Default \code{FALSE}.
#' @param n_sim Integer. Monte Carlo iterations. Default \code{2000}.
#' @param ... Reserved for future use.
#'
#' @return A list of class \code{"swcEcon_pipeline"} with \code{steps}
#'   (sub-module results), \code{summary} (data frame), and metadata.
#'
#' @examples
#' \donttest{
#' pl <- run_swc_pipeline(
#'   investment     = 20,
#'   annual_benefit = 6,
#'   annual_omc     = 0.8,
#'   project_name   = "Hypothetical Check Dam Project",
#'   include_sensitivity  = FALSE,
#'   include_monte_carlo  = FALSE
#' )
#' print(pl)
#' }
#'
#' @export
run_swc_pipeline <- function(investment, annual_benefit, annual_omc = 0,
                              life = 20L, discount_rate = 0.12,
                              project_name = "SWC Project",
                              include_sensitivity = TRUE,
                              include_monte_carlo = FALSE,
                              n_sim = 2000L, ...) {
  message(sprintf("Running swcEcon pipeline: %s", project_name))
  steps <- list()

  message("  [1/6] BCR and NPV ...")
  steps$bcr <- tryCatch(
    calc_bcr(investment, annual_benefit, annual_omc, life, discount_rate),
    error = function(e) { message("    Skipped: ", e$message); NULL })
  steps$npv <- tryCatch(
    calc_npv(investment, annual_benefit, annual_omc, life, discount_rate),
    error = function(e) { message("    Skipped: ", e$message); NULL })

  message("  [2/6] IRR ...")
  steps$irr <- tryCatch(
    calc_irr(investment, annual_benefit, annual_omc, life),
    error = function(e) { message("    Skipped: ", e$message); NULL })

  message("  [3/6] Payback period ...")
  steps$pbp <- tryCatch(
    calc_pbp(investment, annual_benefit, annual_omc, life, discount_rate),
    error = function(e) { message("    Skipped: ", e$message); NULL })

  message("  [4/6] Switching value ...")
  steps$sv <- tryCatch(
    calc_switching_value(investment, annual_benefit, annual_omc,
                          life, discount_rate),
    error = function(e) { message("    Skipped: ", e$message); NULL })

  if (include_sensitivity) {
    message("  [5/6] Sensitivity analysis ...")
    steps$sensitivity <- tryCatch(
      sensitivity_analysis(investment, annual_benefit, annual_omc,
                            life, discount_rate),
      error = function(e) { message("    Skipped: ", e$message); NULL })
  } else { message("  [5/6] Sensitivity skipped."); steps$sensitivity <- NULL }

  if (include_monte_carlo) {
    message(sprintf("  [6/6] Monte Carlo (%d runs) ...", n_sim))
    steps$monte_carlo <- tryCatch(
      monte_carlo_swc(inv_mean = investment, ben_mean = annual_benefit,
                       omc_mean = annual_omc,
                       life_min = max(life - 3L, 5L), life_max = life + 3L,
                       n_sim = n_sim),
      error = function(e) { message("    Skipped: ", e$message); NULL })
  } else { message("  [6/6] Monte Carlo skipped."); steps$monte_carlo <- NULL }

  bcr_v <- if (!is.null(steps$bcr)) steps$bcr$bcr else NA_real_
  npv_v <- if (!is.null(steps$npv)) steps$npv$npv else NA_real_
  irr_v <- if (!is.null(steps$irr) && isTRUE(steps$irr$converged))
              steps$irr$irr_pct else NA_real_
  pbp_v <- if (!is.null(steps$pbp)) steps$pbp$simple_pbp else NA_real_
  sv_c  <- if (!is.null(steps$sv))  steps$sv$sv_cost_pct    else NA_real_
  sv_b  <- if (!is.null(steps$sv))  steps$sv$sv_benefit_pct else NA_real_

  st <- function(v, hi, ok, dir = "high") {
    if (is.na(v)) return("NA")
    if (dir == "high") {
      if (v >= hi) "GOOD" else if (v >= ok) "OK" else "FAIL"
    } else {
      if (v <= hi) "GOOD" else if (v <= ok) "OK" else "FAIL"
    }
  }
  summary_df <- data.frame(
    indicator = c("BCR", "NPV", "IRR (%)", "PBP (yr)",
                  "SV cost (%)", "SV ben (%)"),
    value     = round(c(bcr_v, npv_v, irr_v, pbp_v, sv_c, sv_b), 3),
    status    = c(st(bcr_v, 1.5, 1.0), st(npv_v, 0, 0),
                  st(irr_v, 15, 12),   st(pbp_v, 5, 8, "low"),
                  st(sv_c,  25, 10),   st(sv_b,  25, 10)),
    stringsAsFactors = FALSE)

  structure(
    list(project_name   = project_name,
         investment     = investment,
         annual_benefit = annual_benefit,
         annual_omc     = annual_omc,
         life           = life,
         discount_rate  = discount_rate,
         steps          = steps,
         summary        = summary_df,
         timestamp      = Sys.time()),
    class = "swcEcon_pipeline")
}

#' @export
print.swcEcon_pipeline <- function(x, ...) {
  cat("=============================================\n")
  cat(sprintf("  swcEcon Pipeline: %s\n", x$project_name))
  cat("=============================================\n")
  cat(sprintf("  Investment    : %.2f  |  Life: %d yr\n",
              x$investment, x$life))
  cat(sprintf("  Discount rate : %.1f%%  |  Annual benefit: %.2f\n\n",
              x$discount_rate * 100, x$annual_benefit))
  print(x$summary, row.names = FALSE)
  invisible(x)
}

#' Generate an automated HTML economic appraisal report
#'
#' Produces a self-contained HTML report from a
#' \code{\link{run_swc_pipeline}} result, formatted for NABARD and
#' PMKSY-WDC project proposals.
#'
#' @param pipeline An object of class \code{"swcEcon_pipeline"}.
#' @param output_file Character. Output HTML path.
#'   Default \code{"swcEcon_report.html"}.
#' @param title Character. Report title.
#' @param author Character. Author name.
#' @param organisation Character. Organisation name. Default \code{""}.
#'
#' @return Invisibly returns the path to the HTML file.
#'
#' @references
#' GoI (2015). \emph{Common Guidelines for Watershed Development Projects
#' under PMKSY-WDC}. Ministry of Rural Development, New Delhi.
#'
#' NABARD (2019). \emph{Operational Guidelines: Watershed Development Fund}.
#' National Bank for Agriculture and Rural Development, Mumbai.
#'
#' @examples
#' \donttest{
#' pl  <- run_swc_pipeline(investment = 20, annual_benefit = 6,
#'                          annual_omc = 0.8, include_sensitivity = FALSE)
#' tmp <- tempfile(fileext = ".html")
#' generate_swc_report(pl, output_file = tmp, author = "Researcher")
#' }
#'
#' @export
generate_swc_report <- function(pipeline,
                                 output_file  = "swcEcon_report.html",
                                 title        = "SWC Economic Appraisal Report",
                                 author       = "swcEcon",
                                 organisation = "") {
  if (!inherits(pipeline, "swcEcon_pipeline"))
    stop("'pipeline' must be a 'swcEcon_pipeline' object.", call. = FALSE)

  sc <- function(s) switch(s, GOOD = "#1D9E75", OK = "#EF9F27",
                            FAIL = "#E24B4A", "#888780")
  rows_html <- paste(apply(pipeline$summary, 1L, function(r) {
    col <- sc(r[["status"]])
    sprintf(
      '<tr><td>%s</td>
       <td style="text-align:right;font-weight:500">%s</td>
       <td style="color:%s;font-weight:600;text-align:center">%s</td></tr>',
      r[["indicator"]], r[["value"]], col, r[["status"]])
  }), collapse = "\n")

  n_g <- sum(pipeline$summary$status == "GOOD")
  n_o <- sum(pipeline$summary$status == "OK")
  n_f <- sum(pipeline$summary$status == "FAIL")

  sens_html <- ""
  if (!is.null(pipeline$steps$sensitivity)) {
    df <- pipeline$steps$sensitivity$scenarios
    sr <- paste(apply(df, 1L, function(r) {
      col <- if (as.logical(r[["robust"]])) "#085041" else "#E24B4A"
      sprintf(
        '<tr><td>%s</td><td style="text-align:right">%s</td>
         <td style="text-align:right">%s</td>
         <td style="color:%s;text-align:center;font-weight:500">%s</td></tr>',
        r[["scenario"]], r[["bcr"]], r[["npv"]],
        col, if (as.logical(r[["robust"]])) "OK" else "FAIL")
    }), collapse = "\n")
    sens_html <- sprintf(
      '<h2>Sensitivity analysis</h2>
       <table><thead><tr><th>Scenario</th><th>BCR</th>
       <th>NPV</th><th>Status</th></tr></thead>
       <tbody>%s</tbody></table><p class="note">%s</p>',
      sr, pipeline$steps$sensitivity$summary)
  }

  mc_html <- ""
  if (!is.null(pipeline$steps$monte_carlo)) {
    mc <- pipeline$steps$monte_carlo
    mc_html <- sprintf(
      '<h2>Monte Carlo simulation (n = %d)</h2>
       <div class="cards">
         <div class="card"><div class="num">%.1f%%</div>
           <div class="lbl">P(BCR &gt; 1)</div></div>
         <div class="card"><div class="num">%.4f</div>
           <div class="lbl">Median BCR</div></div>
         <div class="card"><div class="num">%.4f &ndash; %.4f</div>
           <div class="lbl">BCR 5th&ndash;95th</div></div>
       </div>',
      mc$n_sim, mc$p_bcr_gt1*100, mc$median_bcr, mc$p5_bcr, mc$p95_bcr)
  }

  html <- sprintf('<!DOCTYPE html>
<html lang="en">
<head><meta charset="UTF-8"><title>%s</title>
<style>
body{font-family:Arial,sans-serif;max-width:900px;margin:40px auto;
     padding:0 24px;color:#2c2c2a;line-height:1.65}
h1{color:#0F6E56;border-bottom:3px solid #1D9E75;padding-bottom:8px}
h2{color:#085041;margin-top:2rem}
.meta{background:#f5f5f2;border-left:4px solid #1D9E75;padding:12px 18px;
      border-radius:0 8px 8px 0;margin:0 0 28px;font-size:.93em}
.cards{display:flex;gap:14px;margin:16px 0;flex-wrap:wrap}
.card{flex:1;min-width:120px;padding:14px 10px;border-radius:8px;
      text-align:center;background:#E1F5EE}
.card .num{font-size:1.8em;font-weight:700;color:#085041}
.card .lbl{font-size:.8em;color:#0F6E56;margin-top:4px}
table{width:100%%;border-collapse:collapse;margin:12px 0;font-size:.92em}
th{background:#085041;color:#fff;padding:9px 14px;text-align:left}
td{padding:7px 14px;border-bottom:1px solid #e2e0da}
.note{font-size:.85em;color:#5F5E5A;font-style:italic}
.refs li{font-size:.88em;margin-bottom:4px}
.footer{margin-top:48px;font-size:.8em;color:#888780;
        border-top:1px solid #e0e0da;padding-top:10px}
</style></head>
<body>
<h1>%s</h1>
<div class="meta">
  <strong>Project:</strong> %s &nbsp;|&nbsp;
  <strong>Author:</strong> %s &nbsp;|&nbsp;
  <strong>Organisation:</strong> %s &nbsp;|&nbsp;
  <strong>Generated:</strong> %s
</div>
<h2>Project parameters</h2>
<table>
<tr><td>Capital investment</td><td>%.2f</td></tr>
<tr><td>Annual gross benefit</td><td>%.2f</td></tr>
<tr><td>Annual O&amp;M cost</td><td>%.2f</td></tr>
<tr><td>Project life</td><td>%d years</td></tr>
<tr><td>Discount rate</td><td>%.1f%%</td></tr>
</table>
<h2>Appraisal scorecard</h2>
<div class="cards">
  <div class="card">
    <div class="num" style="color:%s">%d</div>
    <div class="lbl">GOOD indicators</div></div>
  <div class="card" style="background:#FAEEDA">
    <div class="num" style="color:#633806">%d</div>
    <div class="lbl">OK indicators</div></div>
  <div class="card" style="background:#FCEBEB">
    <div class="num" style="color:#501313">%d</div>
    <div class="lbl">FAIL indicators</div></div>
</div>
<table>
<thead><tr><th>Indicator</th><th>Value</th><th>Status</th></tr></thead>
<tbody>%s</tbody></table>
%s%s
<h2>Key references</h2>
<ul class="refs">
  <li>Gittinger (1982). <em>Economic Analysis of Agricultural Projects</em>.
    ISBN: 9780801825439.</li>
  <li>GoI (2015). <em>PMKSY-WDC Common Guidelines</em>.
    Ministry of Rural Development.</li>
  <li>NABARD (2019). <em>Watershed Development Fund Guidelines</em>.</li>
  <li>Wischmeier and Smith (1978). <em>Predicting Rainfall Erosion Losses</em>.
    ISBN: 0160016258.</li>
</ul>
<div class="footer">Generated by <strong>swcEcon</strong> R package --
GPL (&ge; 3)</div>
</body></html>',
    title, title,
    pipeline$project_name, author, organisation,
    format(Sys.time(), "%Y-%m-%d %H:%M"),
    pipeline$investment, pipeline$annual_benefit, pipeline$annual_omc,
    pipeline$life, pipeline$discount_rate * 100,
    if (n_g > 0) "#085041" else "#888780", n_g, n_o, n_f,
    rows_html, sens_html, mc_html)

  writeLines(html, con = output_file)
  message(sprintf("Report written: %s", output_file))
  invisible(output_file)
}
