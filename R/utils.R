# ===========================================================================
# Internal helper functions -- NOT exported
# ===========================================================================

#' @noRd
.check_positive <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || x <= 0)
    stop(sprintf("'%s' must be a single positive number.", name),
         call. = FALSE)
}

#' @noRd
.check_rate <- function(r, name = "discount_rate") {
  if (!is.numeric(r) || length(r) != 1L || r < 0 || r >= 1)
    stop(sprintf("'%s' must be a proportion between 0 and 1 (e.g. 0.12 for 12%%).",
                 name), call. = FALSE)
}

#' @noRd
.expand_vec <- function(x, n, name = "x") {
  if (length(x) == 1L) return(rep(x, n))
  if (length(x) == n)  return(x)
  stop(sprintf("'%s' must have length 1 or equal to 'life' (%d).",
               name, n), call. = FALSE)
}

#' @noRd
.verdict_bcr <- function(bcr) {
  if (bcr >= 1.5)
    "Highly viable (BCR >= 1.5). Recommended for NABARD/PMKSY-WDC funding."
  else if (bcr >= 1.0)
    "Viable (BCR >= 1.0). Acceptable at this discount rate."
  else
    "Not viable (BCR < 1.0). Benefits do not cover costs at this rate."
}

#' Print a swcEcon_result object
#'
#' @param x An object of class \code{"swcEcon_result"}.
#' @param ... Ignored.
#' @return Invisibly returns \code{x}.
#' @export
print.swcEcon_result <- function(x, ...) {
  sym <- switch(x$status,
                pass = "[PASS]", warn = "[WARN]",
                fail = "[FAIL]", "[INFO]")
  cat(sprintf("%s %s: %s\n", sym, x$indicator,
              if (is.numeric(x$value)) round(x$value, 4) else x$value))
  if (!is.null(x$details))
    cat(sprintf("       %s\n", x$details))
  invisible(x)
}
