#' @analysis Compare models of continuous evolution
#' @group Trait evolution
#' @about Fits Brownian motion, Ornstein-Uhlenbeck, and early burst, and ranks them by AICc.
#' @needs geiger
#' @arg trait column numeric Trait to model

run_compare_continuous <- function(tree, dat, trait) {
  x <- dat[[trait]]
  names(x) <- tree$tip.label
  if (any(is.na(x))) stop("That column has missing values, which fitContinuous cannot use")

  models <- c("BM", "OU", "EB")
  fits <- lapply(models, function(m) {
    out <- try(geiger::fitContinuous(tree, x, model = m), silent = TRUE)
    if (inherits(out, "try-error")) NULL else out
  })
  names(fits) <- models
  fits <- fits[!vapply(fits, is.null, logical(1))]
  if (length(fits) == 0) stop("None of the three models would fit this trait")

  tab <- data.frame(
    model = names(fits),
    log_likelihood = vapply(fits, function(f) f$opt$lnL, numeric(1)),
    parameters = vapply(fits, function(f) f$opt$k, numeric(1)),
    aicc = vapply(fits, function(f) f$opt$aicc, numeric(1)),
    row.names = NULL, stringsAsFactors = FALSE)

  tab <- tab[order(tab$aicc), ]
  tab$delta_aicc <- tab$aicc - min(tab$aicc)
  weights <- exp(-0.5 * tab$delta_aicc)
  tab$weight <- weights / sum(weights)
  rownames(tab) <- NULL

  list(best_model = tab$model[1],
       comparison = tab,
       note = "A difference in AICc under 2 is weak support. Prefer the simpler model when the gap is small. For the parameters of one model, use Fit a model of continuous evolution.")
}
