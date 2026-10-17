#' @analysis Correlated evolution of two discrete traits
#' @group Trait evolution
#' @about Pagel's test for whether two discrete traits evolve together, through phytools.
#' @needs phytools
#' @arg trait_x column First discrete trait
#' @arg trait_y column Second discrete trait
#' @arg dependence choice xy,x,y Which trait depends on which

run_fit_pagel <- function(tree, dat, trait_x, trait_y, dependence = "xy") {
  if (identical(trait_x, trait_y)) stop("Pick two different traits")

  x <- as.character(dat[[trait_x]])
  y <- as.character(dat[[trait_y]])
  names(x) <- tree$tip.label
  names(y) <- tree$tip.label
  if (any(is.na(x)) || any(is.na(y))) stop("Those columns have missing values")

  for (nm in c(trait_x, trait_y)) {
    k <- length(unique(as.character(dat[[nm]])))
    if (k < 2) stop("'", nm, "' has only one state")
    if (k > 4) {
      stop("'", nm, "' has ", k,
           " states. Pagel's test is for a small number of discrete states.")
    }
  }

  fit <- phytools::fitPagel(tree, x, y, dep.var = dependence)

  aic <- c(fit$independent.AIC, fit$dependent.AIC)
  comparison <- data.frame(
    model = c("independent", "dependent"),
    log_likelihood = c(fit$independent.logL, fit$dependent.logL),
    aic = aic,
    delta_aic = aic - min(aic),
    row.names = NULL, stringsAsFactors = FALSE)

  reading <- if (fit$P < 0.05) {
    "The dependent model fits better, so the two traits appear to evolve in a correlated way. Which one drives the other is not settled by this test unless you fitted a directional version."
  } else {
    "The independent model is not rejected, so there is no evidence here that the two traits evolve together."
  }

  list(likelihood_ratio = unname(fit$lik.ratio),
       p_value = unname(fit$P),
       comparison = comparison,
       what_it_means = reading)
}
