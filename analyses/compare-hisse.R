# Helper functions go above the annotation block, because the block always
# documents the function that follows it.

# The three models, written as hisse expects them. BiSSE-like has no hidden
# state. HiSSE lets rates depend on both the observed and the hidden state.
# CID-2 has the same number of rate classes as HiSSE but none of them depend
# on the observed trait, which is what makes it the honest null.
hisse_setups <- function() {
  list("BiSSE-like" = list(turnover = c(1, 2), eps = c(1, 2), hidden = 0),
       "HiSSE"      = list(turnover = c(1, 2, 3, 4), eps = c(1, 2, 3, 4), hidden = 1),
       "CID-2"      = list(turnover = c(1, 1, 2, 2), eps = c(1, 1, 2, 2), hidden = 1))
}


#' @analysis Compare HiSSE models
#' @group Diversification
#' @about Fits trait dependent, hidden state, and trait independent models and ranks them by AIC.
#' @needs hisse
#' @arg trait column Binary trait, exactly two states
#' @arg sampling numeric 1 Proportion of extant species in the tree

run_compare_hisse <- function(tree, dat, trait, sampling = 1) {
  if (!ape::is.ultrametric(tree)) stop("HiSSE needs an ultrametric tree")
  if (!ape::is.binary(tree)) stop("HiSSE needs a fully resolved tree")

  raw <- as.character(dat[[trait]])
  states <- sort(unique(raw[!is.na(raw)]))
  if (length(states) != 2) {
    stop("HiSSE needs exactly two states, and '", trait, "' has ", length(states))
  }

  f <- as.numeric(sampling)
  if (!is.finite(f) || f <= 0 || f > 1) stop("Sampling has to be above 0 and at most 1")

  coded <- data.frame(species = tree$tip.label,
                      state = as.integer(factor(raw, levels = states)) - 1L,
                      stringsAsFactors = FALSE)

  setups <- hisse_setups()
  fits <- lapply(names(setups), function(name) {
    s <- setups[[name]]
    out <- try(hisse::hisse(phy = tree, data = coded, f = c(f, f),
                            turnover = s$turnover, eps = s$eps,
                            hidden.states = s$hidden > 0,
                            trans.rate = hisse::TransMatMakerHiSSE(hidden.traits = s$hidden)),
               silent = TRUE)
    if (inherits(out, "try-error")) NULL else out
  })
  names(fits) <- names(setups)

  failed <- names(fits)[vapply(fits, is.null, logical(1))]
  fits <- fits[!vapply(fits, is.null, logical(1))]
  if (length(fits) == 0) stop("None of the three models would fit these data")

  tab <- data.frame(
    model = names(fits),
    log_likelihood = vapply(fits, function(x) as.numeric(x$loglik), numeric(1)),
    aic = vapply(fits, function(x) as.numeric(x$AIC), numeric(1)),
    row.names = NULL, stringsAsFactors = FALSE)

  tab <- tab[order(tab$aic), ]
  tab$delta_aic <- tab$aic - min(tab$aic)
  weights <- exp(-0.5 * tab$delta_aic)
  tab$weight <- weights / sum(weights)
  rownames(tab) <- NULL

  reading <- if (identical(tab$model[1], "CID-2")) {
    "The trait independent model wins, so there is no support for diversification depending on this trait."
  } else if (identical(tab$model[1], "HiSSE")) {
    "HiSSE wins, so rates vary, but part of that variation is carried by a hidden state rather than by the observed trait alone."
  } else {
    "The trait dependent model wins. Check that it beats CID-2 by more than two AIC units before treating that as support."
  }

  out <- list(best_model = tab$model[1],
              states = paste(states, collapse = " and "),
              comparison = tab,
              what_it_means = reading)
  if (length(failed) > 0) {
    out$did_not_fit <- paste(failed, collapse = ", ")
  }
  out
}
