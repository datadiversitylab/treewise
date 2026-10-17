#' @analysis State dependent diversification (BiSSE)
#' @group Diversification
#' @about Speciation and extinction rates that depend on a binary trait, through diversitree.
#' @needs diversitree
#' @arg trait column Binary trait, exactly two states
#' @arg sampling numeric 1 Proportion of extant species in the tree

run_bisse <- function(tree, dat, trait, sampling = 1) {
  if (!ape::is.ultrametric(tree)) stop("BiSSE needs an ultrametric tree")
  if (!ape::is.binary(tree)) stop("BiSSE needs a fully resolved tree")

  raw <- as.character(dat[[trait]])
  states <- sort(unique(raw[!is.na(raw)]))
  if (length(states) != 2) {
    stop("BiSSE needs exactly two states, and '", trait, "' has ",
         length(states), ". Recode the column, or use a different analysis.")
  }

  # diversitree expects 0 and 1, named by tip label, with NA allowed
  z <- stats::setNames(as.integer(factor(raw, levels = states)) - 1L, tree$tip.label)

  f <- as.numeric(sampling)
  if (!is.finite(f) || f <= 0 || f > 1) stop("Sampling has to be above 0 and at most 1")

  lik <- diversitree::make.bisse(tree, z, sampling.f = c(f, f))
  start <- diversitree::starting.point.bisse(tree)
  fit <- diversitree::find.mle(lik, start)

  est <- stats::coef(fit)
  labels <- c(lambda0 = paste0("speciation in ", states[1]),
              lambda1 = paste0("speciation in ", states[2]),
              mu0 = paste0("extinction in ", states[1]),
              mu1 = paste0("extinction in ", states[2]),
              q01 = paste0("transition ", states[1], " to ", states[2]),
              q10 = paste0("transition ", states[2], " to ", states[1]))

  parameters <- data.frame(
    parameter = names(est),
    meaning = unname(labels[names(est)]),
    estimate = as.numeric(est),
    row.names = NULL, stringsAsFactors = FALSE)

  list(states = paste(states, collapse = " and "),
       log_likelihood = as.numeric(stats::logLik(fit)),
       parameters = parameters,
       note = "These are maximum likelihood estimates with no confidence intervals. BiSSE has a known tendency to report state dependence on trees where none exists, so treat a difference in speciation rates as a hypothesis rather than a result (Rabosky & Goldberg 2015).")
}
