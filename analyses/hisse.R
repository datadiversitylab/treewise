#' @analysis Hidden state diversification (HiSSE)
#' @group Diversification
#' @about Fits trait dependent and trait independent diversification, through hisse.
#' @needs hisse
#' @arg trait column Binary trait, exactly two states
#' @arg model choice BiSSE-like,HiSSE,CID-2 Model to fit
#' @arg sampling numeric 1 Proportion of extant species in the tree

run_hisse <- function(tree, dat, trait, model = "HiSSE", sampling = 1) {
  if (!ape::is.ultrametric(tree)) stop("HiSSE needs an ultrametric tree")
  if (!ape::is.binary(tree)) stop("HiSSE needs a fully resolved tree")

  raw <- as.character(dat[[trait]])
  states <- sort(unique(raw[!is.na(raw)]))
  if (length(states) != 2) {
    stop("HiSSE needs exactly two states, and '", trait, "' has ", length(states))
  }

  f <- as.numeric(sampling)
  if (!is.finite(f) || f <= 0 || f > 1) stop("Sampling has to be above 0 and at most 1")

  # hisse wants species names in the first column and the state in the second
  coded <- data.frame(species = tree$tip.label,
                      state = as.integer(factor(raw, levels = states)) - 1L,
                      stringsAsFactors = FALSE)

  # Trait dependent, trait dependent with a hidden state, and trait independent
  # with two rate classes. The hidden state count follows the model.
  setup <- switch(model,
    "BiSSE-like" = list(turnover = c(1, 2), eps = c(1, 2), hidden = 0),
    "HiSSE"      = list(turnover = c(1, 2, 3, 4), eps = c(1, 2, 3, 4), hidden = 1),
    "CID-2"      = list(turnover = c(1, 1, 2, 2), eps = c(1, 1, 2, 2), hidden = 1),
    stop("Unknown model"))

  rates <- hisse::TransMatMakerHiSSE(hidden.traits = setup$hidden)

  fit <- hisse::hisse(phy = tree, data = coded, f = c(f, f),
                      turnover = setup$turnover, eps = setup$eps,
                      hidden.states = setup$hidden > 0,
                      trans.rate = rates)

  est <- fit$solution
  est <- est[is.finite(est) & est != 0]
  parameters <- data.frame(parameter = names(est),
                           estimate = as.numeric(est),
                           row.names = NULL, stringsAsFactors = FALSE)

  list(model = model,
       states = paste(states, collapse = " and "),
       log_likelihood = as.numeric(fit$loglik),
       aic = as.numeric(fit$AIC),
       parameters = parameters,
       note = "Fit each model separately and compare their AIC values. A trait dependent model is only supported if it beats CID-2, which is the trait independent alternative with the same number of rate classes.")
}
