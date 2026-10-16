#' @analysis Model of discrete evolution
#' @group Trait evolution
#' @about Fits equal, symmetric, and all rates different transition models, and ranks them by AIC.
#' @needs geiger
#' @arg trait column Discrete trait

run_fit_discrete <- function(tree, dat, trait) {
  x <- as.character(dat[[trait]])
  names(x) <- tree$tip.label
  if (any(is.na(x))) stop("That column has missing values")

  n_states <- length(unique(x))
  if (n_states < 2) stop("That column has only one state")
  if (n_states > 8) {
    stop("That column has ", n_states,
         " states, which looks continuous rather than discrete")
  }

  models <- c("ER", "SYM", "ARD")
  fits <- lapply(models, function(m) {
    out <- try(geiger::fitDiscrete(tree, x, model = m), silent = TRUE)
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
  rownames(tab) <- NULL

  counts <- as.data.frame(table(x), stringsAsFactors = FALSE)
  names(counts) <- c("state", "species")

  list(best_model = tab$model[1],
       states = counts,
       comparison = tab)
}
