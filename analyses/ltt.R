#' @analysis Lineages through time
#' @group Diversification
#' @about Accumulation of lineages over time, with Pybus and Harvey's gamma.
#' @needs ape
#' @arg log_scale logical TRUE Log scale on the lineage axis

run_ltt <- function(tree, dat, log_scale = TRUE) {
  if (!ape::is.ultrametric(tree)) {
    stop("Lineages through time needs an ultrametric tree")
  }

  gamma <- ape::gammaStat(tree)
  p <- 2 * (1 - stats::pnorm(abs(gamma)))

  figure <- function() {
    ape::ltt.plot(tree, log = if (isTRUE(log_scale)) "y" else "",
                  col = "#14746f", lwd = 2,
                  xlab = "Time", ylab = "Lineages")
  }

  reading <- if (gamma < 0) {
    "Negative gamma means most splits are nearer the root than a constant rate process predicts, which is the pattern a slowdown leaves behind."
  } else {
    "Positive gamma means most splits are nearer the present than a constant rate process predicts."
  }

  list(gamma = gamma,
       p_value = p,
       tips = ape::Ntip(tree),
       what_it_means = reading,
       lineages_through_time = figure)
}
