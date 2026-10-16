#' @analysis Ancestral state reconstruction
#' @group Trait evolution
#' @about Estimates values at internal nodes for a continuous trait, through ape.
#' @needs ape
#' @arg trait column numeric Trait to reconstruct
#' @arg method choice REML,ML,pic Estimation method

run_ace <- function(tree, dat, trait, method = "REML") {
  x <- dat[[trait]]
  names(x) <- tree$tip.label
  if (any(is.na(x))) stop("That column has missing values, which ace cannot use")

  fit <- ape::ace(x, tree, type = "continuous", method = method)

  nodes <- seq_len(tree$Nnode) + ape::Ntip(tree)
  states <- data.frame(node = nodes,
                       estimate = as.numeric(fit$ace),
                       stringsAsFactors = FALSE)
  if (!is.null(fit$CI95)) {
    states$lower <- fit$CI95[, 1]
    states$upper <- fit$CI95[, 2]
  }

  # Returning a function makes it render as a figure
  figure <- function() {
    scaled <- (states$estimate - min(states$estimate)) /
      diff(range(states$estimate) + 1e-9)
    shades <- grDevices::colorRampPalette(c("#2c7fb8", "#f7f7f7", "#b2182b"))(100)
    cex <- if (ape::Ntip(tree) > 80) 0.4 else 0.6
    plot(tree, cex = cex, edge.color = "grey50", no.margin = TRUE)
    ape::nodelabels(pch = 21, cex = 1.2,
                    bg = shades[pmax(1, ceiling(scaled * 100))])
  }

  list(root_estimate = as.numeric(fit$ace[1]),
       log_likelihood = if (is.null(fit$loglik)) NA_real_ else as.numeric(fit$loglik),
       states = states,
       reconstruction = figure)
}
