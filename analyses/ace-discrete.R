#' @analysis Ancestral states, discrete
#' @group Trait evolution
#' @about Probability of each state at every internal node, through ape.
#' @needs ape
#' @arg trait column Discrete trait
#' @arg model choice ER,SYM,ARD Transition model

run_ace_discrete <- function(tree, dat, trait, model = "ER") {
  x <- as.character(dat[[trait]])
  names(x) <- tree$tip.label
  if (any(is.na(x))) stop("That column has missing values")

  states <- sort(unique(x))
  if (length(states) < 2) stop("That column has only one state")
  if (length(states) > 8) {
    stop("That column has ", length(states),
         " states, which looks continuous rather than discrete")
  }

  fit <- ape::ace(factor(x), tree, type = "discrete", model = model)

  probs <- as.data.frame(fit$lik.anc)
  probs <- data.frame(node = seq_len(tree$Nnode) + ape::Ntip(tree), probs,
                      row.names = NULL, stringsAsFactors = FALSE)

  shades <- grDevices::hcl.colors(length(states), "Temps")

  figure <- function() {
    cex <- if (ape::Ntip(tree) > 80) 0.4 else 0.6
    plot(tree, cex = cex, edge.color = "grey50", no.margin = TRUE,
         label.offset = 0.02 * max(ape::node.depth.edgelength(tree)))
    ape::nodelabels(pie = fit$lik.anc, piecol = shades, cex = 0.5)
    ape::tiplabels(pch = 22, bg = shades[match(x, states)], cex = 0.7, adj = 0.5)
    graphics::legend("bottomleft", legend = states, pch = 22, pt.bg = shades,
                     bty = "n", cex = 0.8)
  }

  list(states = paste(states, collapse = ", "),
       log_likelihood = as.numeric(fit$loglik),
       root_probabilities = round(fit$lik.anc[1, ], 3),
       node_probabilities = probs,
       reconstruction = figure)
}
