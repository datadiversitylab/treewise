# Helper functions go above the annotation block, because the block always
# documents the function that follows it.

# Stem age of a node, the age of its parent. The same definition works for a
# tip and for an internal node.
ms_stem_ages <- function(tree, nodes) {
  depths <- ape::node.depth.edgelength(tree)
  ages <- max(depths) - depths
  ages[tree$edge[match(nodes, tree$edge[, 2]), 1]]
}


#' @analysis Diversification rate
#' @group Diversification
#' @about Magallon and Sanderson rates for each terminal clade, through geiger.
#' @needs geiger
#' @arg richness column numeric Species in each terminal clade
#' @arg epsilon numeric 0.45 Extinction fraction

run_ms_rates <- function(tree, dat, richness, epsilon = 0.45) {
  if (!ape::is.ultrametric(tree)) {
    stop("The tree is not ultrametric, so stem ages cannot be read from it")
  }
  n <- dat[[richness]]
  if (any(is.na(n)) || any(n < 1)) {
    stop("Richness has to be at least 1 for every tip, with no missing values")
  }

  ages <- ms_stem_ages(tree, seq_len(ape::Ntip(tree)))
  eps <- as.numeric(epsilon)

  rates <- mapply(function(t, k) {
    if (!is.finite(t) || t <= 0) return(NA_real_)
    geiger::bd.ms(time = t, n = k, crown = FALSE, epsilon = eps)
  }, ages, n)

  out <- data.frame(tip = tree$tip.label,
                    species = as.numeric(n),
                    stem_age = ages,
                    rate = as.numeric(rates),
                    stringsAsFactors = FALSE)
  out <- out[order(-out$rate), ]
  rownames(out) <- NULL

  # A median rather than a mean, so a few fast clades cannot drag the
  # background estimate up with them
  background <- stats::median(out$rate[is.finite(out$rate)], na.rm = TRUE)

  list(background_rate = background,
       total_species = sum(n),
       terminal_clades = nrow(out),
       rates = out)
}
