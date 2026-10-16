#' @analysis Phylogenetic PCA
#' @group Comparative models
#' @about Principal components with the phylogenetic covariance taken out, through phytools.
#' @needs phytools
#' @arg traits columns numeric Traits to include
#' @arg method choice BM,lambda Covariance model

run_phyl_pca <- function(tree, dat, traits, method = "BM") {
  if (length(traits) < 2) stop("Pick at least two traits")

  X <- as.matrix(dat[, traits, drop = FALSE])
  rownames(X) <- tree$tip.label
  if (any(is.na(X))) stop("Those columns have missing values")

  fit <- phytools::phyl.pca(tree, X, method = method)

  sdev <- sqrt(diag(fit$Eval))
  variance <- sdev^2 / sum(sdev^2)
  axes <- data.frame(axis = paste0("PC", seq_along(sdev)),
                     standard_deviation = as.numeric(sdev),
                     proportion = as.numeric(variance),
                     cumulative = cumsum(as.numeric(variance)),
                     row.names = NULL, stringsAsFactors = FALSE)

  loadings <- as.data.frame(unclass(fit$Evec))
  loadings <- data.frame(trait = rownames(fit$Evec), loadings,
                         row.names = NULL, stringsAsFactors = FALSE)

  scores <- as.data.frame(fit$S)

  figure <- function() {
    plot(scores[, 1], scores[, 2], pch = 19, col = "#14746f",
         xlab = sprintf("PC1 (%.0f%%)", 100 * variance[1]),
         ylab = sprintf("PC2 (%.0f%%)", 100 * variance[2]))
    graphics::abline(h = 0, v = 0, col = "grey80", lty = 3)
  }

  out <- list(traits_used = length(traits),
              axes = axes,
              loadings = loadings)
  if (ncol(scores) >= 2) out$ordination <- figure
  out
}
