#' @analysis Evolutionary correlation between traits
#' @group Comparative models
#' @about Fits a multivariate model across traits and returns the evolutionary rate and correlation matrices, through mvMORPH.
#' @needs mvMORPH
#' @arg traits columns numeric Traits, at least two
#' @arg model choice BM1,OU1 Model

run_mvmorph <- function(tree, dat, traits, model = "BM1") {
  if (length(traits) < 2) stop("Pick at least two traits")

  values <- as.matrix(dat[, traits, drop = FALSE])
  rownames(values) <- tree$tip.label
  colnames(values) <- traits
  if (any(is.na(values))) stop("Those columns have missing values")

  fit <- if (identical(model, "OU1")) {
    mvMORPH::mvOU(tree, values, model = "OU1", echo = FALSE, diagnostic = FALSE)
  } else {
    mvMORPH::mvBM(tree, values, model = "BM1", echo = FALSE, diagnostic = FALSE)
  }

  sigma <- fit$sigma
  rates <- data.frame(trait = rownames(sigma), as.data.frame(sigma),
                      row.names = NULL, stringsAsFactors = FALSE)

  correlation <- stats::cov2cor(sigma)
  correlations <- data.frame(trait = rownames(correlation),
                             round(as.data.frame(correlation), 3),
                             row.names = NULL, stringsAsFactors = FALSE)

  # The off diagonal correlations are what the analysis is for, so they are
  # also listed as pairs, which is easier to read than a matrix
  pairs <- NULL
  if (ncol(correlation) > 1) {
    idx <- which(upper.tri(correlation), arr.ind = TRUE)
    pairs <- data.frame(
      trait_one = rownames(correlation)[idx[, 1]],
      trait_two = colnames(correlation)[idx[, 2]],
      correlation = as.numeric(correlation[idx]),
      row.names = NULL, stringsAsFactors = FALSE)
    pairs <- pairs[order(-abs(pairs$correlation)), ]
    rownames(pairs) <- NULL
  }

  out <- list(model = model,
              traits = length(traits),
              log_likelihood = as.numeric(fit$LogLik),
              aicc = as.numeric(fit$AICc),
              evolutionary_correlations = pairs,
              rate_matrix = rates,
              correlation_matrix = correlations,
              note = "These correlations are between the evolutionary changes in each pair of traits, with shared ancestry already accounted for. They are not the correlations you would get from the raw values.")
  if (identical(model, "OU1") && !is.null(fit$alpha)) {
    out$alpha <- data.frame(trait = rownames(as.matrix(fit$alpha)),
                            as.data.frame(as.matrix(fit$alpha)),
                            row.names = NULL, stringsAsFactors = FALSE)
  }
  out
}
