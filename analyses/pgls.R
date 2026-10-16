#' @analysis Phylogenetic regression
#' @group Comparative models
#' @about Generalized least squares with phylogenetic covariance, through caper.
#' @needs caper
#' @arg response column numeric Response variable
#' @arg predictors columns numeric Predictors
#' @arg lambda choice ML,1,0 Branch length scaling

run_pgls <- function(tree, dat, response, predictors, lambda = "ML") {
  if (response %in% predictors) {
    stop("The response cannot also be a predictor")
  }

  dat$tip_label <- tree$tip.label
  cdat <- caper::comparative.data(phy = tree, data = dat, names.col = tip_label,
                                  vcv = TRUE, na.omit = TRUE, warn.dropped = FALSE)

  form <- stats::as.formula(paste(response, "~", paste(predictors, collapse = " + ")))
  environment(form) <- environment()

  lam <- if (identical(lambda, "ML")) "ML" else as.numeric(lambda)
  fit <- caper::pgls(form, data = cdat, lambda = lam)
  s <- summary(fit)

  co <- as.data.frame(s$coefficients)
  co <- data.frame(term = rownames(co), co, row.names = NULL,
                   stringsAsFactors = FALSE)

  list(model = paste(deparse(form), collapse = " "),
       species = nrow(cdat$data),
       lambda = unname(fit$param["lambda"]),
       r_squared = unname(s$r.squared),
       coefficients = co)
}
