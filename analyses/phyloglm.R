#' @analysis Phylogenetic logistic regression
#' @group Comparative models
#' @about Regression for a binary response, accounting for shared ancestry, through phylolm.
#' @needs phylolm
#' @arg response column Binary response, two values or 0 and 1
#' @arg predictors columns numeric Predictors
#' @arg method choice logistic_MPLE,logistic_IG10 Estimator

run_phyloglm <- function(tree, dat, response, predictors, method = "logistic_MPLE") {
  if (response %in% predictors) stop("The response cannot also be a predictor")

  raw <- dat[[response]]
  levels_found <- sort(unique(as.character(raw[!is.na(raw)])))
  if (length(levels_found) != 2) {
    stop("'", response, "' has ", length(levels_found),
         " values. A logistic regression needs exactly two.")
  }
  y <- as.integer(factor(as.character(raw), levels = levels_found)) - 1L

  frame <- data.frame(y = y, dat[, predictors, drop = FALSE])
  rownames(frame) <- tree$tip.label
  if (any(is.na(frame))) stop("The response or a predictor has missing values")

  form <- stats::as.formula(paste("y ~", paste(predictors, collapse = " + ")))
  environment(form) <- environment()

  fit <- phylolm::phyloglm(form, data = frame, phy = tree, method = method)
  s <- summary(fit)

  co <- as.data.frame(s$coefficients)
  co <- data.frame(term = rownames(co), co, row.names = NULL,
                   stringsAsFactors = FALSE)

  list(model = paste(deparse(form), collapse = " "),
       coded_as = paste0(levels_found[1], " = 0, ", levels_found[2], " = 1"),
       species = ape::Ntip(tree),
       alpha = unname(fit$alpha),
       log_likelihood = unname(fit$logLik),
       aic = unname(fit$aic),
       coefficients = co,
       note = "Alpha measures how quickly phylogenetic correlation decays. A large alpha means the tree matters little for this response.")
}
