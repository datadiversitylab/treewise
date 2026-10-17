#' @analysis Fit a model of continuous evolution
#' @group Trait evolution
#' @about Fits one model and reports its parameters, through geiger.
#' @needs geiger
#' @arg trait column numeric Trait to model
#' @arg model choice BM,OU,EB,lambda,white Model

run_fit_continuous <- function(tree, dat, trait, model = "BM") {
  x <- dat[[trait]]
  names(x) <- tree$tip.label
  if (any(is.na(x))) stop("That column has missing values, which fitContinuous cannot use")

  fit <- geiger::fitContinuous(tree, x, model = model)
  opt <- fit$opt

  # Everything in opt except the optimizer's own bookkeeping, so the row set
  # adapts to whichever model was fitted
  keep <- setdiff(names(opt), c("method", "convergence", "niter", "message"))
  parameters <- data.frame(parameter = keep,
                           value = as.numeric(unlist(opt[keep])),
                           row.names = NULL, stringsAsFactors = FALSE)

  list(model = model,
       log_likelihood = opt$lnL,
       aicc = opt$aicc,
       free_parameters = opt$k,
       parameters = parameters,
       note = "To rank models against each other, use Compare models of continuous evolution.")
}
