#' @analysis Phylogenetic signal
#' @group Trait evolution
#' @about Pagel's lambda or Blomberg's K, with a randomization test, through phytools.
#' @needs phytools
#' @arg trait column numeric Trait to test
#' @arg method choice lambda,K Statistic
#' @arg nsim numeric 999 Randomizations for the test

run_signal <- function(tree, dat, trait, method = "lambda", nsim = 999) {
  x <- dat[[trait]]
  names(x) <- tree$tip.label
  if (any(is.na(x))) stop("That column has missing values, which phylosig cannot use")

  fit <- phytools::phylosig(tree, x, method = method, test = TRUE,
                            nsim = as.integer(nsim))

  statistic <- if (identical(method, "lambda")) fit$lambda else fit$K

  reading <- if (identical(method, "lambda")) {
    "Lambda near 0 means the trait is spread across the tree as if unrelated species were drawn at random. Near 1 means it follows the tree as Brownian motion would."
  } else {
    "K near 1 matches Brownian motion. Below 1 means relatives resemble each other less than the tree predicts, above 1 means more."
  }

  list(statistic = as.numeric(statistic),
       p_value = as.numeric(fit$P),
       species = ape::Ntip(tree),
       what_it_means = reading)
}
