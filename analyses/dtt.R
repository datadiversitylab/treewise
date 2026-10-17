#' @analysis Disparity through time
#' @group Trait evolution
#' @about Relative disparity among subclades over time, against a Brownian expectation, through geiger.
#' @needs geiger
#' @arg traits columns numeric Traits to measure disparity on
#' @arg index choice avg.sq,avg.manhattan Disparity index
#' @arg nsim numeric 200 Brownian simulations for the envelope

run_dtt <- function(tree, dat, traits, index = "avg.sq", nsim = 200) {
  if (!ape::is.ultrametric(tree)) stop("Disparity through time needs an ultrametric tree")

  values <- as.matrix(dat[, traits, drop = FALSE])
  rownames(values) <- tree$tip.label
  if (any(is.na(values))) stop("Those columns have missing values")
  if (ncol(values) == 1) values <- stats::setNames(as.numeric(values), tree$tip.label)

  fit <- geiger::dtt(tree, values, index = index, nsim = as.integer(nsim),
                     plot = FALSE, calculateMDIpValue = as.integer(nsim) > 0)

  observed <- data.frame(relative_time = as.numeric(fit$times),
                         relative_disparity = as.numeric(fit$dtt),
                         row.names = NULL, stringsAsFactors = FALSE)

  figure <- function() {
    plot(observed$relative_time, observed$relative_disparity, type = "n",
         xlab = "relative time", ylab = "relative disparity",
         ylim = c(0, max(1, observed$relative_disparity, na.rm = TRUE)))
    if (!is.null(fit$sim) && is.matrix(fit$sim)) {
      band <- apply(fit$sim, 1, stats::quantile, probs = c(0.025, 0.5, 0.975),
                    na.rm = TRUE)
      graphics::polygon(c(observed$relative_time, rev(observed$relative_time)),
                        c(band[1, ], rev(band[3, ])),
                        col = "#e8eeee", border = NA)
      graphics::lines(observed$relative_time, band[2, ], col = "grey50", lty = 2)
    }
    graphics::lines(observed$relative_time, observed$relative_disparity,
                    col = "#14746f", lwd = 2.5)
    graphics::legend("topright", bty = "n", cex = 0.8,
                     legend = c("observed", "Brownian median", "95 percent of simulations"),
                     col = c("#14746f", "grey50", "#e8eeee"),
                     lwd = c(2.5, 1.5, 8), lty = c(1, 2, 1))
  }

  mdi <- if (is.null(fit$MDI)) NA_real_ else as.numeric(fit$MDI)

  reading <- if (is.na(mdi)) {
    "The disparity index could not be computed."
  } else if (mdi < 0) {
    "A negative MDI means disparity is lower than Brownian motion predicts, which is the pattern left by early divergence into distinct subclades that then stayed apart."
  } else {
    "A positive MDI means disparity is higher than Brownian motion predicts, so subclades overlap in trait space more than expected, which is the pattern left by repeated convergence within subclades."
  }

  out <- list(traits = length(traits),
              index = index,
              mdi = mdi,
              disparity = observed,
              through_time = figure,
              what_it_means = reading)
  if (!is.null(fit$MDIpVal)) out$mdi_p_value <- as.numeric(fit$MDIpVal)
  out
}
