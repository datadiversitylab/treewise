#' @analysis Independent contrasts
#' @group Comparative models
#' @about Felsenstein's contrasts for two traits, correlated through the origin.
#' @needs ape
#' @arg x column numeric First trait
#' @arg y column numeric Second trait

run_contrasts <- function(tree, dat, x, y) {
  if (identical(x, y)) stop("Pick two different traits")

  a <- dat[[x]]; names(a) <- tree$tip.label
  b <- dat[[y]]; names(b) <- tree$tip.label
  if (any(is.na(a)) || any(is.na(b))) stop("Those columns have missing values")

  ca <- ape::pic(a, tree)
  cb <- ape::pic(b, tree)

  # Contrasts carry no sign of their own, so the fit goes through the origin
  fit <- stats::lm(cb ~ ca - 1)
  s <- summary(fit)
  ct <- stats::cor.test(ca, cb)

  figure <- function() {
    plot(ca, cb, pch = 19, col = "#14746f",
         xlab = paste("contrasts in", x), ylab = paste("contrasts in", y))
    graphics::abline(fit, col = "#b2182b", lwd = 2)
    graphics::abline(h = 0, v = 0, col = "grey80", lty = 3)
  }

  list(correlation = as.numeric(ct$estimate),
       p_value = as.numeric(ct$p.value),
       slope = unname(stats::coef(fit)[1]),
       r_squared = s$r.squared,
       contrasts = nrow(tree$edge) - ape::Ntip(tree),
       contrast_plot = figure)
}
