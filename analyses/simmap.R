#' @analysis Stochastic character mapping
#' @group Trait evolution
#' @about Samples histories of a discrete trait on the tree, through phytools make.simmap.
#' @needs phytools
#' @arg trait column Discrete trait
#' @arg model choice ER,SYM,ARD Transition model
#' @arg nsim numeric 100 Maps to sample

run_simmap <- function(tree, dat, trait, model = "ER", nsim = 100) {
  x <- as.character(dat[[trait]])
  names(x) <- tree$tip.label
  if (any(is.na(x))) stop("That column has missing values")

  states <- sort(unique(x))
  if (length(states) < 2) stop("That column has only one state")
  if (length(states) > 8) {
    stop("That column has ", length(states),
         " states, which looks continuous rather than discrete")
  }

  maps <- phytools::make.simmap(tree, x, model = model,
                                nsim = as.integer(nsim), message = FALSE)
  if (inherits(maps, "phylo")) maps <- list(maps)
  class(maps) <- "multiSimmap"

  shades <- stats::setNames(grDevices::hcl.colors(length(states), "Temps"), states)

  described <- try(phytools::describe.simmap(maps), silent = TRUE)
  transitions <- if (inherits(described, "try-error") || is.null(described$count)) {
    NULL
  } else {
    counts <- colMeans(as.matrix(described$count))
    data.frame(transition = names(counts), mean_number = as.numeric(counts),
               row.names = NULL, stringsAsFactors = FALSE)
  }

  figure <- function() {
    phytools::plotSimmap(maps[[1]], colors = shades,
                         fsize = if (ape::Ntip(tree) > 80) 0.4 else 0.6,
                         lwd = 2, ftype = "i")
    graphics::legend("bottomleft", legend = states, lwd = 4, col = shades,
                     bty = "n", cex = 0.8)
  }

  out <- list(states = paste(states, collapse = ", "),
              maps_sampled = length(maps),
              model = model,
              one_map = figure)
  if (!is.null(transitions)) out$transitions <- transitions
  out
}
