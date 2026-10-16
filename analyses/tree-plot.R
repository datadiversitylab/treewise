#' @analysis Plot the tree
#' @group Visualization
#' @about Draws the matched tree, optionally with tips scaled by a trait.
#' @needs ape
#' @arg style choice phylogram,fan,cladogram,radial Layout
#' @arg show_labels logical TRUE Show tip labels
#' @arg size_by column numeric Trait to size the tip points by

run_tree_plot <- function(tree, dat, style = "phylogram", show_labels = TRUE,
                          size_by = NULL) {
  x <- if (is.null(size_by)) NULL else dat[[size_by]]

  figure <- function() {
    cex <- if (ape::Ntip(tree) > 80) 0.4 else 0.65
    plot(tree, type = style, show.tip.label = isTRUE(show_labels),
         cex = cex, edge.color = "grey40", no.margin = TRUE)
    if (!is.null(x) && !all(is.na(x))) {
      span <- diff(range(x, na.rm = TRUE))
      scaled <- if (span > 0) (x - min(x, na.rm = TRUE)) / span else rep(0.5, length(x))
      ape::tiplabels(pch = 21, bg = "#14746f", col = "white",
                     cex = 0.4 + 1.6 * scaled)
    }
  }

  list(species = ape::Ntip(tree),
       tree_depth = max(ape::node.depth.edgelength(tree)),
       figure = figure,
       tree = tree)
}
