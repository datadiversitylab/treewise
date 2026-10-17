#' @analysis Plot the tree
#' @group Visualization
#' @about Draws the matched tree, on its own or with tips scaled by a trait.
#' @needs ape
#' @arg content choice tree,tree+trait What to draw
#' @arg style choice phylogram,fan,cladogram,radial Layout
#' @arg show_labels logical TRUE Show tip labels
#' @arg size_by column numeric Trait, used only when traits are drawn

run_tree_plot <- function(tree, dat, content = "tree", style = "phylogram",
                          show_labels = TRUE, size_by = NULL) {
  with_trait <- identical(content, "tree+trait")
  if (with_trait && is.null(size_by)) {
    stop("Pick a trait, or set the content to tree")
  }
  x <- if (with_trait) dat[[size_by]] else NULL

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

  out <- list(species = ape::Ntip(tree),
              tree_depth = max(ape::node.depth.edgelength(tree)),
              figure = figure,
              tree = tree)
  if (with_trait) out$trait <- size_by
  out
}
