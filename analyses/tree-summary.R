#' @analysis Tree summary
#' @group Tree
#' @about Size, depth, and shape of the matched tree. A good first look.
#' @needs ape

run_tree_summary <- function(tree, dat) {
  depths <- ape::node.depth.edgelength(tree)

  figure <- function() {
    graphics::hist(tree$edge.length, breaks = 30, col = "#14746f",
                   border = "white", main = "", xlab = "Branch length")
  }

  list(tips = ape::Ntip(tree),
       internal_nodes = tree$Nnode,
       root_to_tip_depth = max(depths),
       ultrametric = ape::is.ultrametric(tree),
       fully_resolved = ape::is.binary(tree),
       rooted = ape::is.rooted(tree),
       mean_branch_length = mean(tree$edge.length),
       shortest_branch = min(tree$edge.length),
       branch_lengths = figure)
}
