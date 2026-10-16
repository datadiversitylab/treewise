# data.R
# Reading, matching, and trimming. Everything that changes the tree or the
# table happens here, never inside an analysis.


# Read a tree whether the file is newick or nexus
read_tree_any <- function(path) {
  tree <- try(ape::read.tree(path), silent = TRUE)
  if (inherits(tree, "try-error") || is.null(tree)) {
    tree <- try(ape::read.nexus(path), silent = TRUE)
  }
  if (inherits(tree, "try-error") || is.null(tree)) {
    stop("Could not read that file as newick or nexus")
  }
  if (inherits(tree, "multiPhylo")) tree <- tree[[1]]
  tree
}


# Line up the tree and the table on a species column.
# Returns both trimmed to the species they share, and says what was lost.
match_data <- function(tree, dat, species_col) {
  if (!species_col %in% names(dat)) {
    stop("Column '", species_col, "' is not in the table")
  }
  labels <- as.character(dat[[species_col]])

  duplicated_rows <- sum(duplicated(labels))
  dat <- dat[!duplicated(labels), , drop = FALSE]
  labels <- labels[!duplicated(labels)]

  shared <- intersect(tree$tip.label, labels)
  if (length(shared) < 3) {
    stop("Only ", length(shared), " species match between the tree and the table. ",
         "Check that '", species_col, "' holds names written the same way as the tips.")
  }

  dropped_tips <- setdiff(tree$tip.label, labels)
  dropped_rows <- setdiff(labels, tree$tip.label)

  if (length(dropped_tips) > 0) {
    tree <- ape::drop.tip(tree, dropped_tips)
  }
  dat <- dat[match(tree$tip.label, labels), , drop = FALSE]
  rownames(dat) <- NULL

  list(tree = tree,
       dat = dat,
       n = length(shared),
       dropped_tips = dropped_tips,
       dropped_rows = dropped_rows,
       duplicated_rows = duplicated_rows)
}


# Remove tips by name, keeping the table in step
drop_terminals <- function(tree, dat, species_col, tips) {
  tips <- intersect(tips, tree$tip.label)
  if (length(tips) == 0) stop("None of those names are tips in the tree")
  if (ape::Ntip(tree) - length(tips) < 3) {
    stop("That would leave fewer than three tips")
  }
  tree <- ape::drop.tip(tree, tips)
  dat <- dat[as.character(dat[[species_col]]) %in% tree$tip.label, , drop = FALSE]
  dat <- dat[match(tree$tip.label, as.character(dat[[species_col]])), , drop = FALSE]
  rownames(dat) <- NULL
  list(tree = tree, dat = dat)
}


# One column of the table as a named vector in tip order, which is the shape
# almost every comparative function wants
trait_vector <- function(tree, dat, species_col, column) {
  x <- dat[[column]]
  names(x) <- as.character(dat[[species_col]])
  x[tree$tip.label]
}


# The standard tree figure used on the data screen
plot_tree <- function(tree, show_labels = TRUE) {
  cex <- if (ape::Ntip(tree) > 80) 0.4 else 0.6
  plot(tree, show.tip.label = show_labels, cex = cex,
       edge.color = "grey40", no.margin = TRUE)
}


# A small simulated dataset so the app can be tried with nothing at hand.
# The trait relationship is real by construction, so a regression should find it.
example_data <- function(n = 60, seed = 1) {
  set.seed(seed)
  tree <- ape::rphylo(n, birth = 0.2, death = 0.05)
  x <- ape::rTraitCont(tree, sigma = 0.3)
  y <- 1.5 * x + ape::rTraitCont(tree, sigma = 0.2)
  dat <- data.frame(species = tree$tip.label,
                    body_size = as.numeric(x),
                    range_size = as.numeric(y),
                    richness = 1 + stats::rpois(n, 2),
                    habitat = sample(c("forest", "open"), n, replace = TRUE),
                    stringsAsFactors = FALSE)
  list(tree = tree, dat = dat)
}
