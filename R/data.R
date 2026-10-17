# data.R
# Reading, previewing, processing, matching, and adjusting. Everything that
# changes the tree or the table happens here, never inside an analysis.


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


# What the tree is, reported before any table is loaded
tree_facts <- function(tree) {
  depths <- ape::node.depth.edgelength(tree)
  list(tips = ape::Ntip(tree),
       internal_nodes = tree$Nnode,
       root_to_tip_depth = max(depths),
       ultrametric = ape::is.ultrametric(tree),
       fully_resolved = ape::is.binary(tree),
       rooted = ape::is.rooted(tree),
       mean_branch_length = mean(tree$edge.length),
       shortest_branch = min(tree$edge.length))
}


# The first few tip labels, so the user can see what names the tree actually uses
tip_preview <- function(tree, n = 8) {
  labels <- tree$tip.label
  shown <- utils::head(labels, n)
  list(shown = shown, total = length(labels))
}


# The first few values of one column, so the user can see what is in it
column_preview <- function(dat, column, n = 10) {
  if (!column %in% names(dat)) stop("Column '", column, "' is not in the table")
  x <- dat[[column]]
  list(column = column,
       type = if (is.numeric(x)) "numeric" else "text",
       missing = sum(is.na(x)),
       distinct = length(unique(x)),
       shown = utils::head(as.character(x), n),
       total = length(x))
}


# Extend terminal branches so every tip ends at the same depth. This is the
# extend kludge, not a dating method, and it does change branch lengths.
ultrametrize <- function(tree) {
  n <- ape::Ntip(tree)
  depths <- ape::node.depth.edgelength(tree)[seq_len(n)]
  target <- max(depths)
  tip_edges <- match(seq_len(n), tree$edge[, 2])
  tree$edge.length[tip_edges] <- tree$edge.length[tip_edges] + (target - depths)
  tree
}


# Tree processing. Polytomies are resolved with zero length branches, which is
# what multi2di does, so a forced binary tree carries no new information.
process_tree <- function(tree, action) {
  if (identical(action, "ultrametric")) {
    if (ape::is.ultrametric(tree)) stop("The tree is already ultrametric")
    return(ultrametrize(tree))
  }
  if (identical(action, "binary")) {
    if (ape::is.binary(tree)) stop("The tree is already fully resolved")
    return(ape::multi2di(tree, random = FALSE))
  }
  stop("Unknown processing step")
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
    stop("Only ", length(shared), " species match on '", species_col,
         "'. The tree starts with ", paste(utils::head(tree$tip.label, 3), collapse = ", "),
         " and that column starts with ", paste(utils::head(labels, 3), collapse = ", "),
         ". Pick another column, or fix the names.")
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


# Add a transformed copy of a numeric column. The original is never replaced,
# so a transform can be undone by picking the other column again.
transform_column <- function(dat, column, transform) {
  if (!column %in% names(dat)) stop("Column '", column, "' is not in the table")
  x <- dat[[column]]
  if (!is.numeric(x)) stop("Column '", column, "' is not numeric")

  if (transform %in% c("log", "log10", "sqrt") && any(x <= 0, na.rm = TRUE)) {
    stop("Column '", column, "' has values at or below zero, which ", transform,
         " cannot take. Shift the values first, or pick another transform.")
  }

  new <- switch(transform,
    log = log(x),
    log10 = log10(x),
    sqrt = sqrt(x),
    scale = as.numeric(scale(x)),
    stop("Unknown transform"))

  name <- paste0(transform, "_", column)
  dat[[name]] <- new
  list(dat = dat, name = name)
}


# Remove species with no value in a column, from both the table and the tree.
# Several analyses refuse missing data outright, so this is how a user gets
# past that without editing their file.
drop_missing <- function(tree, dat, species_col, column) {
  if (!column %in% names(dat)) stop("Column '", column, "' is not in the table")
  x <- dat[[column]]
  blank <- is.na(x) | (is.character(x) & trimws(as.character(x)) == "")
  if (!any(blank)) stop("'", column, "' has no missing values")

  removed <- as.character(dat[[species_col]])[blank]
  if (ape::Ntip(tree) - length(removed) < 3) {
    stop("That would leave fewer than three species")
  }

  tree <- ape::drop.tip(tree, removed)
  dat <- dat[!blank, , drop = FALSE]
  dat <- dat[match(tree$tip.label, as.character(dat[[species_col]])), , drop = FALSE]
  rownames(dat) <- NULL
  list(tree = tree, dat = dat, removed = removed)
}


# One column of the table as a named vector in tip order, which is the shape
# almost every comparative function wants
trait_vector <- function(tree, dat, species_col, column) {
  x <- dat[[column]]
  names(x) <- as.character(dat[[species_col]])
  x[tree$tip.label]
}


# The standard tree figure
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
                    body_size = exp(as.numeric(x)),
                    range_size = exp(as.numeric(y)),
                    richness = 1 + stats::rpois(n, 2),
                    habitat = sample(c("forest", "open"), n, replace = TRUE),
                    color = sample(c("red", "blue"), n, replace = TRUE),
                    stringsAsFactors = FALSE)
  list(tree = tree, dat = dat)
}
