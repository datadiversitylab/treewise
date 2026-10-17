# Helper functions go above the annotation block, because the block always
# documents the function that follows it.

# Tips descending from a node, used to name the clade below a shifted branch
em_tips <- function(tree, node) {
  n_tips <- ape::Ntip(tree)
  if (node <= n_tips) return(node)
  kids <- tree$edge[tree$edge[, 1] == node, 2]
  unlist(lapply(kids, function(k) em_tips(tree, k)))
}

em_label <- function(tree, node) {
  tips <- em_tips(tree, node)
  if (length(tips) == 1) return(tree$tip.label[tips])
  paste0(tree$tip.label[tips[1]], " + ", length(tips) - 1, " more")
}


#' @analysis Find shifts in trait optima
#' @group Trait evolution
#' @about Detects where trait optima shift on the tree without being told where to look, through PhylogeneticEM.
#' @needs PhylogeneticEM
#' @arg traits columns numeric Traits to analyze together
#' @arg process choice scOU,BM Evolutionary process
#' @arg max_shifts numeric 5 Largest number of shifts to consider

run_phylo_em <- function(tree, dat, traits, process = "scOU", max_shifts = 5) {
  if (!ape::is.ultrametric(tree)) stop("This needs an ultrametric tree")

  # PhylogeneticEM wants traits in rows and species in columns, which is the
  # transpose of the table treewise holds
  values <- t(as.matrix(dat[, traits, drop = FALSE]))
  colnames(values) <- tree$tip.label
  rownames(values) <- traits
  if (any(is.na(values))) stop("Those columns have missing values")

  fit <- PhylogeneticEM::PhyloEM(phylo = tree, Y_data = values,
                                 process = process,
                                 K_max = as.integer(max_shifts),
                                 parallel_alpha = FALSE)

  params <- PhylogeneticEM::params_process(fit)
  edges <- params$shifts$edges

  shifts <- if (is.null(edges) || length(edges) == 0) {
    NULL
  } else {
    below <- tree$edge[edges, 2]
    values_at <- params$shifts$values
    frame <- data.frame(
      edge = as.integer(edges),
      clade_below = vapply(below, function(nd) em_label(tree, nd), character(1)),
      species_below = vapply(below, function(nd) length(em_tips(tree, nd)), numeric(1)),
      row.names = NULL, stringsAsFactors = FALSE)
    if (!is.null(values_at)) {
      shift_matrix <- as.matrix(values_at)
      if (ncol(shift_matrix) == length(edges)) {
        for (i in seq_len(nrow(shift_matrix))) {
          frame[[paste0("shift_in_", traits[i])]] <- as.numeric(shift_matrix[i, ])
        }
      }
    }
    frame
  }

  figure <- function() {
    drawn <- try(plot(fit), silent = TRUE)
    if (inherits(drawn, "try-error")) {
      plot.new()
      text(0.5, 0.5, "PhylogeneticEM could not draw this fit")
    }
  }

  out <- list(process = process,
              traits = length(traits),
              shifts_found = if (is.null(shifts)) 0 else nrow(shifts),
              shifts_on_tree = figure,
              note = "The number of shifts is chosen by model selection, so zero shifts is a real answer and means the trait is well described by one regime. Each shift is reported on the branch it sits on, named by the clade below it.")
  if (!is.null(shifts)) out$shifts <- shifts
  out
}
