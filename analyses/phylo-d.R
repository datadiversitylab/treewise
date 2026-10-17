#' @analysis Phylogenetic signal in a binary trait
#' @group Trait evolution
#' @about Fritz and Purvis's D, the signal statistic for a binary trait, through caper.
#' @needs caper
#' @arg trait column Binary trait, two values
#' @arg permutations numeric 1000 Permutations for the two tests

run_phylo_d <- function(tree, dat, trait, permutations = 1000) {
  raw <- as.character(dat[[trait]])
  states <- sort(unique(raw[!is.na(raw)]))
  if (length(states) != 2) {
    stop("D is for a binary trait, and '", trait, "' has ", length(states),
         " values. For a continuous trait use Phylogenetic signal.")
  }
  if (any(is.na(raw))) stop("'", trait, "' has missing values")

  # comparative.data and phylo.d both take their column arguments as bare
  # symbols, so the columns are renamed to fixed names first
  frame <- data.frame(tip_label = tree$tip.label,
                      focal = as.integer(factor(raw, levels = states)) - 1L,
                      row.names = NULL, stringsAsFactors = FALSE)

  cdat <- caper::comparative.data(phy = tree, data = frame, names.col = tip_label,
                                  warn.dropped = FALSE)
  fit <- caper::phylo.d(cdat, binvar = focal,
                        permut = as.integer(permutations))

  d <- as.numeric(fit$DEstimate)

  reading <- if (d < 0) {
    "D below zero means the trait is more clustered on the tree than Brownian motion would produce."
  } else if (d < 0.5) {
    "D near zero means the trait is distributed as a Brownian threshold model predicts, so it carries strong phylogenetic signal."
  } else if (d < 1.5) {
    "D near one means the trait is spread across the tree as if species were unrelated, so there is little phylogenetic signal."
  } else {
    "D above one means the trait is more scattered than random, which can happen with repeated convergent gains and losses."
  }

  list(d = d,
       coded_as = paste0(states[1], " = 0, ", states[2], " = 1"),
       species = ape::Ntip(tree),
       in_state_1 = sum(frame$focal == 1),
       p_random = as.numeric(fit$Pval1),
       p_brownian = as.numeric(fit$Pval0),
       what_it_means = paste(reading, "The two p values test D against random association and against Brownian expectation, so a trait with signal rejects the first and not the second."))
}
