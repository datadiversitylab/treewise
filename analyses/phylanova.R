#' @analysis Phylogenetic ANOVA
#' @group Comparative models
#' @about Compares group means with a null built by simulating on the tree, through phytools.
#' @needs phytools
#' @arg response column numeric Response variable
#' @arg groups column Grouping variable
#' @arg nsim numeric 999 Simulations for the null

run_phylanova <- function(tree, dat, response, groups, nsim = 999) {
  y <- dat[[response]]
  g <- as.character(dat[[groups]])
  names(y) <- tree$tip.label
  names(g) <- tree$tip.label

  if (any(is.na(y)) || any(is.na(g))) stop("Those columns have missing values")
  if (length(unique(g)) < 2) stop("The grouping variable has only one level")
  if (length(unique(g)) > 10) {
    stop("The grouping variable has ", length(unique(g)),
         " levels, which looks continuous rather than categorical")
  }

  fit <- phytools::phylANOVA(tree, g, y, nsim = as.integer(nsim), p.adj = "holm")

  means <- tapply(y, g, mean)
  summary_table <- data.frame(group = names(means),
                              species = as.numeric(table(g)[names(means)]),
                              mean = as.numeric(means),
                              row.names = NULL, stringsAsFactors = FALSE)

  list(f_statistic = as.numeric(fit$F),
       p_value = as.numeric(fit$Pf),
       group_means = summary_table,
       note = "The p value comes from simulating the response on this tree, so it already accounts for shared ancestry.")
}
