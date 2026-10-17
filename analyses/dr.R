#' @analysis Tip speciation rates (DR)
#' @group Diversification
#' @about Jetz et al.'s DR statistic, one rate per species, from the inverse equal splits measure.
#' @needs picante
#' @arg group column Column to summarize by, or the species column for no grouping
#' @arg scale choice log,raw Scale for the figure

run_dr <- function(tree, dat, group, scale = "log") {
  # DR is the inverse of the equal splits measure of Redding and Mooers (2006).
  # Walking from a tip to the root, each branch is halved for every node already
  # passed, so recent branches dominate, which is why DR reads as a
  # species-level speciation rate rather than a branch length.
  measured <- picante::evol.distinct(tree, type = "equal.splits")
  es <- if (is.data.frame(measured)) {
    stats::setNames(measured$w, as.character(measured$Species))
  } else {
    measured
  }
  es <- es[tree$tip.label]
  if (any(is.na(es))) stop("Equal splits could not be computed for every tip")
  dr <- 1 / es

  rates <- data.frame(species = tree$tip.label,
                      equal_splits = as.numeric(es),
                      dr = as.numeric(dr),
                      row.names = NULL, stringsAsFactors = FALSE)
  rates <- rates[order(-rates$dr), ]
  rownames(rates) <- NULL

  out <- list(species = ape::Ntip(tree),
              median_dr = stats::median(dr),
              fastest = rates$species[1],
              fastest_dr = rates$dr[1],
              slowest = rates$species[nrow(rates)],
              slowest_dr = rates$dr[nrow(rates)])

  # A grouping column with one value per tip carries no information, so the
  # summary is skipped rather than returning a table of single species
  labels <- as.character(dat[[group]])
  if (length(unique(labels)) < ape::Ntip(tree)) {
    means <- tapply(as.numeric(dr), labels, mean)
    medians <- tapply(as.numeric(dr), labels, stats::median)
    out$by_group <- data.frame(
      group = names(means),
      species = as.numeric(table(labels)[names(means)]),
      mean_dr = as.numeric(means),
      median_dr = as.numeric(medians),
      row.names = NULL, stringsAsFactors = FALSE)
    out$by_group <- out$by_group[order(-out$by_group$median_dr), ]
    rownames(out$by_group) <- NULL
  }

  out$rates <- rates

  plotted <- if (identical(scale, "log")) log(as.numeric(dr)) else as.numeric(dr)
  out$tips_by_rate <- function() {
    span <- diff(range(plotted))
    scaled <- if (span > 0) (plotted - min(plotted)) / span else rep(0.5, length(plotted))
    shades <- grDevices::colorRampPalette(c("#2c7fb8", "#f7f7f7", "#b2182b"))(100)
    cex <- if (ape::Ntip(tree) > 80) 0.4 else 0.6
    plot(tree, cex = cex, edge.color = "grey60", no.margin = TRUE)
    ape::tiplabels(pch = 21, cex = 1.1, col = "white",
                   bg = shades[pmax(1, ceiling(scaled * 100))])
    graphics::legend("bottomleft", bty = "n", cex = 0.8,
                     title = if (identical(scale, "log")) "log DR" else "DR",
                     legend = c("low", "high"), pch = 21,
                     pt.bg = shades[c(1, 100)], pt.cex = 1.3)
  }

  out$note <- "DR is a tip-level rate, so it describes the recent history leading to each species rather than a rate for a clade. It is informative about relative differences between species and should not be read as an estimate of a constant birth rate. For clade rates use Diversification rates for clades."
  out
}
