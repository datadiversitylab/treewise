# test-engine.R
# Runs the registry and every analysis with no web layer involved.
# If this passes, the science works and anything else that breaks is interface.
# Run it with: Rscript tools/test-engine.R

# Find the project root whether this is run from the root or from tools/
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) {
  dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
} else {
  getwd()
}
if (!dir.exists(file.path(root, "analyses"))) root <- getwd()

source(file.path(root, "R", "registry.R"))
source(file.path(root, "R", "data.R"))
source(file.path(root, "R", "render.R"))


cat("Loading the registry\n")
analyses <- load_analyses(file.path(root, "analyses"))
cat("  found:", paste(names(analyses), collapse = ", "), "\n")
stopifnot(length(analyses) > 0)

for (s in analyses) {
  cat("  ", s$id, "has", length(s$args), "arguments in group", s$group, "\n")
  stopifnot(nzchar(s$title), length(s$fn_name) == 1)
}


cat("A block that disagrees with its function is rejected\n")
tmp <- tempfile(fileext = ".R")
writeLines(c("#' @analysis Broken",
             "#' @arg wrong_name numeric 1 Label",
             "broken_fn <- function(tree, dat, right_name) NULL"), tmp)
spec <- parse_analysis(tmp)
env <- new.env(parent = globalenv()); sys.source(tmp, envir = env)
bad <- try(validate_spec(spec, get("broken_fn", envir = env)), silent = TRUE)
stopifnot(inherits(bad, "try-error"))
cat("  rejected as expected\n")


cat("Argument parsing\n")
a <- parse_arg("predictors columns numeric Predictors to include")
stopifnot(a$name == "predictors", a$type == "columns",
          a$detail == "numeric", a$label == "Predictors to include")
a <- parse_arg("epsilon numeric 0.45 Extinction fraction")
stopifnot(a$type == "numeric", a$detail == "0.45")
a <- parse_arg("content choice tree,tree+trait What to draw")
stopifnot(a$type == "choice", a$detail == "tree,tree+trait",
          a$label == "What to draw")
bad <- try(parse_arg("thing nonsense Label"), silent = TRUE)
stopifnot(inherits(bad, "try-error"))


cat("Example data and matching\n")
ex <- example_data()
m <- match_data(ex$tree, ex$dat, "species")
stopifnot(m$n == 60, identical(m$tree$tip.label, as.character(m$dat$species)))
tree <- m$tree
dat <- m$dat


cat("Matching the wrong column fails with a readable message\n")
bad <- try(match_data(ex$tree, ex$dat, "habitat"), silent = TRUE)
stopifnot(inherits(bad, "try-error"))
cat("  ", conditionMessage(attr(bad, "condition")), "\n")


cat("Tree facts and previews\n")
facts <- tree_facts(tree)
stopifnot(facts$tips == 60, isTRUE(facts$ultrametric))
stopifnot(length(tip_preview(tree)$shown) == 8)
p <- column_preview(dat, "body_size")
stopifnot(p$type == "numeric", p$missing == 0)


cat("Tree processing\n")
poly <- ape::di2multi(tree, tol = 0.05)
if (!ape::is.binary(poly)) {
  resolved <- process_tree(poly, "binary")
  stopifnot(ape::is.binary(resolved))
  cat("  polytomies resolved\n")
}
stretched <- tree
stretched$edge.length[1] <- stretched$edge.length[1] * 1.5
if (!ape::is.ultrametric(stretched)) {
  fixed <- process_tree(stretched, "ultrametric")
  stopifnot(ape::is.ultrametric(fixed, tol = 1e-6))
  cat("  tree ultrametrized\n")
}
already <- try(process_tree(tree, "ultrametric"), silent = TRUE)
stopifnot(inherits(already, "try-error"))


cat("Dropping missing values\n")
holey <- dat
holey$body_size[c(2, 5, 9)] <- NA
dropped <- drop_missing(tree, holey, "species", "body_size")
stopifnot(ape::Ntip(dropped$tree) == ape::Ntip(tree) - 3)
stopifnot(nrow(dropped$dat) == ape::Ntip(dropped$tree))
stopifnot(!any(is.na(dropped$dat$body_size)))
bad <- try(drop_missing(tree, dat, "species", "body_size"), silent = TRUE)
stopifnot(inherits(bad, "try-error"))
cat("  three species removed, tree and table stay aligned\n")


cat("Transforming a column\n")
tr <- transform_column(dat, "body_size", "log")
stopifnot("log_body_size" %in% names(tr$dat))
dat <- tr$dat
bad <- try(transform_column(dat, "habitat", "log"), silent = TRUE)
stopifnot(inherits(bad, "try-error"))


run_one <- function(id, args) {
  spec <- analyses[[id]]
  if (is.null(spec)) { cat("  skipping", id, "not registered\n"); return(invisible()) }
  need <- missing_packages(spec)
  if (length(need) > 0) {
    cat("  skipping", id, "needs", paste(need, collapse = ", "), "\n")
    return(invisible())
  }
  res <- do.call(spec$fn, c(list(tree = tree, dat = dat), args))
  cat("  ", id, "returned:", paste(names(res), collapse = ", "), "\n")
  html <- render_result(res, spec$title)
  stopifnot(nchar(html) > 0)
  invisible(res)
}


cat("Running each analysis\n")
r <- run_one("pgls", list(response = "range_size", predictors = "body_size",
                          lambda = "ML"))
if (!is.null(r)) {
  cat("     slope on the raw scale:", signif(r$coefficients[2, 2], 3), "\n")
}
r <- run_one("pgls", list(response = "range_size", predictors = "log_body_size",
                          lambda = "ML"))
run_one("ace", list(trait = "body_size", method = "REML"))
run_one("ace-discrete", list(trait = "habitat", model = "ER"))
run_one("signal", list(trait = "body_size", method = "lambda", nsim = 99))
run_one("fit-continuous", list(trait = "body_size", model = "OU"))
run_one("compare-continuous", list(trait = "body_size"))
run_one("fit-discrete", list(trait = "habitat"))
run_one("simmap", list(trait = "habitat", model = "ER", nsim = 20))
run_one("contrasts", list(x = "body_size", y = "range_size"))
run_one("phylanova", list(response = "body_size", groups = "habitat", nsim = 99))
run_one("phyl-pca", list(traits = c("body_size", "range_size"), method = "BM"))
run_one("dr", list(group = "habitat", scale = "log"))
run_one("dr", list(group = "species", scale = "raw"))
run_one("ltt", list(log_scale = TRUE))
run_one("tree-plot", list(content = "tree", style = "phylogram",
                          show_labels = FALSE, size_by = "body_size"))
run_one("tree-plot", list(content = "tree+trait", style = "fan",
                          show_labels = FALSE, size_by = "body_size"))

# These two are slow and their packages are heavy, so they are skipped unless
# the packages are installed. Run them by hand before a release.
run_one("bisse", list(trait = "habitat", sampling = 1))
run_one("hisse", list(trait = "habitat", model = "BiSSE-like", sampling = 1))
run_one("compare-hisse", list(trait = "habitat", sampling = 1))

# Needs a binary response, built here from the categorical column
dat$in_forest <- as.integer(dat$habitat == "forest")
run_one("phyloglm", list(response = "in_forest", predictors = "body_size",
                         method = "logistic_MPLE"))
run_one("fit-pagel", list(trait_x = "habitat", trait_y = "in_forest",
                          dependence = "xy"))

run_one("dtt", list(traits = c("body_size", "range_size"), index = "avg.sq",
                    nsim = 50))
run_one("phylo-d", list(trait = "habitat", permutations = 99))
run_one("mvmorph", list(traits = c("body_size", "range_size"), model = "BM1"))
run_one("phylo-em", list(traits = "body_size", process = "scOU",
                         max_shifts = 3))
run_one("misse", list(rate_classes = "2", sampling = 1))

dat$range <- c(rep("0", 20), rep("1", 20),
               rep("2", ape::Ntip(tree) - 40))


cat("Form rendering\n")
for (s in analyses) {
  html <- render_form(s, dat)
  stopifnot(grepl("</form>", html, fixed = TRUE))
}
stopifnot(grepl("catalog", render_catalog(analyses), fixed = TRUE))

cat("\nAll checks passed\n")
