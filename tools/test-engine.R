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
a <- parse_arg("method choice lambda,K Statistic")
stopifnot(a$type == "choice", a$detail == "lambda,K")
bad <- try(parse_arg("thing nonsense Label"), silent = TRUE)
stopifnot(inherits(bad, "try-error"))


cat("Example data, matching, dropping\n")
ex <- example_data()
m <- match_data(ex$tree, ex$dat, "species")
stopifnot(m$n == 60, identical(m$tree$tip.label, as.character(m$dat$species)))
d <- drop_terminals(m$tree, m$dat, "species", m$tree$tip.label[1:5])
stopifnot(ape::Ntip(d$tree) == 55, nrow(d$dat) == 55)
tree <- m$tree
dat <- m$dat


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
  cat("     slope:", signif(r$coefficients[2, 2], 3), "(simulated as 1.5)\n")
}
run_one("ace", list(trait = "body_size", method = "REML"))
run_one("ace-discrete", list(trait = "habitat", model = "ER"))
run_one("signal", list(trait = "body_size", method = "lambda", nsim = 99))
run_one("fit-continuous", list(trait = "body_size"))
run_one("fit-discrete", list(trait = "habitat"))
run_one("contrasts", list(x = "body_size", y = "range_size"))
run_one("phylanova", list(response = "body_size", groups = "habitat", nsim = 99))
run_one("phyl-pca", list(traits = c("body_size", "range_size"), method = "BM"))
run_one("diversification", list(richness = "richness", epsilon = 0.45))
run_one("ltt", list(log_scale = TRUE))
run_one("tree-summary", list())
run_one("tree-plot", list(style = "phylogram", show_labels = FALSE,
                          size_by = "body_size"))


cat("Form rendering\n")
for (s in analyses) {
  html <- render_form(s, dat)
  stopifnot(grepl("</form>", html, fixed = TRUE))
}
stopifnot(grepl("catalog", render_catalog(analyses), fixed = TRUE))

cat("\nAll checks passed\n")
