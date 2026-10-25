# build-web.R
# Assembles the web version from the main source tree and exports it with
# shinylive. Run it from the repository root:
#
#   Rscript tools/build-web.R
#
# Nothing in web/ is a copy of anything. registry.R, data.R and the analyses
# are pulled in here at build time, so there is one place to edit an analysis.

root <- normalizePath(".")
build <- file.path(root, "_web-build")
site <- file.path(root, "_site")

# Packages with WebAssembly builds in the webR repository. An analysis is
# included only if everything it declares in @needs is on this list. Check it
# against the repository before a release, because it grows:
#
#   db <- read.dcf(url("https://repo.r-wasm.org/bin/emscripten/contrib/4.4/PACKAGES"))
#   setdiff(WEB_PACKAGES, db[, "Package"])
WEB_PACKAGES <- c("ape", "geiger", "caper", "phytools", "picante", "phylolm",
                  "stats", "graphics", "grDevices", "utils")


# Assemble

unlink(build, recursive = TRUE)
dir.create(file.path(build, "R"), recursive = TRUE)
dir.create(file.path(build, "analyses"), recursive = TRUE)

file.copy(file.path(root, "R", c("registry.R", "data.R")),
          file.path(build, "R"), overwrite = TRUE)
file.copy(file.path(root, "web", "R", "shiny-ui.R"),
          file.path(build, "R"), overwrite = TRUE)
file.copy(file.path(root, "web", c("app.R", "web.css")), build, overwrite = TRUE)
file.copy(file.path(root, "www", "logo.svg"), build, overwrite = TRUE)


# shinylive decides what to bundle from the library() calls in app.R, so those
# have to agree with the list above. Checking it here is cheap, and the failure
# it prevents is a published app that will not start.
declared <- readLines(file.path(build, "app.R"), warn = FALSE)
declared <- regmatches(declared, regexpr("(?<=^library\\()[A-Za-z0-9.]+", declared,
                                         perl = TRUE))
declared <- unlist(declared)
stray <- setdiff(declared, c(WEB_PACKAGES, "shiny", "jsonlite"))
if (length(stray) > 0) {
  stop("app.R calls library() on packages that are not in WEB_PACKAGES: ",
       paste(stray, collapse = ", "),
       ". Either add them to the list or remove the library() call.")
}


# Decide which analyses the browser can run

source(file.path(root, "R", "registry.R"))

files <- list.files(file.path(root, "analyses"), pattern = "\\.[Rr]$",
                    full.names = TRUE)

kept <- character(0)
dropped <- list()

for (f in files) {
  spec <- try(parse_analysis(f), silent = TRUE)
  if (inherits(spec, "try-error")) {
    dropped[[basename(f)]] <- "does not parse"
    next
  }
  missing <- setdiff(spec$needs, WEB_PACKAGES)
  if (length(missing) > 0) {
    dropped[[basename(f)]] <- paste("needs", paste(missing, collapse = ", "))
    next
  }
  file.copy(f, file.path(build, "analyses"), overwrite = TRUE)
  kept <- c(kept, spec$title)
}

cat("\nIncluded", length(kept), "analyses:\n")
cat(paste0("  ", sort(kept), collapse = "\n"), "\n")

if (length(dropped) > 0) {
  cat("\nLeft out", length(dropped), "analyses:\n")
  for (nm in names(dropped)) cat("  ", nm, " (", dropped[[nm]], ")\n", sep = "")
}

if (length(kept) == 0) stop("Nothing to build")


# Export

if (!requireNamespace("shinylive", quietly = TRUE)) {
  stop("Install shinylive first: install.packages('shinylive')")
}

unlink(site, recursive = TRUE)
shinylive::export(appdir = build, destdir = site)

cat("\nBuilt into", site, "\n")
cat("Preview it with: Rscript -e \"httpuv::runStaticServer('_site')\"\n")
