# launch.R
# Finds a free port, mints a token, starts the local API, opens the browser.
# Run it with: Rscript launch.R


# Work from the folder this script lives in, whatever directory it was called from
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
app_dir <- if (length(file_arg) > 0) {
  dirname(normalizePath(sub("^--file=", "", file_arg[1])))
} else {
  getwd()
}
setwd(app_dir)


# Packages go in a private library so the user's own library is never touched
lib <- tools::R_user_dir("treewise", "data")
dir.create(lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(lib, .libPaths()))
Sys.setenv(TREEWISE_LIB = lib)

# One file holds the version
version_file <- file.path(app_dir, "VERSION")
app_version <- if (file.exists(version_file)) {
  trimws(readLines(version_file, warn = FALSE)[1])
} else {
  "dev"
}
Sys.setenv(TREEWISE_VERSION = app_version)

# Choose a raster device from what this R build actually has
if (isTRUE(capabilities("cairo"))) {
  options(bitmapType = "cairo")
} else if (!isTRUE(capabilities("aqua"))) {
  message("This R build has neither cairo nor quartz, so figures will not draw. ",
          "Installing R from https://cran.r-project.org fixes it.")
}

# Only what the app itself needs. An analysis installs its own @needs packages
# the first time someone opens it.
deps <- c("plumber", "later", "zip", "ape")
missing <- deps[!vapply(deps, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  message("First run, installing: ", paste(missing, collapse = ", "))
  message("This takes a few minutes and only happens once.")
  utils::install.packages(missing, lib = lib, repos = "https://cloud.r-project.org")
  still <- missing[!vapply(missing, requireNamespace, logical(1), quietly = TRUE)]
  if (length(still) > 0) {
    stop("Could not install: ", paste(still, collapse = ", "))
  }
}


# htmx ships inside a release. When running from source it is fetched once into
# the user cache, never into the app folder, which is read only inside a Mac app
htmx <- file.path(app_dir, "www", "htmx.min.js")
if (!file.exists(htmx)) {
  cache <- tools::R_user_dir("treewise", "cache")
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  htmx <- file.path(cache, "htmx.min.js")
}
if (!file.exists(htmx)) {
  message("Fetching htmx, once")
  ok <- try(utils::download.file(
    "https://cdnjs.cloudflare.com/ajax/libs/htmx/1.9.12/htmx.min.js",
    htmx, quiet = TRUE), silent = TRUE)
  if (inherits(ok, "try-error") || !file.exists(htmx)) {
    stop("Could not download htmx. Save it by hand to ", htmx)
  }
}
Sys.setenv(TREEWISE_HTMX = htmx)


port <- httpuv::randomPort(min = 8000, max = 8999, host = "127.0.0.1")

# A token. No other process on this machine can drive the R session
token <- paste(sample(c(letters, LETTERS, 0:9), 32, replace = TRUE), collapse = "")
Sys.setenv(TREEWISE_TOKEN = token)
Sys.setenv(TREEWISE_ROOT = app_dir)

url <- sprintf("http://127.0.0.1:%d/?token=%s", port, token)

# The server blocks once it starts, so queue the browser to open just after
later::later(function() utils::browseURL(url), delay = 1.5)

message("Treewise is running at:")
message("  ", url)
message("Close this window to stop it.")

pr <- plumber::plumb(file.path(app_dir, "api", "plumber.R"))
plumber::pr_run(pr, host = "127.0.0.1", port = port, docs = FALSE)
