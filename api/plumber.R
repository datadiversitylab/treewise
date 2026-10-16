# plumber.R
# The HTTP layer. It knows about screens and state, never about statistics.
# Adding an analysis needs no change to this file.

app_root <- Sys.getenv("TREEWISE_ROOT", unset = getwd())
in_app <- function(...) file.path(app_root, ...)
app_version <- Sys.getenv("TREEWISE_VERSION", unset = "dev")

source(in_app("R", "registry.R"))
source(in_app("R", "data.R"))
source(in_app("R", "render.R"))


state <- new.env(parent = emptyenv())
state$analyses <- load_analyses(in_app("analyses"))
state$tree0 <- NULL
state$dat0 <- NULL
state$tree <- NULL
state$dat <- NULL
state$species_col <- NULL
state$last <- NULL
state$last_title <- NULL
state$log <- character(0)


note <- function(...) {
  state$log <- c(state$log, paste0(format(Sys.time(), "%H:%M:%S"), "  ", ...))
}


# Repeated form fields arrive as several entries with the same name, so pull
# them all rather than only the first
pick <- function(lst, name) {
  if (is.null(lst) || length(lst) == 0) return(NULL)
  hit <- lst[names(lst) == name]
  if (length(hit) == 0) return(NULL)
  unlist(hit, use.names = FALSE)
}


coerce_arg <- function(raw, a) {
  if (identical(a$type, "logical")) {
    return(!is.null(raw) && any(toupper(as.character(raw)) %in% c("TRUE", "ON", "1")))
  }
  if (is.null(raw)) return(NULL)
  v <- as.character(raw)
  if (identical(a$type, "columns")) {
    v <- unlist(strsplit(v, ","))
    v <- trimws(v[nzchar(trimws(v))])
    return(v)
  }
  if (identical(a$type, "numeric")) return(as.numeric(v[1]))
  v[1]
}


collect_args <- function(req, spec) {
  out <- list()
  for (a in spec$args) {
    raw <- pick(req$body, a$name)
    if (is.null(raw)) raw <- pick(req$args, a$name)
    out[[a$name]] <- coerce_arg(raw, a)
  }
  out
}


save_upload <- function(part, ext) {
  if (is.null(part)) stop("No file was received")
  if (!is.null(part$datapath)) return(part$datapath)
  path <- tempfile(fileext = ext)
  value <- if (is.list(part) && !is.null(part$value)) part$value else part
  if (is.raw(value)) {
    writeBin(value, path)
  } else if (is.character(value)) {
    writeLines(value, path)
  } else if (is.data.frame(value)) {
    utils::write.csv(value, path, row.names = FALSE)
  } else {
    stop("The uploaded file could not be read")
  }
  path
}


# The data screen, redrawn after anything that changes the tree or the table
data_panel <- function(message = "") {
  if (is.null(state$tree0)) {
    return("<p class='muted'>Load a tree to begin.</p>")
  }
  if (is.null(state$dat0)) {
    return(sprintf("<p class='ok'>Tree loaded: %d tips.</p>
                    <p class='muted'>Now load a table.</p>", ape::Ntip(state$tree0)))
  }
  if (is.null(state$tree)) {
    return(sprintf("%s<form hx-post='/api/match' hx-target='#data' hx-swap='innerHTML'>
              <label>Species column%s</label>
              <button class='go'>Match tree and table</button></form>",
            message,
            sprintf("<select name='species_col'>%s</select>",
                    options_html(names(state$dat0)))))
  }

  tips <- state$tree$tip.label
  sprintf("%s
    <p class='ok'>%d species, matched on <code>%s</code>.</p>
    <img src='/api/tree-plot?t=%s&token=%s' alt='tree'>
    <form hx-post='/api/drop' hx-target='#data' hx-swap='innerHTML'>
      <label>Drop tips
        <select name='tips' multiple size='6'>%s</select>
      </label>
      <button>Drop selected</button>
    </form>
    <form hx-post='/api/restore' hx-target='#data' hx-swap='innerHTML'>
      <button class='link'>Start over from the loaded files</button>
    </form>",
    message, ape::Ntip(state$tree), esc(state$species_col),
    as.integer(Sys.time()), Sys.getenv("TREEWISE_TOKEN", ""),
    options_html(tips))
}


token_from <- function(req) {
  for (candidate in list(req$HTTP_X_TOKEN, req$argsQuery$token, req$args$token)) {
    if (!is.null(candidate) && nzchar(candidate)) return(as.character(candidate))
  }
  ""
}


#* @filter auth
function(req, res) {
  path <- if (is.null(req$PATH_INFO)) "" else req$PATH_INFO
  if (!grepl("^/api/", path) || identical(path, "/api/ping")) {
    return(plumber::forward())
  }
  want <- Sys.getenv("TREEWISE_TOKEN", "")
  if (nzchar(want) && !identical(token_from(req), want)) {
    res$status <- 403
    return(list(error = "Bad or missing token"))
  }
  plumber::forward()
}


#* @get /api/ping
function() {
  list(alive = TRUE, root = app_root, analyses = length(state$analyses))
}


#* @get /
#* @serializer html
function() {
  html <- paste(readLines(in_app("www", "index.html"), warn = FALSE), collapse = "\n")
  gsub("{{version}}", app_version, html, fixed = TRUE)
}


#* @get /index.html
#* @serializer html
function() {
  html <- paste(readLines(in_app("www", "index.html"), warn = FALSE), collapse = "\n")
  gsub("{{version}}", app_version, html, fixed = TRUE)
}


#* @get /style.css
#* @serializer contentType list(type = "text/css")
function() {
  paste(readLines(in_app("www", "style.css"), warn = FALSE), collapse = "\n")
}


#* @get /logo.svg
#* @serializer contentType list(type = "image/svg+xml")
function() {
  paste(readLines(in_app("www", "logo.svg"), warn = FALSE), collapse = "\n")
}


#* @get /favicon.ico
#* @serializer contentType list(type = "image/svg+xml")
function() {
  paste(readLines(in_app("www", "logo.svg"), warn = FALSE), collapse = "\n")
}


#* @get /htmx.min.js
#* @serializer contentType list(type = "application/javascript")
function() {
  path <- Sys.getenv("TREEWISE_HTMX", unset = in_app("www", "htmx.min.js"))
  paste(readLines(path, warn = FALSE), collapse = "\n")
}


#* @post /api/example
#* @serializer html
function() {
  ex <- example_data()
  state$tree0 <- ex$tree
  state$dat0 <- ex$dat
  state$tree <- NULL
  state$dat <- NULL
  note("Loaded the example dataset, ", ape::Ntip(ex$tree), " tips")
  data_panel("<p class='ok'>Example loaded.</p>")
}


#* @post /api/tree
#* @parser multi
#* @serializer html
function(req) {
  out <- try({
    state$tree0 <- read_tree_any(save_upload(req$body$tree, ".tre"))
    state$tree <- NULL
    note("Loaded a tree with ", ape::Ntip(state$tree0), " tips")
    data_panel()
  }, silent = TRUE)
  if (inherits(out, "try-error")) html_error(attr(out, "condition")) else out
}


#* @post /api/table
#* @parser multi
#* @serializer html
function(req) {
  out <- try({
    state$dat0 <- utils::read.csv(save_upload(req$body$table, ".csv"),
                                  stringsAsFactors = FALSE)
    state$tree <- NULL
    note("Loaded a table with ", nrow(state$dat0), " rows")
    data_panel()
  }, silent = TRUE)
  if (inherits(out, "try-error")) html_error(attr(out, "condition")) else out
}


#* @post /api/match
#* @serializer html
function(req, species_col = "") {
  out <- try({
    col <- pick(req$body, "species_col")
    if (is.null(col)) col <- species_col
    m <- match_data(state$tree0, state$dat0, col)
    state$tree <- m$tree
    state$dat <- m$dat
    state$species_col <- col
    note("Matched on ", col, ", ", m$n, " species kept, ",
         length(m$dropped_tips), " tips and ", length(m$dropped_rows),
         " rows dropped")

    detail <- sprintf("<p class='muted'>%d tips had no row. %d rows had no tip.%s</p>",
                      length(m$dropped_tips), length(m$dropped_rows),
                      if (m$duplicated_rows > 0)
                        sprintf(" %d duplicate species names were removed.",
                                m$duplicated_rows) else "")
    data_panel(detail)
  }, silent = TRUE)
  if (inherits(out, "try-error")) html_error(attr(out, "condition")) else out
}


#* @post /api/drop
#* @serializer html
function(req) {
  out <- try({
    tips <- pick(req$body, "tips")
    if (is.null(tips)) stop("No tips were selected")
    d <- drop_terminals(state$tree, state$dat, state$species_col, tips)
    state$tree <- d$tree
    state$dat <- d$dat
    note("Dropped ", length(tips), " tips")
    data_panel(sprintf("<p class='ok'>Dropped %d tips.</p>", length(tips)))
  }, silent = TRUE)
  if (inherits(out, "try-error")) html_error(attr(out, "condition")) else out
}


#* @post /api/restore
#* @serializer html
function() {
  state$tree <- NULL
  state$dat <- NULL
  note("Reset to the loaded files")
  data_panel()
}


#* @get /api/tree-plot
#* @serializer png list(width = 760, height = 820)
function(t = "", token = "") {
  if (is.null(state$tree)) {
    plot.new(); text(0.5, 0.5, "No matched tree yet")
  } else {
    plot_tree(state$tree, show_labels = ape::Ntip(state$tree) <= 120)
  }
}


#* @get /api/catalog
#* @serializer html
function() {
  render_catalog(state$analyses)
}


#* @get /api/form
#* @serializer html
function(id = "") {
  spec <- state$analyses[[id]]
  if (is.null(spec)) return("<p class='muted'>No such analysis.</p>")
  if (is.null(state$dat)) {
    return("<p class='muted'>Match a tree and a table on the data screen first.</p>")
  }
  render_form(spec, state$dat)
}


#* Run any analysis. This endpoint never changes when one is added.
#* @post /api/run
#* @serializer html
function(req) {
  out <- try({
    id <- pick(req$body, "id")
    if (is.null(id)) stop("No analysis was named")
    spec <- state$analyses[[id]]
    if (is.null(spec)) stop("No analysis called '", id, "'")
    if (is.null(state$tree) || is.null(state$dat)) {
      stop("Match a tree and a table on the data screen first")
    }

    need <- missing_packages(spec)
    if (length(need) > 0) {
      lib <- Sys.getenv("TREEWISE_LIB", unset = .libPaths()[1])
      utils::install.packages(need, lib = lib, repos = "https://cloud.r-project.org")
      still <- missing_packages(spec)
      if (length(still) > 0) {
        stop("Could not install ", paste(still, collapse = ", "))
      }
    }

    args <- collect_args(req, spec)
    res <- do.call(spec$fn, c(list(tree = state$tree, dat = state$dat), args))
    state$last <- res
    state$last_title <- spec$title
    note("Ran ", spec$title)
    render_result(res, spec$title)
  }, silent = TRUE)
  if (inherits(out, "try-error")) html_error(attr(out, "condition")) else out
}


#* @get /api/result-plot
#* @serializer png list(width = 800, height = 900)
function(slot = "1", t = "", token = "") {
  obj <- NULL
  if (!is.null(state$last)) {
    if (is.list(state$last) && !is.data.frame(state$last)) {
      i <- suppressWarnings(as.integer(slot))
      if (!is.na(i) && i >= 1 && i <= length(state$last)) obj <- state$last[[i]]
    } else {
      obj <- state$last
    }
  }
  if (is.function(obj)) {
    obj()
  } else if (inherits(obj, "phylo")) {
    plot_tree(obj)
  } else {
    plot.new(); text(0.5, 0.5, "Nothing to draw")
  }
}


#* @get /api/download
#* @serializer contentType list(type = "application/zip")
function(token = "") {
  dir <- file.path(tempdir(), paste0("treewise_", as.integer(Sys.time())))
  dir.create(dir, showWarnings = FALSE)

  writeLines(c("Treewise 0.1.0",
               paste("Run date:", format(Sys.time())),
               R.version.string,
               "",
               state$log,
               "",
               "Cite: Roman-Palacios C (2026). treewise."),
             file.path(dir, "log.txt"))

  if (!is.null(state$tree)) {
    ape::write.tree(state$tree, file.path(dir, "tree.tre"))
  }
  if (!is.null(state$dat)) {
    utils::write.csv(state$dat, file.path(dir, "data.csv"), row.names = FALSE)
  }

  res <- state$last
  if (!is.null(res)) {
    items <- if (is.list(res) && !is.data.frame(res)) res else list(result = res)
    for (i in seq_along(items)) {
      nm <- names(items)[i]
      if (is.null(nm) || !nzchar(nm)) nm <- paste0("item", i)
      x <- items[[i]]
      if (is.data.frame(x)) {
        utils::write.csv(x, file.path(dir, paste0(nm, ".csv")), row.names = FALSE)
      } else if (is.function(x)) {
        grDevices::pdf(file.path(dir, paste0(nm, ".pdf")), width = 8, height = 10)
        try(x(), silent = TRUE)
        grDevices::dev.off()
      }
    }
  }

  zipfile <- paste0(dir, ".zip")
  zip::zipr(zipfile, list.files(dir, full.names = TRUE))
  readBin(zipfile, "raw", file.info(zipfile)$size)
}


#* @post /api/quit
#* @serializer html
function() {
  later::later(function() quit(save = "no"), delay = 0.5)
  "<p>Closed. You can close this tab.</p>"
}
