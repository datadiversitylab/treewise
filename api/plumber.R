# plumber.R
# The HTTP layer. It knows about screens and state, never about statistics.
# Adding an analysis needs no change to this file.

app_root <- Sys.getenv("TREEWISE_ROOT", unset = getwd())
in_app <- function(...) file.path(app_root, ...)

# The launcher sets this, but read the file directly so the API also reports
# the right version when it is started some other way
app_version <- Sys.getenv("TREEWISE_VERSION", unset = "")
if (!nzchar(app_version)) {
  version_file <- in_app("VERSION")
  app_version <- if (file.exists(version_file)) {
    trimws(readLines(version_file, warn = FALSE)[1])
  } else {
    "dev"
  }
}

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


# The tree to show and to process, which is the matched one once it exists
current_tree <- function() {
  if (!is.null(state$tree)) state$tree else state$tree0
}

current_data <- function() {
  if (!is.null(state$dat)) state$dat else state$dat0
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


# Out of band swap, so one response can refresh more than one panel
oob <- function(id, html) {
  sprintf("<div id='%s' hx-swap-oob='true'>%s</div>", id, html)
}

with_panels <- function(main) {
  paste0(main, oob("visual", visual_panel()), oob("adjust", adjust_panel()))
}


# Panel 1, loading and matching
loader_panel <- function(message = "") {
  if (is.null(state$tree0)) {
    return(paste0(message, "<p class='muted'>Load a tree to begin.</p>"))
  }
  if (is.null(state$dat0)) {
    return(sprintf("%s<p class='ok'>Tree loaded: %d tips.</p>
                    <p class='muted'>Now load a table.</p>",
                   message, ape::Ntip(state$tree0)))
  }
  if (is.null(state$tree)) {
    return(sprintf("%s
      <p class='ok'>Table loaded: %d rows, %d columns.</p>
      <form hx-post='/api/match' hx-target='#loader' hx-swap='innerHTML'>
        <label>Species column<select name='species_col'>%s</select></label>
        <button class='go'>Match tree and table</button>
      </form>",
      message, nrow(state$dat0), ncol(state$dat0),
      options_html(names(state$dat0))))
  }
  sprintf("%s
    <p class='ok'>%d species matched on <code>%s</code>.</p>
    <form hx-post='/api/unmatch' hx-target='#loader' hx-swap='innerHTML'>
      <button class='link'>Match again</button>
    </form>",
    message, ape::Ntip(state$tree), esc(state$species_col))
}


# Panel 2, looking at what was loaded. Works with a tree alone.
visual_panel <- function() {
  tree <- current_tree()
  if (is.null(tree)) return("<p class='muted'>Load a tree.</p>")

  facts <- tree_facts(tree)
  fact_rows <- paste0(
    "<tr><td>", c("tips", "internal nodes", "root to tip depth", "ultrametric",
                  "fully resolved", "rooted", "mean branch length",
                  "shortest branch"),
    "</td><td>",
    c(facts$tips, facts$internal_nodes, signif(facts$root_to_tip_depth, 4),
      if (facts$ultrametric) "yes" else "no",
      if (facts$fully_resolved) "yes" else "no",
      if (facts$rooted) "yes" else "no",
      signif(facts$mean_branch_length, 4), signif(facts$shortest_branch, 4)),
    "</td></tr>", collapse = "")

  tips <- tip_preview(tree)
  tip_html <- sprintf(
    "<h4>Tip names</h4><p class='preview'>%s%s</p>",
    esc(paste(tips$shown, collapse = ", ")),
    if (tips$total > length(tips$shown))
      sprintf(" and %d more", tips$total - length(tips$shown)) else "")

  dat <- current_data()
  data_html <- if (is.null(dat)) {
    "<h4>Table</h4><p class='muted'>No table loaded.</p>"
  } else {
    sprintf("<h4>Table</h4>
      <p class='preview'>%d rows, %d columns.</p>
      <select name='column' hx-get='/api/preview' hx-target='#data-preview'
              hx-trigger='change'>%s</select>
      <div id='data-preview'><p class='muted'>Pick a column to preview it.</p></div>",
      nrow(dat), ncol(dat), options_html(names(dat)))
  }

  sprintf("<table class='compact'><tbody>%s</tbody></table>%s
           <img src='/api/tree-plot?t=%s&token=%s' alt='tree'>%s",
          fact_rows, tip_html, as.integer(Sys.time()),
          Sys.getenv("TREEWISE_TOKEN", ""), data_html)
}


# Panel 3, changing the tree or the table before any analysis
adjust_panel <- function() {
  tree <- current_tree()
  if (is.null(tree)) return("<p class='muted'>Load a tree.</p>")

  tree_html <- sprintf(
    "<h4>Tree</h4>
     <form hx-post='/api/process' hx-target='#adjust' hx-swap='innerHTML'>
       <label>Processing step
         <select name='action'>
           <option value='ultrametric'>Make ultrametric (extend tips)</option>
           <option value='binary'>Resolve polytomies (zero length)</option>
         </select>
       </label>
       <button>Apply</button>
     </form>
     <p class='muted'>Currently %s and %s.</p>",
    if (ape::is.ultrametric(tree)) "ultrametric" else "not ultrametric",
    if (ape::is.binary(tree)) "fully resolved" else "not fully resolved")

  dat <- current_data()
  if (is.null(dat)) {
    return(paste0(tree_html, "<h4>Table</h4><p class='muted'>No table loaded.</p>"))
  }

  numeric_cols <- names(dat)[vapply(dat, is.numeric, logical(1))]
  if (length(numeric_cols) == 0) numeric_cols <- names(dat)

  transform_html <- sprintf(
    "<h4>Transform a column</h4>
     <form hx-post='/api/transform' hx-target='#adjust' hx-swap='innerHTML'>
       <label>Column<select name='column'>%s</select></label>
       <label>Transform
         <select name='transform'>
           <option value='log'>log</option>
           <option value='log10'>log10</option>
           <option value='sqrt'>square root</option>
           <option value='scale'>z score</option>
         </select>
       </label>
       <button>Add column</button>
     </form>
     <p class='muted'>The original column is kept, and the result is added
     alongside it.</p>",
    options_html(numeric_cols))

  # Only offered after matching, because removing a row has to remove its tip
  missing_html <- if (is.null(state$dat)) "" else {
    counts <- vapply(state$dat, function(col) {
      sum(is.na(col) | (is.character(col) & trimws(as.character(col)) == ""))
    }, numeric(1))
    incomplete <- names(counts)[counts > 0]
    if (length(incomplete) == 0) {
      "<h4>Missing values</h4><p class='muted'>No column has missing values.</p>"
    } else {
      sprintf(
        "<h4>Missing values</h4>
         <form hx-post='/api/drop-missing' hx-target='#adjust' hx-swap='innerHTML'>
           <label>Drop species with no value in<select name='column'>%s</select></label>
           <button>Drop</button>
         </form>
         <p class='muted'>%s</p>",
        paste0("<option value='", esc(incomplete), "'>", esc(incomplete),
               " (", counts[incomplete], " missing)</option>", collapse = ""),
        "Most analyses refuse missing data, so drop the species you cannot use before running one.")
    }
  }

  paste0(tree_html, transform_html, missing_html)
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
  list(alive = TRUE, version = app_version, root = app_root,
       analyses = length(state$analyses))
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
  with_panels(loader_panel("<p class='ok'>Example loaded.</p>"))
}


#* @post /api/tree
#* @parser multi
#* @serializer html
function(req) {
  out <- try({
    state$tree0 <- read_tree_any(save_upload(req$body$tree, ".tre"))
    state$tree <- NULL
    state$dat <- NULL
    note("Loaded a tree with ", ape::Ntip(state$tree0), " tips")
    with_panels(loader_panel())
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
    state$dat <- NULL
    note("Loaded a table with ", nrow(state$dat0), " rows")
    with_panels(loader_panel())
  }, silent = TRUE)
  if (inherits(out, "try-error")) html_error(attr(out, "condition")) else out
}


#* Match the tree and the table. A failure keeps the picker so another column
#* can be tried straight away.
#* @post /api/match
#* @serializer html
function(req, species_col = "") {
  col <- pick(req$body, "species_col")
  if (is.null(col)) col <- species_col

  attempt <- try({
    m <- match_data(state$tree0, state$dat0, col)
    state$tree <- m$tree
    state$dat <- m$dat
    state$species_col <- col
    m
  }, silent = TRUE)

  if (inherits(attempt, "try-error")) {
    state$tree <- NULL
    state$dat <- NULL
    return(with_panels(loader_panel(html_error(attr(attempt, "condition")))))
  }

  note("Matched on ", col, ", ", attempt$n, " species kept, ",
       length(attempt$dropped_tips), " tips and ", length(attempt$dropped_rows),
       " rows dropped")

  detail <- sprintf("<p class='muted'>%d tips had no row. %d rows had no tip.%s</p>",
                    length(attempt$dropped_tips), length(attempt$dropped_rows),
                    if (attempt$duplicated_rows > 0)
                      sprintf(" %d duplicate species names were removed.",
                              attempt$duplicated_rows) else "")
  with_panels(loader_panel(detail))
}


#* @post /api/unmatch
#* @serializer html
function() {
  state$tree <- NULL
  state$dat <- NULL
  note("Reset to the loaded files")
  with_panels(loader_panel())
}


#* Ultrametrize or resolve the tree. Applies to the loaded tree and clears the
#* match, so the order is always process then match.
#* @post /api/process
#* @serializer html
function(req, action = "") {
  act <- pick(req$body, "action")
  if (is.null(act)) act <- action

  out <- try({
    state$tree0 <- process_tree(state$tree0, act)
    state$tree <- NULL
    state$dat <- NULL
    note("Tree processing: ", act)
    paste0(adjust_panel(),
           oob("loader", loader_panel(sprintf(
             "<p class='ok'>Tree processed (%s). Match again to continue.</p>",
             esc(act)))),
           oob("visual", visual_panel()))
  }, silent = TRUE)
  if (inherits(out, "try-error")) {
    paste0(adjust_panel(), oob("loader", loader_panel(html_error(attr(out, "condition")))))
  } else {
    out
  }
}


#* @post /api/transform
#* @serializer html
function(req, column = "", transform = "") {
  col <- pick(req$body, "column"); if (is.null(col)) col <- column
  tr <- pick(req$body, "transform"); if (is.null(tr)) tr <- transform

  out <- try({
    if (!is.null(state$dat)) {
      res <- transform_column(state$dat, col, tr)
      state$dat <- res$dat
      state$dat0 <- transform_column(state$dat0, col, tr)$dat
    } else {
      res <- transform_column(state$dat0, col, tr)
      state$dat0 <- res$dat
    }
    note("Added column ", res$name)
    paste0(adjust_panel(),
           oob("visual", visual_panel()),
           oob("loader", loader_panel(sprintf(
             "<p class='ok'>Added <code>%s</code>.</p>", esc(res$name)))))
  }, silent = TRUE)
  if (inherits(out, "try-error")) {
    paste0(adjust_panel(), oob("loader", loader_panel(html_error(attr(out, "condition")))))
  } else {
    out
  }
}


#* @post /api/drop-missing
#* @serializer html
function(req, column = "") {
  col <- pick(req$body, "column"); if (is.null(col)) col <- column

  out <- try({
    if (is.null(state$dat)) stop("Match a tree and a table first")
    res <- drop_missing(state$tree, state$dat, state$species_col, col)
    state$tree <- res$tree
    state$dat <- res$dat
    note("Dropped ", length(res$removed), " species with no value in ", col)
    paste0(adjust_panel(),
           oob("visual", visual_panel()),
           oob("loader", loader_panel(sprintf(
             "<p class='ok'>Dropped %d species with no <code>%s</code>. %d remain.</p>",
             length(res$removed), esc(col), ape::Ntip(state$tree)))))
  }, silent = TRUE)
  if (inherits(out, "try-error")) {
    paste0(adjust_panel(), oob("loader", loader_panel(html_error(attr(out, "condition")))))
  } else {
    out
  }
}


#* @get /api/preview
#* @serializer html
function(column = "") {
  out <- try({
    p <- column_preview(current_data(), column)
    sprintf("<p class='preview'><strong>%s</strong> (%s), %d distinct, %d missing<br>%s%s</p>",
            esc(p$column), p$type, p$distinct, p$missing,
            esc(paste(p$shown, collapse = ", ")),
            if (p$total > length(p$shown))
              sprintf(" and %d more", p$total - length(p$shown)) else "")
  }, silent = TRUE)
  if (inherits(out, "try-error")) html_error(attr(out, "condition")) else out
}


#* @get /api/tree-plot
#* @serializer png list(width = 560, height = 620)
function(t = "", token = "") {
  tree <- current_tree()
  if (is.null(tree)) {
    plot.new(); text(0.5, 0.5, "No tree loaded")
  } else {
    plot_tree(tree, show_labels = ape::Ntip(tree) <= 60)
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
    return("<p class='muted'>Match a tree and a table in step 1 first.</p>")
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
      stop("Match a tree and a table in step 1 first")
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

  writeLines(c(paste("treewise", app_version),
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
