# render.R
# Specs become forms, results become HTML. Both directions live here so the
# api file stays thin and the analyses never touch markup.


esc <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}


options_html <- function(values, selected = NULL) {
  paste0("<option value='", esc(values), "'",
         ifelse(values %in% selected, " selected", ""), ">",
         esc(values), "</option>", collapse = "")
}


# One form field, drawn from one @arg line
render_field <- function(arg, cols, numeric_cols) {
  choices <- if (identical(arg$detail, "numeric")) numeric_cols else cols

  body <- switch(arg$type,
    column = sprintf("<select name='%s'>%s</select>",
                     arg$name, options_html(choices)),
    columns = sprintf("<select name='%s' multiple size='%d'>%s</select>",
                      arg$name, min(6, max(3, length(choices))),
                      options_html(choices)),
    numeric = sprintf("<input type='number' name='%s' value='%s' step='any'>",
                      arg$name, esc(arg$detail)),
    choice = sprintf("<select name='%s'>%s</select>",
                     arg$name, options_html(strsplit(arg$detail, ",")[[1]])),
    logical = sprintf("<input type='checkbox' name='%s' value='TRUE'%s>",
                      arg$name,
                      if (identical(toupper(arg$detail), "TRUE")) " checked" else ""),
    text = sprintf("<input type='text' name='%s'>", arg$name)
  )

  sprintf("<label>%s%s</label>", esc(arg$label), body)
}


# The whole form for one analysis
render_form <- function(spec, dat) {
  cols <- names(dat)
  numeric_cols <- cols[vapply(dat, is.numeric, logical(1))]
  if (length(numeric_cols) == 0) numeric_cols <- cols

  fields <- vapply(spec$args, render_field, character(1),
                   cols = cols, numeric_cols = numeric_cols)

  missing <- missing_packages(spec)
  warn <- if (length(missing) > 0) {
    sprintf("<p class='muted'>Needs %s, which will be installed the first time you run this.</p>",
            esc(paste(missing, collapse = ", ")))
  } else ""

  sprintf("<h3>%s</h3><p class='muted'>%s</p>%s
           <form hx-post='/api/run' hx-target='#results' hx-indicator='#busy'>
             <input type='hidden' name='id' value='%s'>
             %s
             <button class='go'>Run</button>
           </form>",
          esc(spec$title), esc(spec$about), warn, esc(spec$id),
          paste(fields, collapse = ""))
}


# The list of everything available, grouped
render_catalog <- function(analyses) {
  if (length(analyses) == 0) {
    return("<p class='muted'>No analyses found in the analyses folder.</p>")
  }
  groups <- vapply(analyses, function(s) s$group, character(1))
  out <- character(0)
  for (g in unique(groups)) {
    out <- c(out, sprintf("<h4>%s</h4>", esc(g)))
    for (s in analyses[groups == g]) {
      out <- c(out, sprintf(
        "<button class='catalog' hx-get='/api/form?id=%s' hx-target='#form'>
           <strong>%s</strong><span>%s</span></button>",
        esc(s$id), esc(s$title), esc(s$about)))
    }
  }
  paste(out, collapse = "")
}


html_table <- function(df, max_rows = 40) {
  if (nrow(df) == 0) return("<p class='muted'>No rows.</p>")
  shown <- utils::head(df, max_rows)
  for (j in seq_along(shown)) {
    if (is.numeric(shown[[j]])) shown[[j]] <- signif(shown[[j]], 4)
  }
  head_row <- paste0("<th>", esc(names(shown)), "</th>", collapse = "")
  body <- apply(shown, 1, function(r) {
    paste0("<tr>", paste0("<td>", esc(r), "</td>", collapse = ""), "</tr>")
  })
  more <- if (nrow(df) > max_rows) {
    sprintf("<p class='muted'>Showing %d of %d rows, the download has all of them.</p>",
            max_rows, nrow(df))
  } else ""
  paste0("<table><thead><tr>", head_row, "</tr></thead><tbody>",
         paste(body, collapse = ""), "</tbody></table>", more)
}


html_error <- function(e) {
  sprintf("<div class='error'><strong>Could not run that.</strong><br>%s</div>",
          esc(conditionMessage(e)))
}


# One returned element becomes HTML, chosen by what it is rather than by any
# declaration in the annotation block
render_value <- function(x, name = NULL, slot = NULL) {
  heading <- if (is.null(name) || !nzchar(name)) "" else
    sprintf("<h4>%s</h4>", esc(gsub("_", " ", name)))

  if (is.function(x)) {
    return(sprintf("%s<img src='/api/result-plot?slot=%s&t=%s&token=%s' alt='figure'>",
                   heading, esc(slot), as.integer(Sys.time()),
                   Sys.getenv("TREEWISE_TOKEN", "")))
  }
  if (inherits(x, "phylo")) {
    return(sprintf("%s<img src='/api/result-plot?slot=%s&t=%s&token=%s' alt='tree'>",
                   heading, esc(slot), as.integer(Sys.time()),
                   Sys.getenv("TREEWISE_TOKEN", "")))
  }
  if (is.data.frame(x)) {
    return(paste0(heading, html_table(x)))
  }
  if ((is.numeric(x) || is.character(x) || is.logical(x)) && length(x) == 1) {
    v <- if (is.numeric(x)) signif(x, 4) else x
    return(sprintf("%s<p class='value'>%s</p>", heading, esc(v)))
  }
  if (is.numeric(x) && length(x) > 1 && !is.null(names(x))) {
    return(paste0(heading, html_table(
      data.frame(name = names(x), value = as.numeric(x), stringsAsFactors = FALSE))))
  }
  sprintf("%s<pre>%s</pre>", heading,
          esc(paste(utils::capture.output(print(x)), collapse = "\n")))
}


# A whole result. A bare object is shown on its own, a named list element by element.
render_result <- function(res, title) {
  if (!is.list(res) || is.data.frame(res) || inherits(res, "phylo")) {
    return(paste0(sprintf("<h3>%s</h3>", esc(title)),
                  render_value(res, slot = "1")))
  }
  parts <- character(0)
  for (i in seq_along(res)) {
    parts <- c(parts, render_value(res[[i]], names(res)[i], slot = as.character(i)))
  }
  paste0(sprintf("<h3>%s</h3>", esc(title)), paste(parts, collapse = ""))
}
