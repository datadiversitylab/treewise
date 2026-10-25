# shiny-ui.R
# Turns the same annotation specs into Shiny inputs, and the same returned
# lists into Shiny output. The desktop app uses render.R for htmx; this is the
# only file that differs between the two front ends.


# One input per @arg line, built from the spec rather than written by hand
shiny_input <- function(arg, dat) {
  cols <- names(dat)
  numeric_cols <- cols[vapply(dat, is.numeric, logical(1))]
  if (length(numeric_cols) == 0) numeric_cols <- cols
  choices <- if (identical(arg$detail, "numeric")) numeric_cols else cols

  switch(arg$type,
    column = shiny::selectInput(arg$name, arg$label, choices = choices),
    columns = shiny::selectizeInput(arg$name, arg$label, choices = choices,
                                    multiple = TRUE),
    numeric = shiny::numericInput(arg$name, arg$label,
                                  value = as.numeric(arg$detail), step = NA),
    choice = shiny::selectInput(arg$name, arg$label,
                                choices = strsplit(arg$detail, ",")[[1]]),
    logical = shiny::checkboxInput(arg$name, arg$label,
                                   value = identical(toupper(arg$detail), "TRUE")),
    text = shiny::textInput(arg$name, arg$label, value = "")
  )
}


shiny_inputs <- function(spec, dat) {
  if (length(spec$args) == 0) {
    return(shiny::p(class = "muted", "This analysis takes no arguments."))
  }
  shiny::tagList(lapply(spec$args, shiny_input, dat = dat))
}


# Collect the inputs for one analysis, coerced the way the function expects
shiny_args <- function(spec, input) {
  out <- list()
  for (a in spec$args) {
    value <- input[[a$name]]
    out[[a$name]] <- switch(a$type,
      numeric = as.numeric(value),
      logical = isTRUE(value),
      columns = as.character(value),
      as.character(value)[1])
  }
  out
}


# A figure becomes a data URI rather than a Shiny plot output. That keeps the
# whole result in one piece of UI, so an analysis returning three figures needs
# no dynamic output registration and behaves the same in the browser.
plot_to_uri <- function(fn, width = 800, height = 900) {
  path <- tempfile(fileext = ".png")
  grDevices::png(path, width = width, height = height, res = 96)
  drawn <- try(fn(), silent = TRUE)
  grDevices::dev.off()
  if (inherits(drawn, "try-error")) return(NULL)
  raw_png <- readBin(path, "raw", file.info(path)$size)
  paste0("data:image/png;base64,", jsonlite::base64_enc(raw_png))
}


# tree_facts returns a named list of single values, which reads better as two
# columns than as one very wide row
facts_table <- function(facts) {
  values <- vapply(facts, function(v) {
    if (is.numeric(v)) as.character(signif(v, 4)) else as.character(v)
  }, character(1))
  data.frame(property = gsub("_", " ", names(facts)),
             value = unname(values),
             row.names = NULL, stringsAsFactors = FALSE)
}


shiny_table <- function(df, max_rows = 40) {
  shown <- utils::head(df, max_rows)
  for (j in seq_along(shown)) {
    if (is.numeric(shown[[j]])) shown[[j]] <- signif(shown[[j]], 4)
  }
  shiny::tagList(
    shiny::tags$table(
      class = "result-table",
      shiny::tags$thead(shiny::tags$tr(lapply(names(shown), shiny::tags$th))),
      shiny::tags$tbody(
        lapply(seq_len(nrow(shown)), function(i) {
          shiny::tags$tr(lapply(as.character(unlist(shown[i, ])), shiny::tags$td))
        }))),
    if (nrow(df) > max_rows) {
      shiny::p(class = "muted",
               sprintf("Showing %d of %d rows.", max_rows, nrow(df)))
    })
}


# One returned element becomes UI, chosen by what it is. Same dispatch rule as
# the desktop renderer, so an analysis file needs no knowledge of either.
shiny_value <- function(x, name = NULL) {
  heading <- if (is.null(name) || !nzchar(name)) NULL else {
    shiny::h4(gsub("_", " ", name))
  }

  if (is.function(x)) {
    uri <- plot_to_uri(x)
    return(shiny::tagList(heading,
      if (is.null(uri)) shiny::p(class = "muted", "This figure could not be drawn")
      else shiny::tags$img(src = uri, class = "result-figure")))
  }
  if (inherits(x, "phylo")) {
    uri <- plot_to_uri(function() plot_tree(x))
    return(shiny::tagList(heading, shiny::tags$img(src = uri, class = "result-figure")))
  }
  if (is.data.frame(x)) {
    return(shiny::tagList(heading, shiny_table(x)))
  }
  if ((is.numeric(x) || is.character(x) || is.logical(x)) && length(x) == 1) {
    value <- if (is.numeric(x)) signif(x, 4) else x
    return(shiny::tagList(heading, shiny::p(class = "result-value", as.character(value))))
  }
  if (is.numeric(x) && length(x) > 1 && !is.null(names(x))) {
    return(shiny::tagList(heading, shiny_table(
      data.frame(name = names(x), value = as.numeric(x),
                 stringsAsFactors = FALSE))))
  }
  shiny::tagList(heading,
                 shiny::tags$pre(paste(utils::capture.output(print(x)),
                                       collapse = "\n")))
}


shiny_result <- function(res, title) {
  if (!is.list(res) || is.data.frame(res) || inherits(res, "phylo")) {
    return(shiny::tagList(shiny::h3(title), shiny_value(res)))
  }
  shiny::tagList(
    shiny::h3(title),
    lapply(seq_along(res), function(i) shiny_value(res[[i]], names(res)[i])))
}
