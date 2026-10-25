# treewise, web version
#
# The same engine as the desktop app. registry.R, data.R and the analyses
# folder are copied in unchanged by tools/build-web.R, so an analysis written
# once appears in both front ends. Only the rendering layer differs: the
# desktop app serves HTML fragments to htmx, this one builds Shiny UI.
#
# These library() calls are not decoration. shinylive decides what to bundle
# by scanning the app for them, so a package used only as pkg::fn() would be
# missing from the build. Every package any included analysis needs has to be
# listed here.
library(shiny)
library(jsonlite)
library(ape)
library(geiger)
library(caper)
library(phytools)
library(picante)
library(phylolm)

source("R/registry.R")
source("R/data.R")
source("R/shiny-ui.R")

ANALYSES <- load_analyses("analyses")

GROUPS <- unique(vapply(ANALYSES, function(s) s$group, character(1)))
CHOICES <- lapply(GROUPS, function(g) {
  in_group <- Filter(function(s) identical(s$group, g), ANALYSES)
  stats::setNames(vapply(in_group, function(s) s$id, character(1)),
                  vapply(in_group, function(s) s$title, character(1)))
})
names(CHOICES) <- GROUPS


ui <- fluidPage(
  tags$head(
    tags$title("treewise"),
    tags$link(rel = "icon", href = "logo.svg"),
    tags$link(rel = "stylesheet", href = "web.css")),

  tags$header(
    tags$h1("treewise"),
    tags$p(class = "tagline",
           "Comparative analyses on a tree and a table, in the browser")),

  tags$div(class = "intro",
    tags$p("Load a tree and a table of species data, match them to each other,
            then pick an analysis. Everything runs inside this page. Nothing is
            uploaded anywhere, and the page works offline once it has loaded."),
    tags$p(class = "muted",
           "This is the web version, which carries the analyses that run in the
            browser. The desktop version runs the full set, including the
            diversification models.",
           tags$a(href = "https://github.com/datadiversitylab/treewise",
                  "Download it here."))),

  tags$section(class = "panel",
    tags$h2("1. Data"),
    fluidRow(
      column(6,
        fileInput("tree_file", "Tree file (Newick or NEXUS)",
                  accept = c(".tre", ".tree", ".nwk", ".newick", ".nex", ".nexus")),
        fileInput("data_file", "Table (CSV or TSV)", accept = c(".csv", ".tsv", ".txt")),
        actionButton("use_example", "Use the example data", class = "secondary")),
      column(6,
        uiOutput("data_status"))),
    uiOutput("match_controls"),
    tags$div(class = "scroll", uiOutput("facts"))),

  tags$section(class = "panel",
    tags$h2("2. Analysis"),
    tags$div(class = "scroll",
      selectInput("analysis", NULL, choices = CHOICES, selectize = FALSE, size = 12)),
    uiOutput("about")),

  tags$section(class = "panel",
    tags$h2("3. Arguments"),
    uiOutput("arguments"),
    actionButton("run", "Run analysis", class = "primary")),

  tags$section(class = "panel",
    tags$h2("4. Results"),
    uiOutput("results")),

  tags$footer(
    tags$p("Cite as Roman-Palacios (2026). treewise."),
    tags$p(tags$a(href = "https://github.com/datadiversitylab/treewise", "Source code"),
           " · ",
           tags$a(href = "https://cromanpa94.github.io/cromanpa/", "Data Diversity Lab")))
)


server <- function(input, output, session) {

  state <- reactiveValues(tree = NULL, raw = NULL, dat = NULL,
                          matched = FALSE, message = NULL, problem = NULL)

  # Loading

  observeEvent(input$use_example, {
    ex <- example_data()
    state$tree <- ex$tree
    state$raw <- ex$dat
    state$dat <- NULL
    state$matched <- FALSE
    state$problem <- NULL
    state$message <- "Example data loaded: 60 species, 13 columns."
  })

  observeEvent(input$tree_file, {
    loaded <- try(read_tree_any(input$tree_file$datapath), silent = TRUE)
    if (inherits(loaded, "try-error")) {
      state$problem <- conditionMessage(attr(loaded, "condition"))
      return()
    }
    state$tree <- loaded
    state$dat <- NULL
    state$matched <- FALSE
    state$problem <- NULL
  })

  observeEvent(input$data_file, {
    # The separator is sniffed from the first line rather than asked for, so a
    # tab separated file loads without the user having to say so
    loaded <- try({
      first <- readLines(input$data_file$datapath, n = 1, warn = FALSE)
      sep <- if (grepl("\t", first)) "\t" else ","
      utils::read.csv(input$data_file$datapath, sep = sep, stringsAsFactors = FALSE)
    }, silent = TRUE)
    if (inherits(loaded, "try-error")) {
      state$problem <- conditionMessage(attr(loaded, "condition"))
      return()
    }
    state$raw <- loaded
    state$dat <- NULL
    state$matched <- FALSE
    state$problem <- NULL
  })

  output$data_status <- renderUI({
    if (!is.null(state$problem)) {
      return(tags$p(class = "error", state$problem))
    }
    parts <- c(
      if (!is.null(state$tree)) sprintf("Tree: %d tips", ape::Ntip(state$tree)),
      if (!is.null(state$raw)) sprintf("Table: %d rows, %d columns",
                                       nrow(state$raw), ncol(state$raw)))
    if (length(parts) == 0) {
      return(tags$p(class = "muted", "Nothing loaded yet."))
    }
    tagList(lapply(parts, tags$p),
            if (!is.null(state$message)) tags$p(class = "muted", state$message))
  })

  # Matching, which is the step people forget, so it stays in front of them
  # until it has happened

  output$match_controls <- renderUI({
    if (is.null(state$tree) || is.null(state$raw)) return(NULL)
    if (state$matched) {
      return(tags$p(class = "ok",
                    sprintf("Matched on %d species.", ape::Ntip(state$tree))))
    }
    tagList(
      tags$h3(class = "sub", "Match the table to the tree"),
      fluidRow(
        column(6, selectInput("species_col", "Column holding species names",
                              choices = names(state$raw))),
        column(6, tags$div(class = "spaced",
                           actionButton("do_match", "Match", class = "primary")))))
  })

  observeEvent(input$do_match, {
    done <- try(match_data(state$tree, state$raw, input$species_col), silent = TRUE)
    if (inherits(done, "try-error")) {
      state$problem <- conditionMessage(attr(done, "condition"))
      return()
    }
    state$tree <- done$tree
    state$dat <- done$dat
    state$matched <- TRUE
    state$problem <- NULL
    state$message <- sprintf(
      "%d species matched. Dropped %d tips and %d rows.%s",
      done$n, length(done$dropped_tips), length(done$dropped_rows),
      if (done$duplicated_rows > 0) {
        sprintf(" Removed %d duplicated rows.", done$duplicated_rows)
      } else "")
  })

  output$facts <- renderUI({
    if (is.null(state$tree)) return(NULL)
    tagList(
      tags$h3(class = "sub", "What you loaded"),
      shiny_table(facts_table(tree_facts(state$tree))),
      if (!is.null(state$dat)) tagList(
        tags$h4("First rows"),
        shiny_table(utils::head(state$dat, 8))))
  })

  # Analysis

  current <- reactive({
    req(input$analysis)
    ANALYSES[[input$analysis]]
  })

  output$about <- renderUI({
    spec <- current()
    tags$p(class = "about", spec$about)
  })

  output$arguments <- renderUI({
    spec <- current()
    if (is.null(state$dat)) {
      return(tags$p(class = "muted",
                    "Load and match a tree and a table first."))
    }
    shiny_inputs(spec, state$dat)
  })

  results <- eventReactive(input$run, {
    spec <- current()
    if (is.null(state$dat)) {
      return(tags$p(class = "error", "Load and match the data first."))
    }
    args <- c(list(tree = state$tree, dat = state$dat), shiny_args(spec, input))
    res <- try(do.call(spec$fn, args), silent = TRUE)
    if (inherits(res, "try-error")) {
      return(tags$p(class = "error", conditionMessage(attr(res, "condition"))))
    }
    shiny_result(res, spec$title)
  })

  output$results <- renderUI({
    if (input$run == 0) {
      return(tags$p(class = "muted", "Results appear here."))
    }
    withProgress(message = "Running", value = 0.5, results())
  })
}


shinyApp(ui, server)
