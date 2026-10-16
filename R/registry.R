# registry.R
# Reads the analyses folder and turns each annotation block into a spec the
# interface can render. Nothing here knows what any analysis does.
#
# An analysis file looks like this:
#
#   #' @analysis Phylogenetic generalized least squares
#   #' @group Comparative models
#   #' @about Fits PGLS through caper.
#   #' @needs caper
#   #' @arg response column numeric Response variable
#   #' @arg predictors columns numeric Predictors
#   run_pgls <- function(tree, dat, response, predictors) { ... }
#
# tree and dat are never declared, every analysis receives both.


# Argument types the interface knows how to draw
ARG_TYPES <- c("column", "columns", "numeric", "choice", "logical", "text")


# Turn one @arg line into a list describing one form field
parse_arg <- function(txt) {
  parts <- strsplit(trimws(txt), "\\s+")[[1]]
  if (length(parts) < 2) {
    stop("An @arg line needs a name and a type: ", txt)
  }
  name <- parts[1]
  type <- parts[2]
  rest <- parts[-(1:2)]

  if (!type %in% ARG_TYPES) {
    stop("Unknown argument type '", type, "'. Allowed: ",
         paste(ARG_TYPES, collapse = ", "))
  }

  detail <- NULL
  if (type %in% c("column", "columns")) {
    # An optional filter, so a field can offer only numeric columns
    if (length(rest) > 0 && rest[1] %in% c("numeric", "any")) {
      detail <- rest[1]
      rest <- rest[-1]
    }
  } else if (type %in% c("numeric", "choice", "logical")) {
    if (length(rest) == 0) {
      stop("@arg ", name, " of type ", type, " needs a default or a list of values")
    }
    detail <- rest[1]
    rest <- rest[-1]
  }

  label <- if (length(rest) > 0) paste(rest, collapse = " ") else name
  list(name = name, type = type, detail = detail, label = label)
}


# Read one analysis file and return its spec plus the function itself
parse_analysis <- function(path) {
  lines <- readLines(path, warn = FALSE)

  tags <- grep("^\\s*#'", lines, value = TRUE)
  tags <- sub("^\\s*#'\\s?", "", tags)
  if (length(tags) == 0) {
    stop("No annotation block in ", basename(path))
  }

  value_of <- function(tag) {
    hit <- grep(paste0("^@", tag, "\\b"), tags, value = TRUE)
    if (length(hit) == 0) return(NULL)
    trimws(sub(paste0("^@", tag, "\\s*"), "", hit[1]))
  }

  arg_lines <- grep("^@arg\\b", tags, value = TRUE)
  args <- lapply(arg_lines, function(l) parse_arg(sub("^@arg\\s*", "", l)))

  # The annotated function is the first one defined after the block, which lets
  # a file keep helper functions above it
  block_end <- max(grep("^\\s*#'", lines))
  fn_at <- grep("^\\s*[A-Za-z._][A-Za-z0-9._]*\\s*<-\\s*function", lines)
  fn_at <- fn_at[fn_at > block_end]
  if (length(fn_at) == 0) {
    stop("No function defined after the annotation block in ", basename(path))
  }
  fn_name <- trimws(sub("\\s*<-.*$", "", lines[fn_at[1]]))

  title <- value_of("analysis")
  if (is.null(title)) stop("Missing @analysis in ", basename(path))

  needs <- value_of("needs")
  needs <- if (is.null(needs)) character(0) else strsplit(needs, "\\s+")[[1]]

  list(id = sub("\\.[Rr]$", "", basename(path)),
       title = title,
       group = if (is.null(value_of("group"))) "Other" else value_of("group"),
       about = if (is.null(value_of("about"))) "" else value_of("about"),
       needs = needs,
       args = args,
       fn_name = fn_name,
       file = path)
}


# Compare what the block declares against what the function actually takes.
# This is what stops a comment block from drifting away from its function.
validate_spec <- function(spec, fn) {
  formal_names <- setdiff(names(formals(fn)), c("tree", "dat"))
  declared <- vapply(spec$args, function(a) a$name, character(1))

  undeclared <- setdiff(formal_names, declared)
  unknown <- setdiff(declared, formal_names)

  if (length(undeclared) > 0 || length(unknown) > 0) {
    msg <- paste0("The annotation in ", basename(spec$file), " does not match ",
                  spec$fn_name, "().")
    if (length(undeclared) > 0) {
      msg <- paste0(msg, " Arguments with no @arg line: ",
                    paste(undeclared, collapse = ", "), ".")
    }
    if (length(unknown) > 0) {
      msg <- paste0(msg, " @arg lines for arguments the function does not take: ",
                    paste(unknown, collapse = ", "), ".")
    }
    stop(msg)
  }
  invisible(TRUE)
}


# Load every analysis in a folder. A file that fails to parse is reported and
# skipped, so one broken analysis never stops the app from starting.
load_analyses <- function(dir) {
  files <- list.files(dir, pattern = "\\.[Rr]$", full.names = TRUE)
  out <- list()
  for (f in files) {
    loaded <- try({
      spec <- parse_analysis(f)
      env <- new.env(parent = globalenv())
      sys.source(f, envir = env)
      fn <- get(spec$fn_name, envir = env)
      validate_spec(spec, fn)
      spec$fn <- fn
      spec
    }, silent = TRUE)

    if (inherits(loaded, "try-error")) {
      message("Skipping ", basename(f), ": ", conditionMessage(attr(loaded, "condition")))
    } else {
      out[[loaded$id]] <- loaded
    }
  }
  out[order(vapply(out, function(s) paste(s$group, s$title), character(1)))]
}


# Packages an analysis needs that are not installed yet
missing_packages <- function(spec) {
  spec$needs[!vapply(spec$needs, requireNamespace, logical(1), quietly = TRUE)]
}
