[![check](https://github.com/datadiversitylab/treewise/actions/workflows/check.yml/badge.svg)](https://github.com/datadiversitylab/treewise/actions/workflows/check.yml)
[![release](https://img.shields.io/github/v/release/datadiversitylab/treewise)](https://github.com/datadiversitylab/treewise/releases/latest)
[![DOI](https://zenodo.org/badge/github/1421683798.svg)](https://doi.org/10.5281/zenodo.24942596)

# treewise

Point and click comparative analyses in R.

## Running it

    Rscript launch.R

The first run installs what the app itself needs and downloads htmx. That takes a few minutes but only happens once. Note that **Load example data** simulates a tree with two continuous traits, richness counts, and a categorical column.

## Testing

    Rscript tools/test-engine.R

This routine loads the registry, checks that every annotation block agrees with its function, runs all of the analysis that are currently implemented in treewise, and renders the results.

## Adding an analysis

Adding a new analysis involves dropping a file under `analyses/`. Once that has happened, restart the software. The new function should show up in the list. A file looks like this:

```r
#' @analysis Phylogenetic regression
#' @group Comparative models
#' @about Generalized least squares with phylogenetic covariance, through caper.
#' @needs caper
#' @arg response column numeric Response variable
#' @arg predictors columns numeric Predictors
#' @arg lambda choice ML,1,0 Branch length scaling

run_pgls <- function(tree, dat, response, predictors, lambda = "ML") {
  ...
  list(lambda = ..., r_squared = ..., coefficients = ...)
}
```

### The tags

    @analysis   the name shown in the list, required
    @group      the heading it appears under, defaults to Other
    @about      one line describing it
    @needs      packages, installed on first use
    @arg        one per argument, one form field each

### Argument types

    @arg <name> column   [numeric] <label>    one column, dropdown
    @arg <name> columns  [numeric] <label>    several columns, multi-select
    @arg <name> numeric  <default> <label>    a number box
    @arg <name> choice   <a,b,c>   <label>    a dropdown of fixed values
    @arg <name> logical  <TRUE>    <label>    a checkbox
    @arg <name> text               <label>    a text box

Writing `numeric` after `column` or `columns` offers only the numeric columns.

### What the function receives

Mos of the time, functions receive a `tree` and `dat`. This is why these two are not declared explicitly as they are always passed to each function. Then one argument per `@arg` line, by name.

`dat` arrives with its rows in the same order as `tree$tip.label`, already matched and trimmed. A trait vector is just:

    x <- dat[[trait]]
    names(x) <- tree$tip.label

Note that an analysis never changes the tree or the table that gets passed to it.

### What the function returns

A named list. Each element is rendered by what it is.

    data frame        a table, and a csv in the download
    one number        a large figure with the element name as its label
    one string        a line of text
    a function        called to draw, shown as an image, saved as a pdf
    a phylo object    plotted, and written to the download
    anything else     printed

If a function is returned, the analysis makes a figure. It takes no arguments and draws with whatever plotting code you define.

### Helper functions

The block documents the function right after it, the same rule roxygen uses. So any helper an analysis needs should be placed above the block. If a helper sits between the block and the main function, the registry registers the helper, validation fails, and the startup message names the function it found. `analyses/diversification.R` shows the layout.

### Issues are expected to be caught at load time

The registry compares the `@arg` lines against the function's own arguments and refuses to register anything that disagrees. A file that fails to parse is reported and skipped to ensure that treewise is robust to these problems (yet, these problems get explicitly reported).

### These files are adapters

Note that most functions do not take a tree and a data frame. They need a formula, or a `comparative.data` object, or a named vector. Each file's job is to translate from the app's two inputs into whatever that function expects, and to translate the result back into a named list. Look at `analyses/pgls.R` for an example.

## Suggesting an analysis

To suggest a new analysis, please open an issue. There is already a template for it in treewise's repository. 

## Layout

    R/registry.R      reads annotation blocks, validates, loads
    R/data.R          reading, matching, dropping tips, plotting
    R/render.R        specs become forms, results become HTML
    analyses/         one file per analysis
    api/plumber.R     HTTP endpoints, generic over analyses
    www/              one page, one stylesheet, one logo
    launch.R          dependencies, port, token, browser

## How it works

In general, `launch.R` picks a free port, generates a random token, starts plumber bound to `127.0.0.1`, and opens the browser at a URL that carries the token.

Note that htmx handles interactions. Endpoints return HTML fragments and htmx swaps them into the page. We use a single generic `/api/run` endpoint to serve every analysis.

## Building the downloads

To generate the releases, one should use the following code from the root:

    bash tools/build-release.sh

Once it runs, three files are saved to `release/`. Each of these should be used to open the point and click software in each OS:

    treewise-0.1.0-mac.dmg        open it, drag to the apps folder, double-click
    treewise-0.1.0-windows.zip    unzip, double-click Treewise.bat
    treewise-0.1.0-linux.tar.gz   untar, double-click treewise.sh

Note that R has to be installed for treewise to work.

## Future work

There are a number of aspects that remain to be explored in treewise for future releases.

- **Uploads.** `save_upload()` in `api/plumber.R` handles several shapes because plumber's multipart parser behaves differently across versions. If a file will not load, print `str(req$body)` in the endpoint and fix that one function.
- **Multi-select arguments.** A `columns` field sends one entry per selection. `pick()` gathers repeated form fields rather than taking only the first. Check it once with two predictors selected, because this is the one place a silent wrong answer could hide.
- **Column names with commas** will break a `columns` field, since the fallback splits on commas. Rename the column.
- **No progress reporting for long runs**
