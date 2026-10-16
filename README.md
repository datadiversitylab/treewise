[![check](https://github.com/datadiversitylab/treewise/actions/workflows/check.yml/badge.svg)](https://github.com/datadiversitylab/treewise/actions/workflows/check.yml)
[![release](https://img.shields.io/github/v/release/datadiversitylab/treewise)](https://github.com/datadiversitylab/treewise/releases/latest)

# treewise

Point and click comparative analyses in R.

## What is included in this repo

    Tree
      Tree summary                size, depth, resolution, branch lengths

    Comparative models
      Phylogenetic regression     PGLS through caper
      Phylogenetic ANOVA          group means against a simulated null, phytools
      Independent contrasts       Felsenstein's contrasts for two traits, ape
      Phylogenetic PCA            phyl.pca through phytools

    Trait evolution
      Phylogenetic signal         Pagel's lambda or Blomberg's K, phytools
      Continuous model fit        BM, OU, and EB ranked by AICc, geiger
      Discrete model fit          ER, SYM, and ARD ranked by AICc, geiger
      Ancestral states            continuous, ape
      Ancestral states, discrete  node probabilities and a pie tree, ape

    Diversification
      Diversification rate        Magallon and Sanderson rates, geiger
      Lineages through time       accumulation curve with gamma, ape

    Visualization
      Plot the tree               four layouts, tips sized by a trait

This list can be easily expanded.

## Running it

    Rscript launch.R

The first run installs what the app itself needs and downloads htmx. That takes a few minutes and happens once. Note that **Load example data** simulates a tree with two continuous traits, richness counts, and a categorical column.

## Testing

    Rscript tools/test-engine.R

Loads the registry, checks that every annotation block agrees with its function, runs every analysis, and renders the results.

## Adding an analysis

Drop a file in `analyses/`. Restart the software. The new function should show up in the list. A file looks like this:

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

Always `tree` and `dat`, which is why neither is ever declared. Then one argument per `@arg` line, by name.

`dat` arrives with its rows in the same order as `tree$tip.label`, already matched and trimmed. A trait vector is just:

    x <- dat[[trait]]
    names(x) <- tree$tip.label

An analysis never changes the tree or the table.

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

### Issues are caught at load time

The registry compares the `@arg` lines against the function's own arguments and refuses to register anything that disagrees. It names the mismatch. A file that fails to parse is reported and skipped but this is never silent.

### These files are adapters

Note that most functions do not take a tree and a data frame. They need a formula, or a `comparative.data` object, or a named vector. Each file's job is to translate from the app's two inputs into whatever that function expects, and to translate the result back into a named list. Look at `analyses/pgls.R` for an example.

## Suggesting an analysis

Please open an issue. There is a form for it. 

## Layout

    R/registry.R      reads annotation blocks, validates, loads
    R/data.R          reading, matching, dropping tips, plotting
    R/render.R        specs become forms, results become HTML
    analyses/         one file per analysis
    api/plumber.R     HTTP endpoints, generic over analyses
    www/              one page, one stylesheet, one logo
    launch.R          dependencies, port, token, browser

## How it works

`launch.R` picks a free port, mints a random token, starts plumber bound to `127.0.0.1`, and opens the browser at a URL carrying the token.

htmx handles the interaction. Endpoints return HTML fragments and htmx swaps them into the page. One generic `/api/run` endpoint serves every analysis.

## Building the downloads

    bash tools/build-release.sh

Three files land in `release/`, one per platform:

    treewise-0.1.0-mac.dmg        open it, drag to the apps folder, double-click
    treewise-0.1.0-windows.zip    unzip, double-click Treewise.bat
    treewise-0.1.0-linux.tar.gz   untar, double-click treewise.sh

R has to be installed.

# Automation

Two workflows, in `.github/workflows/`.

`check.yml` runs on every push and pull request. 
`release.yml` builds all three downloads. To create a new release, use the Actions tab, pick **release**, click Run workflow, and choose patch, minor, or major. It raises the version, commits, tags, builds, and publishes. The version is included in `VERSION`.

## Future work

**Uploads.** `save_upload()` in `api/plumber.R` handles several shapes because plumber's multipart parser behaves differently across versions. If a file will not load, print `str(req$body)` in the endpoint and fix that one function.

**Multi-select arguments.** A `columns` field sends one entry per selection. `pick()` gathers repeated form fields rather than taking only the first. Check it once with two predictors selected, because this is the one place a silent wrong answer could hide.

**Column names with commas** will break a `columns` field, since the fallback splits on commas. Rename the column.

**No progress reporting for long runs**
