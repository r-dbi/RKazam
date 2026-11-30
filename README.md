
<!-- README.md and index.md are generated from README.Rmd.
     Edit that file and render it the usual way: rmarkdown::render(), devtools::build_readme(), or the Knit button.
     The cynkratemplate package must be installed; it supplies the output format. -->

# RKazam

<!-- badges: start -->

[![rcc](https://github.com/r-dbi/RKazam/workflows/rcc/badge.svg)](https://github.com/r-dbi/RKazam/actions)
[![Codecov test coverage](https://codecov.io/gh/r-dbi/RKazam/graph/badge.svg)](https://app.codecov.io/gh/r-dbi/RKazam/tree/main)
<!-- badges: end -->

RKazam is a DBI-compliant interface to the Kazam database.
It is intended to be used as boilerplate and as a worked example for new DBI backends.

A connection runs its queries through one of two engines, behind the same DBI methods:

``` r
library(DBI)
con <- dbConnect(RKazam::Kazam())                   # duckdb, the default
con <- dbConnect(RKazam::Kazam(), engine = "kazam") # the home-grown client and server
```

- `"duckdb"`, the default, wraps the [duckdb](https://r.duckdb.org) package behind a small client API (`R/duckdb.R`),
  as a real backend wraps the client library of its database.
- `"kazam"` is a home-grown client and server written in plain R (`R/kazam-client.R` and `R/kazam-server.R`).
  It supports only what DBItest needs and is kept as teaching material:
  it shows what a database does behind its client library.

The article [Implementing a DBI back end step by step](https://rkazam.r-dbi.org/articles/implementing.html)
explains the layers and walks through the history of the package, one method per pull request.

## Goals and non-goals

RKazam aims to:

- Give a new DBI backend a complete, working skeleton.
  One file per method under `R/`, each a thin method that calls a glue layer (`R/glue.R`),
  which in turn calls the client API of the engine.
  A new backend replaces the client underneath and keeps the rest.
- Be copied rather than depended on.
  The repository is a GitHub template and the package is CC0-licensed,
  so a new driver can start from it without attribution or licence obligations.
- Pass the full `DBItest` suite with both engines.
  `tests/testthat/` builds one [`DBItest::make_context()`](https://dbitest.r-dbi.org/reference/context.html) per engine and calls [`DBItest::test_all()`](https://dbitest.r-dbi.org/reference/test_all.html) for each,
  and every remaining entry in `default_skip` says why.
- Show how a backend is built, step by step.
  The vignette links each step to its pull request.
- Track DBI itself.
  `DESCRIPTION` requires DBI (\>= 1.2.0) and takes the development version from `Remotes:`,
  and the Arrow methods are implemented alongside the older ones.

It is explicitly not trying to:

- Be a database.
  The Kazam engine supports only the SQL that DBItest needs and stores 64-bit integers as doubles;
  for real work, use duckdb directly.
- Reimplement what DBI already provides.
  Where a working default exists, as for `dbQuoteIdentifier()`, `dbQuoteString()` and `dbGetInfo()` on a result,
  the method calls that default.
- Expose all of duckdb.
  The duckdb engine offers what the Kazam engine offers, through the same client API:
  for example, it exposes no schemas.

## Installation

Install from GitHub via

    # install.packages("devtools")
    devtools::install_github(c("r-dbi/DBI", "r-dbi/RKazam"))

------------------------------------------------------------------------

Please note that the 'RKazam' project is released with a [Contributor Code of Conduct](CODE_OF_CONDUCT.md).
By contributing to this project, you agree to abide by its terms.
