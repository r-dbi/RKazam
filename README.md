
<!-- README.md and index.md are generated from README.Rmd.
     Edit that file and render it the usual way: rmarkdown::render(), devtools::build_readme(), or the Knit button.
     The cynkratemplate package must be installed; it supplies the output format. -->

# RKazam

<!-- badges: start -->

[![rcc](https://github.com/r-dbi/RKazam/workflows/rcc/badge.svg)](https://github.com/r-dbi/RKazam/actions)
[![Codecov test coverage](https://codecov.io/gh/r-dbi/RKazam/graph/badge.svg)](https://app.codecov.io/gh/r-dbi/RKazam/tree/main)
<!-- badges: end -->

RKazam is a DBI-compliant interface to Kazam, a small database written in plain R that lives inside the package.
It is intended to be used as boilerplate and as a worked example for new DBI backends.

The article [Implementing a DBI back end step by step](https://rkazam.r-dbi.org/articles/implementing.html)
explains the layers and walks through the history of the package, one method per pull request.

## Goals and non-goals

RKazam aims to:

- Give a new DBI backend a complete, working skeleton.
  One file per method under `R/`, each a thin method that calls a glue layer (`R/glue.R`),
  which in turn calls the client of the database (`R/kazam-client.R`).
  A new backend replaces the client and the server underneath and keeps most of the rest.
- Be copied rather than depended on.
  The repository is a GitHub template and the package is CC0-licensed,
  so a new driver can start from it without attribution or licence obligations.
- Pass the full `DBItest` suite.
  `tests/testthat/` builds a [`DBItest::make_context()`](https://dbitest.r-dbi.org/reference/context.html) and calls [`DBItest::test_all()`](https://dbitest.r-dbi.org/reference/test_all.html),
  and every remaining entry in `default_skip` says why.
- Show how a backend is built, step by step.
  The article links each step to its pull request.
- Track DBI itself.
  `DESCRIPTION` requires DBI (\>= 1.2.0) and takes the development version from `Remotes:`,
  and the Arrow methods are implemented alongside the older ones.

It is explicitly not trying to:

- Be a database for real work.
  Kazam understands only the SQL that `DBItest` needs, keeps its tables in memory,
  and stores 64-bit integers as doubles, exact only up to 2^53.
- Reimplement what DBI already provides.
  Where a working default exists, as for `dbQuoteString()` and `dbGetInfo()` on a result,
  the method calls that default and is marked optional.
- Show how to bind to a native database library.
  The client is modeled on libpq and SQLite, and its comments name the functions there that do the same,
  but it calls a server written in R instead of a library.
  See r-dbi/RPostgres and r-dbi/odbc for backends that bind to one.

## Installation

Install from GitHub via

    # install.packages("devtools")
    devtools::install_github(c("r-dbi/DBI", "r-dbi/RKazam"))

------------------------------------------------------------------------

Please note that the 'RKazam' project is released with a [Contributor Code of Conduct](CODE_OF_CONDUCT.md).
By contributing to this project, you agree to abide by its terms.
