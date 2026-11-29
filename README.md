# RKazam

<!-- badges: start -->
[![rcc](https://github.com/r-dbi/RKazam/workflows/rcc/badge.svg)](https://github.com/r-dbi/RKazam/actions)
[![Codecov test coverage](https://codecov.io/gh/r-dbi/RKazam/graph/badge.svg)](https://app.codecov.io/gh/r-dbi/RKazam/tree/main)
<!-- badges: end -->

RKazam is a DBI-compliant interface to the hypothetical Kazam database.
It is intended to be used as boilerplate for new DBI back ends.

The data is stored in a [DuckDB](https://duckdb.org) database.
RKazam implements the DBI methods itself, in a thin layer that keeps track of connections, result sets, and transactions,
and passes only the execution of SQL and the conversion of data to DuckDB.
It passes the [DBItest](https://dbitest.r-dbi.org) test suite.
The article "Implementing a DBI back end step by step" walks through the history of this implementation.

```r
library(DBI)
con <- dbConnect(RKazam::Kazam())
dbWriteTable(con, "mtcars", mtcars)
dbGetQuery(con, "SELECT * FROM mtcars WHERE cyl = 4")
dbDisconnect(con)
```

## Installation

Install from GitHub via

```
# install.packages("devtools")
devtools::install_github(c("r-dbi/DBI", "r-dbi/RKazam"))
```

---

Please note that the 'RKazam' project is released with a
[Contributor Code of Conduct](CODE_OF_CONDUCT.md).
By contributing to this project, you agree to abide by its terms.
