## -----------------------------------------------------------------------------
#| eval: false

# install.packages("pak")
# pak::pkg_install("sayuks/marginplyr")
# 
# # Used for the optional backend sections of this guide.
# install.packages(c("DBI", "duckdb", "RSQLite", "dtplyr", "arrow"))


## ----setup--------------------------------------------------------------------
#| message: false

library(marginplyr)
library(dplyr)


## -----------------------------------------------------------------------------
#| include: false

# Base R translates its own diagnostics, and a rejected call shows them, so
# the page carries English whatever locale it is rendered in.
Sys.setenv(LANGUAGE = "en")

# `marginplyr_suggest_available()` answers what a bare installation check
# could not: whether the installed package satisfies the version DESCRIPTION
# requires. AGENTS.md is authoritative for which guards must go through it.
source(system.file("suggests", "guard.R", package = "marginplyr"))

has_duckdb <- marginplyr_suggest_available("DBI") &&
  marginplyr_suggest_available("duckdb")
# dbplyr's SQLite simulator opens no connection, but rendering its SQL reads
# the installed driver version through RSQLite.
has_sqlite_simulator <- marginplyr_suggest_available("RSQLite")
# The dtplyr chunks that call `data.table::as.data.table()` are behind this
# guard and need none of their own, dtplyr importing data.table.
has_dtplyr <- marginplyr_suggest_available("dtplyr")
has_arrow <- marginplyr_suggest_available("arrow")


## -----------------------------------------------------------------------------
january_sales <- retail_sales |>
  filter(year == 2026L, month == "Jan")

local_result <- january_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    level = grouping_id(region, store),
    .grouping = rollup(region, store)
  ) |>
  arrange(region, store)

local_result


## -----------------------------------------------------------------------------
postgres_sales <- dbplyr::tbl_lazy(
  january_sales,
  con = dbplyr::simulate_postgres()
)

postgres_query <- postgres_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    level = grouping_id(region, store),
    .grouping = rollup(region, store)
  ) |>
  arrange(region, store)


## -----------------------------------------------------------------------------
show_query(postgres_query)


## -----------------------------------------------------------------------------
dbplyr::tbl_lazy(
  retail_sales,
  con = dbplyr::simulate_postgres()
) |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    .grouping = grouping_spec(
      rollup(year, month),
      rollup(region, store)
    )
  ) |>
  show_query()






















## -----------------------------------------------------------------------------
#| eval: false

# # `expr` is evaluated after the limit is set, and the limit is lifted
# # however the call ends.
# within_time_limit <- function(expr, seconds) {
#   setTimeLimit(elapsed = seconds, transient = TRUE)
#   on.exit(setTimeLimit(elapsed = Inf))
#   expr
# }
# 
# report <- tryCatch(
#   within_time_limit(
#     summarize_with_margins(
#       sales,
#       revenue = sum(revenue),
#       .grouping = cube(all_of(chosen))
#     ),
#     seconds = 30
#   ),
#   error = function(cnd) NULL
# )










## -----------------------------------------------------------------------------
parent_query <- postgres_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    revenue_share = share_of_parent(revenue),
    .grouping = rollup(region, store),
    .check_share_source = FALSE
  )

show_query(parent_query)

