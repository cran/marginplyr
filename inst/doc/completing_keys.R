## -----------------------------------------------------------------------------
#| eval: false

# install.packages("pak")
# pak::pkg_install("sayuks/marginplyr")
# 
# # Used for completion and for the database sections of this guide.
# install.packages(c("tidyr", "DBI", "RSQLite"))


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

has_tidyr <- marginplyr_suggest_available("tidyr")
has_sqlite <- marginplyr_suggest_available("DBI") &&
  marginplyr_suggest_available("RSQLite")


## -----------------------------------------------------------------------------
facts <- tibble(
  fact_id = 1:3,
  region = c("East", "East", "West"),
  store = c("A", "B", "C"),
  product = c("Laptop", "Monitor", "Laptop"),
  units = c(2L, 3L, 4L),
  revenue = c(200, 300, 400)
)

product_domain <- c("Laptop", "Monitor")
facts














## -----------------------------------------------------------------------------
requested_keys <- tribble(
  ~region, ~store, ~product,
  "East", "A", "Laptop",
  "East", "A", "Monitor",
  "West", "C", "Laptop",
  "West", "C", "Monitor"
)

all_keys <- requested_keys |>
  union(distinct(facts, region, store, product))

scaffolded_facts <- all_keys |>
  left_join(facts, by = c("region", "store", "product")) |>
  mutate(
    is_fact = !is.na(fact_id),
    units = dplyr::coalesce(units, 0L),
    revenue = dplyr::coalesce(revenue, 0)
  )

scaffolded_facts

