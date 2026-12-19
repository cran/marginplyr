## -----------------------------------------------------------------------------
#| eval: false

# install.packages("pak")
# pak::pkg_install("sayuks/marginplyr")
# 
# # Used for the parts of this guide that execute against a database, for the
# # crosstabs, and for the printed table.
# install.packages(c("DBI", "duckdb", "knitr", "tidyr"))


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
has_tidyr <- marginplyr_suggest_available("tidyr")
has_knitr <- marginplyr_suggest_available("knitr")


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .by = year,
    .grouping = rollup(region, store)
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .by = year,
    .grouping = rollup(region, store),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
months <- tibble(month = c(2L, 9L, 10L), revenue = c(100, 200, 300))

months |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(month),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
months |>
  mutate(month = factor(month)) |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(month),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
months |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(month),
    .margin_label = NULL,
    .sort = "last"
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(region, store),
    .sort = "first"
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    rb = grouping_bit(region),
    sb = grouping_bit(store),
    .grouping = rollup(region, store)
  ) |>
  arrange(desc(rb), is.na(region), region, sb, is.na(store), store) |>
  select(-rb, -sb)


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    yb = grouping_bit(year),
    rb = grouping_bit(region),
    .grouping = rollup(year, region)
  ) |>
  arrange(yb, is.na(year), desc(year), rb, is.na(region), region) |>
  select(-yb, -rb)






## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    rb = grouping_bit(region),
    sb = grouping_bit(store),
    .grouping = rollup(region, store)
  ) |>
  mutate(
    .by = c(rb, region),
    region_revenue = max(ifelse(sb == 1, revenue, NA), na.rm = TRUE)
  ) |>
  arrange(rb, desc(region_revenue), region, sb, desc(revenue), store) |>
  select(region, store, revenue)


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    rb = grouping_bit(region),
    sb = grouping_bit(store),
    .by = year,
    .grouping = rollup(region, store)
  ) |>
  mutate(
    .by = c(year, rb, region),
    region_revenue = max(ifelse(sb == 1, revenue, NA), na.rm = TRUE)
  ) |>
  arrange(year, rb, desc(region_revenue), region, sb, desc(revenue), store) |>
  select(year, region, store, revenue)










## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    rb = grouping_bit(region),
    sb = grouping_bit(store),
    .grouping = rollup(region, store),
    .sort = "last"
  ) |>
  mutate(
    .by = c(rb, region),
    store_rank = min_rank(desc(ifelse(sb == 0L, revenue, NA)))
  ) |>
  filter(sb == 1L | store_rank <= 2L) |>
  select(region, store, revenue, store_rank)


## -----------------------------------------------------------------------------
orders <- tibble(
  date = as.Date(c(
    "2025-01-15", "2025-02-03", "2025-11-20",
    "2026-01-08", "2026-04-30", "2026-05-12"
  )),
  revenue = c(120, 80, 200, 150, 90, 60)
)

orders |>
  mutate(
    year = as.integer(format(date, "%Y")),
    quarter = quarters(date),
    month = factor(
      month.abb[as.integer(format(date, "%m"))],
      levels = month.abb
    )
  ) |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(year, quarter, month),
    .sort = "last"
  )














## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    share_of_year = share_of_total(revenue),
    .by = year,
    .grouping = rollup(region),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    share_overall = share_of_total(revenue),
    .grouping = rollup(year, region),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    share_of_region = share_of_total(revenue),
    .by = region,
    .grouping = rollup(store, channel),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
store_totals <- retail_sales |>
  summarize_with_margins(
    store_revenue = sum(revenue),
    region_absent = grouping_bit(region),
    store_absent = grouping_bit(store),
    product_absent = grouping_bit(product),
    channel_absent = grouping_bit(channel),
    .grouping = rollup(region, store, product, channel)
  ) |>
  filter(
    region_absent == 0L,
    store_absent == 0L,
    product_absent == 1L,
    channel_absent == 1L
  ) |>
  select(region, region_absent, store, store_absent, store_revenue)

store_totals


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    region_absent = grouping_bit(region),
    store_absent = grouping_bit(store),
    .grouping = rollup(region, store, product, channel),
    .sort = "last"
  ) |>
  left_join(
    store_totals,
    by = c("region", "region_absent", "store", "store_absent"),
    na_matches = "na"
  ) |>
  mutate(share_of_store = revenue / store_revenue) |>
  select(region, store, product, channel, revenue, share_of_store)


## -----------------------------------------------------------------------------
label_free_totals <- retail_sales |>
  summarize_with_margins(
    store_revenue = sum(revenue),
    region_absent = grouping_bit(region),
    store_absent = grouping_bit(store),
    product_absent = grouping_bit(product),
    channel_absent = grouping_bit(channel),
    .grouping = rollup(region, store, product, channel),
    .margin_label = NULL
  ) |>
  filter(
    region_absent == 0L,
    store_absent == 0L,
    product_absent == 1L,
    channel_absent == 1L
  ) |>
  select(region, store, store_revenue)

retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(region, store, product, channel),
    .margin_label = NULL,
    .sort = "last"
  ) |>
  left_join(label_free_totals, by = c("region", "store"), na_matches = "na") |>
  mutate(share_of_store = revenue / store_revenue) |>
  filter(region == "East", is.na(store)) |>
  select(region, store, product, channel, revenue, share_of_store)








## -----------------------------------------------------------------------------
inspect_grouping(
  .data = retail_sales,
  .grouping = cube(region, channel)
) |>
  select(grouping_bits, grouping_id)


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    absence = grouping_id(region, channel),
    .grouping = cube(region, channel),
    .sort = "last"
  ) |>
  filter(absence == 1L)


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    absence = grouping_id(),
    .grouping = cube(region, channel),
    .sort = "last"
  ) |>
  filter(absence == 1L)




## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    absence = grouping_id(),
    .grouping = cube(region, channel),
    .sort = "last"
  ) |>
  filter(absence > 0L)


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    rb = grouping_bit(region),
    pb = grouping_bit(product),
    cb = grouping_bit(channel),
    .grouping = cube(region, product, channel),
    .sort = "last"
  ) |>
  filter(rb + pb + cb == 1L) |>
  select(-rb, -pb, -cb)


## -----------------------------------------------------------------------------
two_way_sets <- retail_sales |>
  inspect_grouping(
    .grouping = cube(region, product, channel),
    .format = "list"
  ) |>
  filter(lengths(omitted) == 1L) |>
  pull(set_id)

retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = cube(region, product, channel),
    .id = "set",
    .sort = "last"
  ) |>
  filter(set %in% two_way_sets)


## -----------------------------------------------------------------------------
sales_levels <- retail_sales |>
  inspect_grouping(
    .by = year,
    .grouping = rollup(region, store)
  ) |>
  mutate(
    level = case_when(
      omitted == "()" ~ "Store detail",
      omitted == "(store)" ~ "Region subtotal",
      .default = "All regions"
    )
  ) |>
  select(set_id, level)

sales_levels


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .by = year,
    .grouping = rollup(region, store),
    .id = "set",
    .sort = "last"
  ) |>
  left_join(sales_levels, by = c(set = "set_id"))


## -----------------------------------------------------------------------------
postgres_sales <- dbplyr::tbl_lazy(
  retail_sales,
  con = dbplyr::simulate_postgres()
)

postgres_report <- postgres_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    .by = year,
    .grouping = rollup(region, store),
    .id = "set",
    .sort = "last"
  )




## -----------------------------------------------------------------------------
postgres_report |>
  left_join(sales_levels, by = c(set = "set_id"), copy = "inline")




## -----------------------------------------------------------------------------
list_levels <- inspect_grouping(
  .data = postgres_sales,
  .by = year,
  .grouping = rollup(region, store),
  .format = "list"
)










## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    avg_sale = mean(revenue),
    median_units = median(units),
    channels = n_distinct(channel),
    .grouping = rollup(region, store),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
retail_sales |>
  mutate(price = revenue / units) |>
  summarize_with_margins(
    mean_price = mean(price),
    avg_price = sum(price * units) / sum(units),
    .grouping = rollup(region),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    above_mean_share =
      sum(revenue[revenue > mean(revenue, na.rm = TRUE)], na.rm = TRUE) /
      sum(revenue, na.rm = TRUE),
    .by = year,
    .grouping = rollup(region, store),
    .sort = "last"
  )










## -----------------------------------------------------------------------------
retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  expand_with_margins(
    .grouping = rollup(region, store),
    .id = "set",
    .sort = "last"
  ) |>
  select(set, region, store, units)


## -----------------------------------------------------------------------------
direct <- retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .by = year,
    .grouping = rollup(region, store),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
report_by_name <- function(data, dims, by, measure) {
  data |>
    summarize_with_margins(
      revenue = sum(.data[[measure]]),
      .by = all_of(by),
      .grouping = rollup(all_of(dims)),
      .sort = "last"
    )
}

report_by_name(retail_sales, c("region", "store"), "year", "revenue") |>
  identical(direct)


## -----------------------------------------------------------------------------
report_by_dots <- function(data, ...) {
  data |>
    summarize_with_margins(
      revenue = sum(.data$revenue),
      .by = "year",
      .grouping = rollup(...),
      .sort = "last"
    )
}

report_by_dots(retail_sales, region, store) |>
  identical(direct)
report_by_dots(retail_sales, "region", "store") |>
  identical(direct)


## -----------------------------------------------------------------------------
report_embraced <- function(data, outer, inner, by, measure) {
  data |>
    summarize_with_margins(
      {{ measure }} := sum({{ measure }}),
      share = share_of_parent({{ measure }}),
      inner_total = grouping_bit({{ inner }}),
      .by = {{ by }},
      .grouping = rollup({{ outer }}, {{ inner }}),
      .sort = "last"
    )
}

retail_sales |>
  filter(year == 2026L) |>
  report_embraced(region, store, year, revenue)


## -----------------------------------------------------------------------------
report_by_spec <- function(data, spec) {
  data |>
    summarize_with_margins(
      revenue = sum(.data$revenue),
      .by = "year",
      .grouping = spec,
      .sort = "last"
    )
}

store_hierarchy <- rollup(region, store)
report_by_spec(retail_sales, store_hierarchy) |>
  identical(direct)

