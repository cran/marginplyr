## -----------------------------------------------------------------------------
#| eval: false

# install.packages("pak")
# pak::pkg_install("sayuks/marginplyr")


## ----setup--------------------------------------------------------------------
#| message: false

library(marginplyr)
library(dplyr)


## -----------------------------------------------------------------------------
#| include: false

# Base R translates its own diagnostics, and a rejected call shows them, so
# the page carries English whatever locale it is rendered in.
Sys.setenv(LANGUAGE = "en")

# `marginplyr_suggest_available()` answers whether an optional package is
# installed at the version marginplyr asks for.
source(system.file("suggests", "guard.R", package = "marginplyr"))

has_dtplyr <- marginplyr_suggest_available("dtplyr")
has_tabsets <- marginplyr_suggest_available("quartabs")


## -----------------------------------------------------------------------------
retail_sales


## -----------------------------------------------------------------------------
january_sales <- retail_sales |>
  filter(year == 2026L, month == "Jan")

manual_report <- bind_rows(
  january_sales |>
    summarize(revenue = sum(revenue), .by = c(region, store)),
  january_sales |>
    summarize(revenue = sum(revenue), .by = region) |>
    mutate(store = "Total") |>
    select(region, store, revenue),
  january_sales |>
    summarize(revenue = sum(revenue)) |>
    mutate(region = "Total", store = "Total") |>
    select(region, store, revenue)
)

manual_report


## -----------------------------------------------------------------------------
january_report <- january_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(region, store)
  )

january_report


## -----------------------------------------------------------------------------
inspect_grouping(
  january_sales,
  .grouping = rollup(region, store)
) |>
  select(set_id, included)


## -----------------------------------------------------------------------------
january_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(region, store),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
monthly_report <- retail_sales |>
  summarize_with_margins(
    units = sum(units),
    revenue = sum(revenue),
    .by = c(year, month),
    .grouping = rollup(region, store)
  )

monthly_report |>
  filter(year == 2026L, month == "Jan")


## -----------------------------------------------------------------------------
all_levels <- retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(year, month, region, store)
  )

all_levels |>
  filter(month == "Total")


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = grouping_sets(
      grouping_set(year, month),
      grouping_set(region, product),
      grouping_set()
    )
  )


## -----------------------------------------------------------------------------
retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = cube(product, channel)
  )


## -----------------------------------------------------------------------------
independent_totals <- retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = grouping_sets(
      rollup(year, month),
      rollup(region, store)
    ),
    .duplicates = "drop"
  )

independent_totals




## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = grouping_sets(
      rollup(year, month),
      rollup(region, store)
    ),
    .duplicates = "keep",
    .id = "occurrence",
    .sort = "last"
  )


## -----------------------------------------------------------------------------
inspect_grouping(
  retail_sales,
  .grouping = grouping_spec(
    rollup(year, month),
    rollup(region, store)
  )
) |>
  select(set_id, included)


## -----------------------------------------------------------------------------
inspect_grouping(
  retail_sales,
  .grouping = cube(
    grouping_set(region, store),
    all_of(c("product", "channel"))
  )
) |>
  select(set_id, included)


## -----------------------------------------------------------------------------
retail_sales |>
  mutate(period = paste(year, month, sep = "-")) |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(period, region)
  )


## -----------------------------------------------------------------------------
retail_sales |>
  filter(
    year == 2026L,
    month == "Jan",
    region == "East"
  ) |>
  summarize_with_margins(
    revenue = sum(revenue),
    store_is_total = grouping_bit(store),
    level = grouping_id(region, store),
    .grouping = rollup(region, store)
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(year),
    .margin_label = "All years"
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    .grouping = rollup(region, store),
    .margin_label = c(
      region = "All regions",
      store = "All stores"
    )
  )


## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    revenue = sum(revenue),
    year_is_total = grouping_bit(year),
    .grouping = rollup(year),
    .margin_label = NULL
  ) |>
  # A tibble prints each column's type: `year` is still <int>.
  as_tibble()


## -----------------------------------------------------------------------------
parent_report <- retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    revenue = sum(revenue),
    revenue_share = share_of_parent(revenue),
    .grouping = rollup(region, store),
    .sort = "last"
  )

parent_report


## -----------------------------------------------------------------------------
retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    across(c(units, revenue), sum),
    across(
      c(units, revenue),
      share_of_parent,
      .names = "{.col}_share"
    ),
    .grouping = rollup(region, store),
    .sort = "last"
  )


## -----------------------------------------------------------------------------
parent_report |>
  mutate(revenue_percent = 100 * revenue_share)


## -----------------------------------------------------------------------------
retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    revenue = sum(revenue),
    revenue_share = share_of_parent(revenue),
    revenue_of_total = share_of_total(revenue),
    .grouping = rollup(region, store),
    .sort = "last"
  )




## -----------------------------------------------------------------------------
retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    revenue = sum(revenue),
    revenue_of_total = share_of_total(revenue),
    .grouping = cube(region, store),
    .sort = "last"
  )




## -----------------------------------------------------------------------------
postgres_sales <- dbplyr::tbl_lazy(
  retail_sales,
  con = dbplyr::simulate_postgres()
)

postgres_sales |>
  summarize_with_margins(
    revenue = sum(revenue, na.rm = TRUE),
    .grouping = rollup(region, store)
  ) |>
  show_query()


## -----------------------------------------------------------------------------
january_sales <- retail_sales |>
  filter(year == 2026L, month == "Jan")

expanded <- january_sales |>
  expand_with_margins(
    .grouping = rollup(region, store)
  )

expanded |>
  count(region, store, name = "records")


## -----------------------------------------------------------------------------
nested_sections <- january_sales |>
  nest_with_margins(
    .grouping = rollup(region, store)
  )

nested_sections |>
  head()

# Inspect the source rows behind the first visible group.
nested_sections$data[[1]]


## -----------------------------------------------------------------------------
nested_with_keys <- january_sales |>
  nest_with_margins(
    .grouping = rollup(region, store),
    .keep = TRUE
  )

company_total <- nested_with_keys |>
  filter(region == "Total", store == "Total")

company_total$data[[1]] |>
  distinct(region, store)




## -----------------------------------------------------------------------------
nested_by <- january_sales |>
  nest_by_with_margins(
    .grouping = rollup(region, store)
  )

nested_by |>
  mutate(
    records = nrow(data),
    units = sum(data$units),
    revenue = sum(data$revenue)
  )

nested_by$data[[1]]








## -----------------------------------------------------------------------------
grouped_monthly_report <- retail_sales |>
  group_by(year, month) |>
  summarize_with_margins(
    units = sum(units),
    revenue = sum(revenue),
    .grouping = rollup(region, store)
  )

grouped_monthly_report |>
  filter(year == 2026L, month == "Jan")

group_vars(grouped_monthly_report)




## -----------------------------------------------------------------------------
rowwise_report <- retail_sales |>
  rowwise(year) |>
  ungroup() |>
  summarize_with_margins(
    revenue = sum(revenue),
    .by = year,
    .grouping = rollup(region, store)
  )

rowwise_report




## -----------------------------------------------------------------------------
retail_sales |>
  summarize_with_margins(
    total = sum(revenue),
    selected = toString(names(pick(everything()))),
    .by = year,
    .grouping = rollup(region, store)
  ) |>
  distinct(selected)


## -----------------------------------------------------------------------------
data.frame(region = c("East", "West"), value = c(1, 2)) |>
  summarize_with_margins(
    total = sum(value),
    across(total, ~ .x * 2, .names = "double_{.col}"),
    .grouping = rollup(region)
  )

