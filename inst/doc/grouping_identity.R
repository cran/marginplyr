## ----setup--------------------------------------------------------------------
#| message: false

library(marginplyr)
library(dplyr)


## -----------------------------------------------------------------------------
#| include: false

# Base R translates its own diagnostics, and a rejected call shows them, so
# the page carries English whatever locale it is rendered in.
Sys.setenv(LANGUAGE = "en")


## -----------------------------------------------------------------------------
retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    revenue = sum(revenue),
    absence = grouping_id(region),
    .grouping = grouping_sets(region, region),
    .duplicates = "keep",
    .id = "occurrence"
  )


## -----------------------------------------------------------------------------
rollup_plan <- inspect_grouping(
  .data = retail_sales,
  .grouping = rollup(region, store)
)

rollup_plan


## -----------------------------------------------------------------------------
rollup_result <- retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    revenue = sum(revenue),
    region_bit = grouping_bit(region),
    store_bit = grouping_bit(store),
    absence = grouping_id(region, store),
    .grouping = rollup(region, store),
    .id = "occurrence"
  )

rollup_result |>
  distinct(occurrence, region_bit, store_bit, absence) |>
  arrange(occurrence)


## -----------------------------------------------------------------------------
cube_plan <- inspect_grouping(
  .data = retail_sales,
  .grouping = cube(region, store)
)

cube_plan


## -----------------------------------------------------------------------------
rollup_result |>
  arrange(occurrence, region, store)


## -----------------------------------------------------------------------------
rollup_plan |>
  filter(grouping_id != 0L) |>
  select(set_id, omitted, grouping_id)


## -----------------------------------------------------------------------------
labeled_result <- retail_sales |>
  filter(year == 2026L, month == "Jan") |>
  summarize_with_margins(
    revenue = sum(revenue),
    absence = grouping_id(region, store),
    .grouping = rollup(region, store),
    .margin_label = c(
      region = "All regions",
      store = "All stores"
    ),
    .id = "occurrence"
  )

labeled_result |>
  arrange(occurrence, region, store)


## -----------------------------------------------------------------------------
status <- structure(
  c(1L, 2L, NA_integer_),
  levels = c("kept", NA_character_),
  class = "factor"
)

levels(status)
is.na(status)


## -----------------------------------------------------------------------------
factor_result <- data.frame(status, value = 1:3) |>
  summarize_with_margins(
    records = dplyr::n(),
    status_is_margin = grouping_bit(status),
    .grouping = rollup(status),
    .margin_label = NULL
  )

levels(factor_result$status)
is.na(factor_result$status)
factor_result |>
  arrange(status_is_margin, status)


## -----------------------------------------------------------------------------
parent_result <- data.frame(
  region = c("East", "East"),
  store = c("A", NA_character_),
  revenue = c(80, 20)
) |>
  summarize_with_margins(
    revenue = sum(revenue),
    revenue_share = share_of_parent(revenue),
    revenue_of_total = share_of_total(revenue),
    absence = grouping_id(region, store),
    .grouping = rollup(region, store),
    .margin_label = NULL
  )

parent_result |>
  arrange(absence, region, store)

