# PROJECT:  fast-facts-2.0
# PURPOSE:  data processing for dashboard pages
# AUTHOR:   A.Chafetz | CMS
# REF ID:   4b4e2514
# LICENSE:  MIT
# DATE:     2026-03-20
# UPDATED:  2026-12-11

# DEPENDENCIES ------------------------------------------------------------

library(tidyverse)
library(readxl)
library(janitor, warn.conflicts = FALSE)
library(scales, warn.conflicts = FALSE)
library(arrow, warn.conflicts = FALSE)

#add colors

source("Scripts/98_color_system.R")
source("Scripts/99_functions.R")

# GLOBAL VARIABLES --------------------------------------------------------

#data output directory
dir_out <- "Dataout"

#path to main FF data file
path <-
  list.files(
    dir_out,
    "CMSFastFactsPlus_SD_\\d{4}-\\d{2}\\.parquet",
    full.names = TRUE
  ) |>
  max()

# IMPORT DATA ------------------------------------------------------------

#read in Fast Facts structured dataset
df_ff <- read_parquet(path)


# MEDICAID BAN -----------------------------------------------------------

#extract enrollment numbers for BAN
df_medicaid_enrollment <- df_ff |>
  filter(
    topic == "Enrollment",
    category == "Medicaid & CHIP",
    sub_category == "Total",
    is_latest == TRUE
  ) |>
  mutate(
    name = "medicaid_enrollment",
    value_fmt = label_number(1, scale_cut = cut_short_scale())(value)
  ) |>
  unite(period, c(period_type, data_year), sep = " ") |>
  select(name, period, value, value_fmt, is_latest, source_origin)

#extract expenditures for BAN
df_medicaid_exp <- df_ff |>
  filter(
    topic == "Expenditures",
    category == "Payments (by Selected Type of Service)",
    is_latest == TRUE
  ) |>
  unite(period, c(period_type, data_year), sep = " ") |>
  mutate(name = "medicaid_payments") |>
  count(name, period, is_latest, source_origin, wt = value, name = "value") |>
  mutate(
    value_fmt = label_number(1, prefix = "$", scale_cut = cut_short_scale())(
      value
    )
  )

#combine BAN
df_medicaid_bans <- df_medicaid_enrollment |>
  bind_rows(df_medicaid_exp)

#extract values for BAN
medicaid_bans <- df_medicaid_bans |>
  select(name, value_fmt) |>
  deframe()

#extracts years for BAN
medicaid_bans_years <- df_medicaid_bans |>
  select(name, period) |>
  deframe()


# MEDICAID TRENDS --------------------------------------------------------

#medicaid total trend (line/area chart)
df_medicaid_trend <- df_ff |>
  filter(
    topic == "Enrollment",
    category == "Medicaid & CHIP",
    sub_category == "Total",
  ) |>
  select(
    category,
    metric,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    is_latest,
    source_origin
  ) |>
  mutate(fill_color = ff_colors$base[["teal"]]) |>
  group_by(category, sub_category) |>
  mutate(
    val_pt = case_when(
      data_year %in% range(data_year) ~ value
    ),
    lab_val = case_when(
      data_year %in% range(data_year) ~ label_number(
        1,
        scale_cut = cut_short_scale()
      )(value)
    )
  ) |>
  ungroup()

#pull diaggregate trends & format labels/colors
df_medicaid_disagg_trend <- df_ff |>
  filter(
    category == "Medicaid & CHIP",
    sub_category %in%
      c("Children", "Medicaid Expansion Adults", "Dual Eligible"),
    data_year >= 2017
  ) |>
  select(
    category,
    metric,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    is_latest,
    source_origin
  ) |>
  mutate(
    fill_color = recode_values(
      sub_category,
      "Children" ~ ff_colors$base[["plum"]],
      "Dual Eligible" ~ ff_colors$scales$teal[["700"]],
      "Medicaid Expansion Adults" ~ ff_colors$scales$teal[["900"]],
      "Aged" ~ ff_colors$scales$cobolt[["900"]],
      "Disabled" ~ ff_colors$scales$cobolt[["200"]],
      default = ff_colors$scales$charcoal[['200']]
    ),
    data_year = as.integer(data_year)
  ) |>
  group_by(category, sub_category) |>
  mutate(
    val_pt = case_when(
      data_year == min(data_year) | data_year == max(data_year) ~ value
    ),
    lab_val = case_when(
      data_year %in% c(min(data_year), max(data_year)) ~ label_number(
        1,
        scale_cut = cut_short_scale()
      )(value)
    )
  ) |>
  ungroup()


# MEDICAID EXPENDITURES --------------------------------------------------

#Medicaid & CHIP expenditures by bucket (bar chart)
df_medicaid_exp_sub <- df_ff |>
  filter(
    topic == "Expenditures",
    category == "Payments (by Selected Type of Service)",
    is_latest
  ) |>
  select(
    metric,
    category,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    is_latest,
    source_origin
  ) |>
  mutate(
    sub_category = str_replace(sub_category, "Laboratory", "Lab"),
    sub_category = str_replace(sub_category, "and", "&"),
    value_fmt = label_number(1, prefix = "$", scale_cut = cut_short_scale())(
      value
    ),
    share = value / sum(value),
    share_fmt = label_percent(accuracy = 1)(share)
  )


# BUNDLE -----------------------------------------------------------------

#gather sources for footnote
v_medicaid_sources <-
  list(
    df_medicaid_bans,
    df_medicaid_trend,
    df_medicaid_disagg_trend,
    df_medicaid_exp_sub
  ) %>%
  map(
    ~ .x |>
      # filter(is_latest) |>
      select(source_origin)
  ) %>%
  list_rbind() |>
  add_row(source_origin = "CMS/Office of Enterprise Data & Analytics") |>
  mutate(
    source_origin = ifelse(
      source_origin %in%
        c(
          "Quarterly Enrollment Snapshots",
          "Medicaid and CHIP Performance Indicators"
        ),
      "medicaid.gov",
      source_origin
    )
  ) |>
  distinct(source_origin) %>%
  separate_longer_delim(source_origin, ", ") |>
  mutate(
    source_origin = source_origin |>
      str_remove("Office of Enterprise Data & Analytics/") |>
      str_remove("\\.$") |>
      str_remove(" \\(MBES\\) Enrollment") |>
      str_replace("CMS ", "CMS/")
  ) |>
  filter_out(
    source_origin %in%
      c(
        "Centers for Medicare & Medicaid Services",
        "Office of Enterprise Data and Analytics"
      )
  ) |>
  arrange(source_origin) |>
  pull(source_origin) |>
  paste0(collapse = ", ")

v_medicaid_footnote <- str_glue(
  "CMS Fast Facts {format(max(df_ff$release_date, na.rm = TRUE), '%B %Y')} Release ",
  "&bull; Data sources: {v_medicaid_sources}"
)


# EXPORT -----------------------------------------------------------------

#bundle tab data points/frames
medicaid <- list(
  bans = medicaid_bans,
  years = medicaid_bans_years,
  df_medicaid_bans = df_medicaid_bans,
  df_medicaid_exp_sub = df_medicaid_exp_sub,
  df_medicaid_trend = df_medicaid_trend,
  df_medicaid_disagg_trend = df_medicaid_disagg_trend,
  footnote = v_medicaid_footnote
)

# export
write_rds(medicaid, "Dataout/medicaid.rds")
