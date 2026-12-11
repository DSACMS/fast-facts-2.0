# PROJECT:  fast-facts-2.0
# PURPOSE:  data processing for Health Spending tab
# AUTHOR:   A.Chafetz | CMS
# REF ID:   4b4e2514
# LICENSE:  MIT
# DATE:     2026-03-20
# UPDATED:  2026-12-08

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


# NATIONAL HEALTH EXPENDITURES -------------------------------------------

#extract NHE total (BAN)
nhe_total <- df_ff |>
  filter(
    is_latest == TRUE,
    category == "National Health Expenditures",
    sub_category == "Total"
  ) |>
  mutate(
    value_fmt = label_number(.1, prefix = "$", scale_cut = cut_short_scale())(
      value
    )
  ) |>
  pull()

#extract NHE share of GDP
df_nhe_gdp_share <- df_ff |>
  filter(
    is_latest == TRUE,
    category == "National Health Expenditures",
    sub_category == "% of GDP"
  ) |>
  mutate(
    value_fmt = label_percent(1)(value),
    fill_color = ff_colors$base[["green"]]
  ) |>
  select(
    category,
    sub_category,
    period_type,
    data_year,
    value,
    source,
    source_origin,
    release_date,
    value_fmt,
    fill_color
  )

#build inverse of NHE GDP share for tile plot
df_nhe_gdp_share <- df_nhe_gdp_share |>
  bind_rows(
    df_nhe_gdp_share |>
      mutate(
        category = "Other",
        value = 1 - value,
        value_fmt = label_percent(1)(value),
        fill_color = ff_colors$scales$warmgray[["100"]]
      )
  )

#extract NHE per capita (trend plot)
df_nhe_pc <- df_ff |>
  filter(
    category == "National Health Expenditures",
    sub_category == "Per Capita"
  ) |>
  mutate(
    value_fmt = label_comma(1, prefix = "$")(value),
    value_fmt = label_number(.1, prefix = "$", scale_cut = cut_short_scale())(
      value
    ),
    fill_color = ff_colors$base[["green"]],
    val_pt = case_when(data_year %in% range(data_year) ~ value),
    lab_val = case_when(data_year %in% range(data_year) ~ value_fmt),
  ) |>
  select(
    category,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    fill_color,
    val_pt,
    lab_val
  )

#other NHE subcategories
df_nhe_sources <- df_ff |>
  filter(
    is_latest == TRUE,
    category == "National Health Expenditures",
    sub_category != "Total",
    metric == "expenditures"
  )

#format for plotting
df_nhe_sources <- df_nhe_sources |>
  mutate(
    sub_category = recode_values(
      sub_category,
      "National Health Insurance Expenditures" ~ "National Health\nInsurance Expenditures",
      "Other Third Party Payers and Programs" ~ "Other Third-Party\nPayers and Programs",
      "Government Public Health Activities" ~ "Government Public\nHealth Activities",
      default = sub_category
    ),
    value_fmt = fmt_dynamic(value),
    fill_color = case_when(
      # sub_category == "National Health\nInsurance Expenditures" ~ "#6E6E6E",
      TRUE ~ ff_colors$base[["green"]]
    )
  )

#include share for tool tip
df_nhe_sources <- df_nhe_sources |>
  group_by(category) |>
  mutate(
    share = value / sum(value),
    share_fmt = label_percent(1)(share)
  ) |>
  ungroup() |>
  select(
    category,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    share,
    value_fmt,
    share_fmt,
    fill_color
  )


# NATIONAL HEALTH INSURANCE EXPENDITURES  --------------------------------

#extract health insurance total (BAN)
health_insurance <- df_ff |>
  filter(
    is_latest == TRUE,
    category == "Health Insurance",
  ) |>
  count(wt = value) |>
  mutate(
    value_fmt = label_number(.1, prefix = "$", scale_cut = cut_short_scale())(n)
  ) |>
  pull()

#create a dataframe of health spending by type (bar chart)
df_insurance <- df_ff |>
  filter(
    is_latest == TRUE,
    category == "Health Insurance",
  ) |>
  select(
    category,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value
  ) |>
  mutate(
    value_fmt = fmt_dynamic(value),
    share = value / sum(value),
    share_fmt = label_percent(1)(share),
    fill_color = case_when(
      str_detect(sub_category, "Medicare") ~ ff_colors$base[["azure"]],
      str_detect(sub_category, "Medicaid") ~ ff_colors$base[["teal"]],
      str_detect(sub_category, "CHIP") ~ ff_colors$base[["plum"]],
      TRUE ~ ff_colors$scales$warmgray[["500"]]
    )
  )


# FEDERAL SPENDING -------------------------------------------------------

#extract fed spending (BAN)
fed_spend <- df_ff |>
  filter(
    is_latest == TRUE,
    category == "Federal Program Spending"
  ) |>
  count(wt = value) |>
  mutate(
    value_fmt = label_number(.1, prefix = "$", scale_cut = cut_short_scale())(n)
  ) |>
  pull()

# fed spend and share by category (bar chart)
df_spend <- df_ff |>
  filter(
    topic == "Financial",
    is_latest == TRUE,
  ) |>
  group_by(category) |>
  mutate(
    share = value / sum(value),
    category = ifelse(
      category == "Fraud",
      "Health Care Fraud & Abuse Control",
      category
    ),
    category = str_glue("{category} ({fmt_dynamic(sum(value))})")
  ) |>
  ungroup() |>
  mutate(
    category = fct_reorder(category, value, sum),
    sub_category = ifelse(
      str_detect(category, "Fraud"),
      "Total Funding",
      sub_category
    ),
    value_fmt = fmt_billions(value),
    share = ifelse(category == "Health Care Fraud & Abuse Control", NA, share),
    share_fmt = label_percent(1)(share),
    fill_color = recode_values(
      sub_category,
      "Medicare Benefits" ~ ff_colors$base[["azure"]],
      "Total Medicaid" ~ ff_colors$base[["teal"]],
      "CHIP" ~ ff_colors$base[["plum"]],
      "Other Spending" ~ ff_colors$scales$charcoal[["200"]],
      default = "#015390"
    ),
    sub_category = ifelse(
      str_detect(category, "Federal Program"),
      str_glue("{sub_category} ({share_fmt})"),
      sub_category
    ),
    sub_category = fct_reorder(sub_category, value, sum)
  ) |>
  select(
    category,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    share,
    value_fmt,
    share_fmt,
    fill_color
  )


# BUNDLING ---------------------------------------------------------------

#store values for tab's BAN
bans_nhe <- c(
  nhe_total = nhe_total,
  health_insurance = health_insurance,
  fed_spend = fed_spend
)

#combine reporting years
years <- c(
  nhe_yr = df_ff |>
    filter(
      is_latest == TRUE,
      category == "National Health Expenditures"
    ) |>
    distinct(period_type, data_year) |>
    unite(period, c(period_type, data_year), sep = " ") |>
    pull(),
  fed_spend_yr = df_ff |>
    filter(
      is_latest == TRUE,
      topic == "Financial"
    ) |>
    distinct(period_type, data_year) |>
    unite(period, c(period_type, data_year), sep = " ") |>
    pull()
)

#gather sources for footnote
v_health_spending_sources <- df_ff |>
  filter(
    is_latest == TRUE,
    category %in%
      c(
        "National Health Expenditures",
        "Health Insurance",
        "Federal Program Spending"
        # "FTE Employment"
      ),
    is_latest == TRUE
  ) |>
  distinct(source_origin) |>
  pull() |>
  sort() |>
  paste0(collapse = ", ")

#build source footnote
v_health_spending_footnote <- str_glue(
  "CMS Fast Facts {format(max(df_ff$release_date, na.rm = TRUE), '%B %Y')} Release ",
  "&bull; Data sources: {v_health_spending_sources}"
)


# EXPORT -----------------------------------------------------------------

#bundle tab datapoints/frames
health_spending <- list(
  bans = bans_nhe,
  years = years,
  df_nhe_gdp_share = df_nhe_gdp_share,
  df_nhe_pc = df_nhe_pc,
  df_nhe_sources = df_nhe_sources,
  df_insurance = df_insurance,
  df_spend = df_spend,
  footnote = v_health_spending_footnote
)

# export
write_rds(health_spending, "Dataout/health_spending.rds")
