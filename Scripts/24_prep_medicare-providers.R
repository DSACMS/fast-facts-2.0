# PROJECT:  fast-facts-2.0
# PURPOSE:  data processing for dashboard pages
# AUTHOR:   A.Chafetz | CMS
# REF ID:   4b4e2514
# LICENSE:  MIT
# DATE:     2026-03-20
# UPDATED:  2026-12-09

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


# PROVIDER BAN -----------------------------------------------------------

#extract provider group total (BAN)
ban_providers <- df_ff |>
  filter(
    topic == "Providers",
    str_detect(category, "Total"),
    is_latest == TRUE
  ) |>
  unite(period, c(period_type, data_year), sep = " ") |>
  mutate(
    value = ifelse(
      value > 1e6,
      label_number(.1, scale_cut = cut_short_scale())(value),
      label_number(1, scale_cut = cut_short_scale())(value)
    )
  ) |>
  select(provider_type, period, value)

#extracts years for BAN
ban_providers_years <- ban_providers |>
  select(provider_type, period) |>
  deframe()

#extract values for BAN
ban_providers <- ban_providers |>
  select(provider_type, value) |>
  deframe()

# PROVIDER DISAGG GROUPS -------------------------------------------------

#tally provider type counts/shares within each provider group
df_provider <- df_ff |>
  filter(
    topic == "Providers",
    str_detect(category, "Total", negate = TRUE),
    is_latest == TRUE,
  ) |>
  count(
    provider_type,
    category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    wt = value,
    name = "value"
  ) |>
  group_by(provider_type) |>
  mutate(share = value / sum(value)) |>
  ungroup() |>
  mutate(
    value_fmt = label_number(1, scale_cut = cut_short_scale())(value),
    share_fmt = label_percent(1)(share),
    fill_color = recode_values(
      provider_type,
      "Non-Institutional" ~ ff_colors$scales$cobolt[["700"]],
      "Institutional" ~ ff_colors$scales$cobolt[["300"]],
      "DMEPOS" ~ ff_colors$scales$cobolt[["500"]]
    ),
    fill_color = ifelse(
      category == "Hospitals",
      ff_colors$scales$plum[["500"]],
      fill_color
    ),
    category = category |>
      str_remove("Certified ") |>
      fct_reorder(value) |>
      fct_relevel("All Other Providers")
  )

#subset to instutional providers (bar chart)
df_provider_inst <- df_provider |>
  filter(provider_type == "Institutional")

#subset to non-instutional providers (bar chart)
df_provider_noninst <- df_provider |>
  filter(provider_type == "Non-Institutional")

#subset to DMEPOS providers (bar chart)
df_providers_dmepos <- df_provider |>
  filter(provider_type == "DMEPOS")

# HOSPITALS SUBSET -------------------------------------------------------

# subset hospitals institutional providers (bar chart)
df_hospital_subset <- df_ff |>
  filter(
    topic == "Providers",
    category == "Hospitals",
    is_latest == TRUE,
  ) |>
  select(
    category,
    sub_category,
    provider_type,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value
  ) |>
  mutate(
    share = value / sum(value),
    value_fmt = label_number(1, scale_cut = cut_short_scale())(value),
    share_fmt = label_percent(1)(share),
    fill_color = ff_colors$scales$plum[["500"]]
  )


# BUNDLE -----------------------------------------------------------------

#gather sources for footnote
v_providers_sources <- df_ff |>
  filter(
    topic %in% c("Providers"),
    is_latest == TRUE
  ) |>
  distinct(source_origin) |>
  pull() |>
  sort() |>
  paste0(collapse = ", ")

v_providers_footnote <- str_glue(
  "CMS Fast Facts {format(max(df_ff$release_date, na.rm = TRUE), '%B %Y')} Release ",
  "&bull; Data sources: {v_providers_sources}"
)


# EXPORT -----------------------------------------------------------------

#bundle tab data points/frames
providers <- list(
  bans = ban_providers,
  years = ban_providers_years,
  df_provider_inst = df_provider_inst,
  df_provider_noninst = df_provider_noninst,
  df_providers_dmepos = df_providers_dmepos,
  df_hospital_subset = df_hospital_subset,
  footnote = v_providers_footnote
)

# export
write_rds(providers, "Dataout/providers.rds")
