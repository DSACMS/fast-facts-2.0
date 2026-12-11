# PROJECT:  fast-facts-2.0
# PURPOSE:  data processing for Medicare Enrollment & Utilization tab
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


# MEDICARE BAN -----------------------------------------------------------

#extract enrollment numbers for BAN
df_medicare_enrollment <- df_ff |>
  filter(
    topic == "Enrollment",
    category %in% c("Parts A and/or B", "Part D"),
    sub_category == "Total",
    is_latest == TRUE
  ) |>
  unite(name, c(area, category), sep = " ") |>
  mutate(
    name = name |>
      str_replace("Parts A and/or B", "Total") |>
      str_replace_all(" ", "_") |>
      tolower() |>
      paste0("_enrollment"),
    value_fmt = label_number(1, scale_cut = cut_short_scale())(value)
  ) |>
  unite(period, c(period_type, data_year), sep = " ") |>
  select(name, period, value, value_fmt, is_latest, source_origin)

#extract utilization numbers for BAN
df_medicare_utilization <- df_ff |>
  filter(
    topic == "Utilization",
    category %in% c("Total (A and/or B)", "Part D"),
    sub_category == "Total",
    metric %in% c("persons_served", "payments"),
    is_latest == TRUE
  ) |>
  unite(name, c(area, category)) |>
  unite(period, c(period_type, data_year), sep = " ") |>
  select(name, metric, period, value, is_latest, source_origin) |>
  mutate(
    value_fmt = ifelse(
      metric == "payments",
      label_number(1, prefix = "$", scale_cut = cut_short_scale())(value),
      label_number(1, scale_cut = cut_short_scale())(value)
    )
  ) |>
  unite(name, c(name, metric)) |>
  mutate(
    name = name |>
      str_remove(" \\(A and/or B\\)") |>
      str_replace_all(" ", "_") |>
      str_remove("&_") |>
      tolower()
  )

#combine BAN together
df_medicare_bans <- df_medicare_enrollment |>
  bind_rows(df_medicare_utilization)

#extract values for BAN
medicare_bans <- df_medicare_bans |>
  select(name, value_fmt) |>
  deframe()

#extract years for BAN
medicare_bans_years <- df_medicare_bans |>
  select(name, period) |>
  deframe()


# MA + ORIG TREND --------------------------------------------------------

#filter for Orig v MA trend data
df_medicare_trend <- df_ff |>
  filter(
    topic == "Enrollment",
    sub_category %in%
      c("Original Medicare Enrollment", "MA & Other Health Plan Enrollment")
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
    is_latest,
    source_origin
  ) |>
  mutate(
    sub_category = sub_category |>
      str_extract("MA|Original Medicare") |>
      str_replace("MA", "Medicare Advantage"),
    value_fmt = label_number(.1, scale_cut = cut_short_scale())(value)
  )

#calculate MA v OM annual share
df_medicare_trend <- df_medicare_trend |>
  group_by(data_year) |>
  mutate(
    share = value / sum(value),
    share_fmt = label_percent(accuracy = 1)(share)
  ) |>
  ungroup()

#formatting adjustments for trend plot points and labels
df_medicare_trend <- df_medicare_trend |>
  mutate(
    end_pt = case_when(data_year %in% range(data_year) ~ value),
    end_labs = case_when(
      data_year %in% range(data_year) ~
        str_glue(
          "{value_fmt} ({share_fmt})"
        )
    ),
    lab_cat = case_when(data_year == 2016 ~ sub_category),
    lab_cat_pos = case_when(
      !is.na(lab_cat) & sub_category == "Original Medicare" ~ value + 5e6,
      !is.na(lab_cat) & sub_category == "Medicare Advantage" ~ value - 5e6
    ),
    fill_color = ifelse(
      sub_category == "Original Medicare",
      ff_colors$scales$cobolt[["300"]],
      ff_colors$scales$cobolt[["900"]]
    )
  )

#placement of variable labels on plot
df_medicare_trend <- df_medicare_trend |>
  group_by(data_year) |>
  mutate(
    lab_pos = ifelse(
      value == max(value, na.rm = TRUE),
      value + 3e6,
      value - 3e6
    )
  ) |>
  ungroup()

#restructure data for ribbon fill between groups' trend lines
df_medicare_ribbon <- df_medicare_trend |>
  select(data_year, sub_category, value) |>
  pivot_wider(names_from = sub_category, values_from = value) |>
  mutate(
    ymin = pmin(`Medicare Advantage`, `Original Medicare`),
    ymax = pmax(`Medicare Advantage`, `Original Medicare`)
  ) |>
  select(-c(`Medicare Advantage`, `Original Medicare`))

#identify full set of years covered (will limit on x axis)
plot_years <- unique(df_medicare_trend$data_year)

#clean up labeling for years in plot
trend_year_labels <- case_when(
  plot_years == min(plot_years) ~ as.character(plot_years),
  plot_years %% 2 == 0 ~ paste0("'", str_sub(plot_years, -2)),
  plot_years == max(plot_years) ~ paste0("'", str_sub(plot_years, -2)),
  TRUE ~ ""
)


# MEDICARE DISAGG TRENDS -------------------------------------------------

#diaggregate trends
df_medicare_disagg_trend <- df_ff |>
  filter(
    topic == "Enrollment",
    (area == "Medicare" & sub_category %in% c("Aged", "Disabled"))
  ) |>
  select(
    area,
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
    value_fmt = label_number(
      accuracy = .1,
      scale_cut = cut_short_scale()
    )(value),
    fill_color = recode_values(
      sub_category,
      "Children" ~ ff_colors$base[["plum"]],
      "Dual Eligible" ~ ff_colors$scales$teal[["200"]],
      "Medicaid Expansion Adults" ~ ff_colors$scales$teal[["900"]],
      "Aged" ~ ff_colors$scales$cobolt[["900"]],
      "Disabled" ~ ff_colors$scales$cobolt[["300"]],
      default = ff_colors$scales$charcoal[['200']]
    ),
    data_year = as.integer(data_year)
  ) |>
  group_by(area, sub_category) |>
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

#disagg share
df_medicare_disagg_trend <- df_medicare_disagg_trend |>
  group_by(data_year) |>
  mutate(
    share = value / sum(value),
    share_fmt = label_percent(accuracy = 1)(share)
  ) |>
  ungroup()

# MEDICARE UTILIZATION VS SPEND ------------------------------------------

#medicare utilization
df_medicare_util <- df_ff |>
  filter(
    topic == "Utilization",
    category != "Part D",
    sub_category != "Total",
    is_latest == TRUE
  )

#use deduplicated HHA values (instead of Part A and B shown in FF)
df_medicare_util <- df_medicare_util |>
  filter_out(
    category %in% c("Part A", "Part B"),
    sub_category == "Home Health Agency"
  )

#setup formatting for viz
df_medicare_util <- df_medicare_util |>
  mutate(
    category = ifelse(
      category == "Total (A and/or B)",
      "Total (A and B)",
      category
    ),
    lab_exp = case_when(
      metric == "payments" ~ label_number(
        1,
        prefix = "$",
        scale_cut = cut_short_scale()
      )(value)
    ),
    lab_ben = case_when(
      metric == "persons_served" ~ str_glue(
        "{sub_category} ",
        "{label_number(1, scale_cut =  cut_short_scale())(value)}"
      )
    ),
    lab_pos = ifelse(metric == "persons_served", -1, 1.5)
  )

#further formatting for viz
df_medicare_util <- df_medicare_util |>
  select(
    category,
    sub_category,
    metric,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    is_latest,
    source_origin
  ) |>
  pivot_wider(
    names_from = metric
  ) |>
  mutate(
    fill_shape = recode_values(
      category,
      "Part A" ~ 21L,
      "Part B" ~ 23L,
      default = 22L,
    )
  )

#pull HHA year to add to caption if needed
v_hha_yr <- df_medicare_util |>
  filter(sub_category == "Home Health Agency") |>
  unite("year", c(period_type, data_year), sep = " ") |>
  pull(year)

#add caption if HHA is a different year than Fast Facts
v_hha_caption <- ifelse(
  length(unique(df_medicare_util$data_year)) > 1,
  str_glue("Note: Values for Home Health Agency are for {v_hha_yr}"),
  NULL
)

# MEDICARE PART D --------------------------------------------------------

#part D
df_part_d <- df_ff |>
  filter(
    topic == "Utilization",
    category == "Part D"
  ) |>
  filter_out(
    sub_category == "Total",
    metric %in% c("payments") #"persons_served"
  )

df_part_d <- df_part_d |>
  mutate(
    sub_category = case_when(
      sub_category == "Total" & metric == "payments" ~ "Total Expenditures",
      metric == "persons_served" ~ "Utilizers", #previously "Utilizing Beneficiaries"
      metric == "rx_events" ~ "Prescription Drug Events",
      TRUE ~ sub_category
    ),
    group = ifelse(
      str_detect(sub_category, "Exp|Pay"),
      "Expenditures",
      "Utilization"
    ),
    end_point = case_when(data_year %in% range(data_year) ~ value),
    point_value_lab = case_when(
      data_year %in% range(data_year) & group == "Utilization" ~
        label_number(accuracy = .1, scale_cut = cut_short_scale())(value),
      data_year %in% range(data_year) & group == "Expenditures" ~
        label_number(
          prefix = "$",
          accuracy = .1,
          scale_cut = cut_short_scale()
        )(value)
    ),
    lab_offset = ifelse(data_year == max(data_year), -.2, 1.2)
  ) |>
  select(
    group,
    category,
    sub_category,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    end_point,
    point_value_lab,
    lab_offset,
    is_latest,
    source_origin
  )

#breakout part D for utilization (sparklines)
df_part_d_util <- df_part_d |>
  filter(group == "Utilization")

#breakout part D for exp (sparklines)
df_part_d_exp <- df_part_d |>
  filter(group == "Expenditures")


# BUNDLING ---------------------------------------------------------------

#gather sources for footnote
v_medicare_sources <-
  list(
    df_medicare_bans,
    df_medicare_trend,
    df_part_d,
    df_medicare_disagg_trend,
    df_medicare_util
  ) %>%
  map(
    ~ .x |>
      # filter(is_latest) |>
      select(source_origin)
  ) %>%
  list_rbind() |>
  distinct(source_origin) %>%
  separate_longer_delim(source_origin, ", ") |>
  mutate(
    source_origin = source_origin |>
      str_remove("Office of Enterprise Data & Analytics/") |>
      str_remove("\\.$") |>
      str_remove("^ ") |>
      str_replace("CMS ", "CMS/")
  ) |>
  distinct(source_origin) |>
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

v_medicare_footnote <- str_glue(
  "CMS Fast Facts {format(max(df_ff$release_date, na.rm = TRUE), '%B %Y')} Release ",
  "&bull; Data sources: {v_medicare_sources}"
)


# EXPORT -----------------------------------------------------------------

#bundle tab data points/frames
medicare <- list(
  bans = medicare_bans,
  years = medicare_bans_years,
  df_medicare_trend = df_medicare_trend,
  df_medicare_ribbon = df_medicare_ribbon,
  trend_year_labels = trend_year_labels,
  df_part_d_util = df_part_d_util,
  df_part_d_exp = df_part_d_exp,
  df_medicare_disagg_trend = df_medicare_disagg_trend,
  df_medicare_util = df_medicare_util,
  v_hha_caption = v_hha_caption,
  footnote = v_medicare_footnote
)

# export
write_rds(medicare, "Dataout/medicare.rds")
