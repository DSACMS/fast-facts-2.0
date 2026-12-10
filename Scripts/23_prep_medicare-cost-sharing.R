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


# COST SHARING TAB -------------------------------------------------------

#subset data for cost sharing data
df_cs_trend <- df_ff |>
  filter(topic == "Cost Sharing") |>
  select(
    topic,
    category,
    sub_category,
    metric,
    period_type,
    data_year,
    source,
    source_origin,
    release_date,
    value,
    bound
  )

#create necessary grouping fields for plotting line & ordering by value
df_cs_trend <- df_cs_trend |>
  mutate(
    ln_group = ifelse(
      !is.na(bound),
      str_glue("{category} {sub_category} {bound}"),
      str_glue("{category} {sub_category}")
    ),
    order = ifelse(data_year == max(data_year), value, 0)
  )

#clean up labeling for plots strip titles
df_cs_trend <- df_cs_trend |>
  mutate(
    metric_lab = case_when(
      metric == "coinsurance" ~ "Part A Coinsurance",
      sub_category %in%
        c(
          "Out-of-Pocket Threshold",
          "Initial Coverage Limit"
        ) ~ "Part D Out-of-Pocket Threshold",
      TRUE ~ str_glue("{str_to_title(metric)}s")
    ),
    metric_lab = factor(
      metric_lab,
      c(
        "Premiums",
        "Deductibles",
        "Part A Coinsurance",
        "Part D Out-of-Pocket Threshold"
      )
    ),
    sub_category = recode_values(
      sub_category,
      "Coinsurance/Day (Days 61-90)" ~
        "Coinsurance/Inpatient Hospital Day (Days 61-90)",
      "Coinsurance/SNF Day (Days 21-100)" ~
        "Coinsurance/Skilled Nursing Facility Day (Days 21-100)",
      "Coinsurance/LTR Day" ~
        "Coinsurance/Lifetime Reserve Day",
      default = sub_category
    ),
    sub_category = case_when(
      !is.na(bound) ~ str_glue("{sub_category}<br>*{str_to_title(bound)}*"),
      metric == "deductible" &
        category == "Part A" ~ "Part A<br>*Inpatient Hospital*",
      metric == "deductible" & category == "Part D" ~ "Part D<br>*Maximum*",
      metric == "deductible" ~ category,
      TRUE ~ sub_category |>
        str_remove("Coinsurance/") |>
        str_replace(" \\(", "<br>*") |>
        str_replace("\\)", "*")
    ),
    sub_category = ifelse(
      str_detect(sub_category, "<br>", negate = TRUE),
      str_glue("{sub_category}<br>"),
      sub_category
    )
  )

#build in data labels for end points as well as addign fill colors
df_cs_trend <- df_cs_trend |>
  group_by(ln_group) |>
  mutate(
    val_curr = case_when(
      data_year == max(data_year) ~ label_comma(1, prefix = "$")(value),
    ),
    val_pt = case_when(data_year %in% range(data_year) ~ value),
    lab_val = case_when(
      data_year %in% range(data_year) ~ label_currency()(value)
    ),
    fill_color = case_when(
      category == "Part A" ~ ff_colors$scales$cobolt[["300"]],
      category == "Part B" ~ ff_colors$scales$cobolt[["700"]],
      category == "Part D" ~ ff_colors$scales$cobolt[["900"]],
      str_detect(sub_category, "Part A") ~ ff_colors$scales$cobolt[["300"]],
      str_detect(sub_category, "Part B") ~ ff_colors$scales$cobolt[["700"]],
    )
  ) |>
  ungroup() |>
  group_by(category, sub_category, metric) |>
  fill(val_curr, .direction = "updown") |>
  ungroup()

#(sub)categoriesexists in the last 2 years (to exclude older)
df_recent <- df_cs_trend |>
  filter(data_year >= max(data_year) - 1) |>
  distinct(category, sub_category)

#subset data to areas included in only the recent dataset
df_cs_trend <- df_cs_trend |>
  inner_join(
    df_recent,
    by = join_by(category, sub_category)
  )

#formatted facet labels
v_cs_cats <- c(
  "Part A<br>*Full*",
  "Part A<br>*Reduced*",
  "Part B<br>*Standard*",
  "Part B<br>*Maximum*",
  "Part A<br>*Inpatient Hospital*",
  "Part B<br>",
  "Part D<br>*Maximum*",
  "Inpatient Hospital Day<br>*Days 61-90*",
  "Lifetime Reserve Day<br>",
  "Skilled Nursing Facility Day<br>*Days 21-100*",
  "Out-of-Pocket Threshold<br>"
)

#apply labels
df_cs_trend <- df_cs_trend |>
  mutate(sub_category = factor(sub_category, v_cs_cats))

#Move metric over to category for download standardization purposes
df_cs_trend <- df_cs_trend |>
  mutate(
    category = metric |>
      str_replace("(premium|deductible)", "\\1s") |>
      str_replace("(out_of_pocket)", "\\1 threshold") |>
      str_replace_all("_", "-") |>
      str_to_sentence()
  ) |>
  select(-metric)

#create seperate datafames for each plot
df_cs_premiums <- df_cs_trend |> filter(category == "Premiums")
df_cs_coinsurance <- df_cs_trend |> filter(category == "Coinsurance")
df_cs_deductibles <- df_cs_trend |> filter(category == "Deductibles")
df_cs_outofpocket <- df_cs_trend |>
  filter(category == "Out-of-pocket threshold")


# BUNDLING ---------------------------------------------------------------

#gather sources for footnote
v_costsharing_sources <- df_ff |>
  filter(
    topic %in% c("Cost Sharing"),
    is_latest == TRUE
  ) |>
  distinct(source_origin) |>
  pull() |>
  sort() |>
  paste0(collapse = ", ")

v_costsharing_footnote <- str_glue(
  "CMS Fast Facts {format(max(df_ff$release_date, na.rm = TRUE), '%B %Y')} Release ",
  "&bull; Data sources: {v_costsharing_sources}"
)


# EXPORT -----------------------------------------------------------------

#bundle tab data points/frames
cost_sharing <- list(
  df_cs_premiums = df_cs_premiums,
  df_cs_coinsurance = df_cs_coinsurance,
  df_cs_deductibles = df_cs_deductibles,
  df_cs_outofpocket = df_cs_outofpocket,
  footnote = v_costsharing_footnote
)

# export
write_rds(cost_sharing, "Dataout/cost_sharing.rds")
