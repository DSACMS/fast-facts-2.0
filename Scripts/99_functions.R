# PROJECT:  fast-facts-2.0
# PURPOSE:  store utility functions
# AUTHOR:   A.Chafetz | CMS
# REF ID:   73eeb778772f
# LICENSE:  MIT
# DATE:     2026-03-27
# UPDATED:  2026-05-08

# DEPENDENCIES ------------------------------------------------------------

library(tidyverse)
library(readxl)
library(janitor, warn.conflicts = FALSE)
library(scales, warn.conflicts = FALSE)

source("Scripts/98_color_system.R")


# GLOBAL VARIABLES --------------------------------------------------------

ref_id <- "73eeb778772f" #a reference to be placed in viz captions

path <- "Data/CMSFastFacts2026.xlsx"

## muli-year pull for sparklines
files <- list.files(dirname(path), recursive = TRUE, full.names = TRUE)

#get the latest release from each year (if multiple)
files <- tibble(files = files) |>
  mutate(
    release = files |>
      str_extract("[A-Za-z]{3}\\d{4}") |>
      str_replace("cts", "Jan") |>
      my()
  ) |>
  group_by(year(release)) |>
  filter(release == max(release)) |>
  ungroup() |>
  pull(files)


# nolint start: object_usage_linter, return_linter.

# Export Dashboard Downloads ----------------------------------------------

#' Prepare and export a dashboard data download
#'
#' Keeps the standard public-facing fields that are present in `data`, cleans
#' chart-specific formatting from text fields, and writes the result as a CSV.
#'
#' @param data A data frame used by a dashboard visualization.
#' @param data_name The data frame's object name, such as `df_nhe_pc`.
#' @param output_dir Existing directory in which to write the CSV.
#' @return The path to the CSV, invisibly.
export_download <- function(data, data_name, output_dir = "downloads") {
  standard_columns <- c(
    "provider_type",
    "category",
    "sub_category",
    "period_type",
    "data_year",
    "value",
    "persons_served",
    "payments",
    "source",
    "source_origin",
    "release_date"
  )

  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }

  if (length(data_name) != 1 || is.na(data_name) || !nzchar(data_name)) {
    cli::cli_abort("{.arg data_name} must be one non-empty string.")
  }

  if (
    !is.character(output_dir) ||
      length(output_dir) != 1L ||
      is.na(output_dir) ||
      !nzchar(output_dir)
  ) {
    cli::cli_abort("{.arg output_dir} must be one non-empty path.")
  }

  if (!dir.exists(output_dir)) {
    cli::cli_abort("Output directory does not exist: {.path {output_dir}}.")
  }

  file_stem <- str_remove(data_name, "^df_")

  if (!str_detect(file_stem, regex("medicare|medicaid", ignore_case = TRUE))) {
    file_stem <- str_c("medicare_", file_stem)
  }

  # Spending labels append dollar totals and percentages in parentheses.
  spending_annotation <- "\\s+\\((?:\\$[\\d,.]+[KMBT]?|[\\d,.]+%)\\)$"

  download <- data |>
    select(any_of(standard_columns)) |>
    mutate(
      across(
        any_of(c("category", "sub_category")),
        ~ .x |>
          str_remove_all(fixed("*")) |>
          str_remove("(?:<br>\\s*)+$") |>
          str_replace_all("<br>\\s*", ", ") |>
          str_squish() |>
          str_remove(spending_annotation)
      )
    )

  optional_columns <- intersect(
    c("provider_type", "value", "persons_served", "payments"),
    names(download)
  )

  empty_optional_columns <- optional_columns[
    map_lgl(download[optional_columns], ~ all(is.na(.x)))
  ]
  download <- download |>
    select(-all_of(empty_optional_columns))

  output_path <- file.path(output_dir, str_c(file_stem, ".csv"))
  write_csv(download, output_path, na = "")

  invisible(output_path)
}


# Character Dictionary Sampling ------------------------------------------

# Function to build the character variable summary list
build_char_dict <- function(df, sample_n = 8) {
  df |>
    select(where(is.character)) |>
    map(function(col) {
      levels <- col |> na.omit(col) |> unique() |> sort()
      n_distinct <- length(levels)

      if (n_distinct > sample_n) {
        options_str <- paste0(
          paste(sample(levels, sample_n), collapse = " | "),
          ", ..."
        )
      } else {
        options_str <- paste(levels, collapse = " | ")
      }

      list(
        n_distinct = n_distinct,
        options = options_str
      )
    })
}


# Remove Footnotes -------------------------------------------------------

rm_notes <- function(df) {
  #rename column names with a footnote
  df <- rename_with(df, ~ str_remove(., "_\\d{1}$"))

  #remove string text with footnotes
  df <- df |>
    mutate(across(where(is.character), ~ str_remove(., "( \\d|\\d)$")))

  #remove units notes
  df <- df |>
    mutate(across(where(is.character), ~ str_remove(., " \\(.*\\)")))

  return(df)
}


# Create Release date from path ------------------------------------------

gen_release_dt <- function(df) {
  df |>
    mutate(
      release_date = source |>
        str_extract("[A-Za-z]{3}\\d{4}") |>
        # 2025/26 files had no month in release so adding month manually
        str_replace("cts202(.)", "Apr202\\1") |>
        str_replace("cts", "Jan") |>
        my()
    )
}

# Extract Year -----------------------------------------------------------

extract_sheet_year <- function(path, sheet, n_rows = 5) {
  suppressMessages(
    raw <- read_excel(
      path,
      sheet = sheet,
      range = cell_rows(1:n_rows),
      col_names = FALSE
    )
  )

  # Flatten all cells to a character vector, drop NAs
  cells <- raw |>
    unlist() |>
    as.character() |>
    purrr::discard(is.na)

  # Pattern 1: (Calendar|Fiscal) Year YYYY
  # \d{4} matches exactly 4 digits — handles "Calendar Year 20237" (footnote
  # digit appended) correctly by not requiring end-of-string after the year.
  m <- str_match(cells, "(Calendar|Fiscal)\\s+Year\\s+(\\d{4})")
  m <- m[!is.na(m[, 1]), , drop = FALSE]

  if (nrow(m) > 0) {
    return(list(
      sheet = sheet,
      data_year = as.integer(m[1, 3]),
      period_type = if_else(m[1, 2] == "Calendar", "CY", "FY"),
      period = paste(
        if_else(m[1, 2] == "Calendar", "CY", "FY"),
        as.integer(m[1, 3])
      )
    ))
  }

  # Pattern 2: (MM/YYYY) — Prepaid Contracts style
  m2 <- str_match(cells, "\\((\\d{2})/(\\d{4})\\)")
  m2 <- m2[!is.na(m2[, 1]), , drop = FALSE]

  if (nrow(m2) > 0) {
    return(list(
      sheet = sheet,
      data_year = as.integer(m2[1, 3]),
      period_type = "point-in-time",
      period = NA_character_
    ))
  }

  # No year found in header rows — year is likely in column headers
  list(
    sheet = sheet,
    data_year = NA_integer_,
    period_type = NA_character_,
    period = NA_character_
  )
}


# Extract Source ---------------------------------------------------------

extract_source <- function(path, sheet) {
  read_excel(
    path,
    sheet = sheet,
    range = "A1:A100",
    col_name = "a"
  ) |>
    filter(str_detect(a, "SOURCE")) |>
    pull() |>
    str_remove("^.*: ") |>
    str_trim()
}


# FORMAT LARGE NUMBERS ---------------------------------------------------

#' Vectorised dynamic number formatter for use in mutate()
#'
#' Returns a character vector of formatted numbers, applying one decimal place
#' above or below a given threshold, and none on the other side.
#'
#' @param x         A numeric vector
#' @param threshold Absolute value above/below which 1 decimal is applied (default 1e12)
#' @param decimals_above Logical; if TRUE (default), 1 decimal applied above threshold,
#'                       if FALSE, 1 decimal applied below threshold
#' @return A character vector of formatted labels

fmt_dynamic <- function(x, threshold = 1e12, decimals_above = TRUE) {
  fmt_one <- label_number(
    scale_cut = cut_short_scale(),
    prefix = "$",
    accuracy = 0.1
  )
  fmt_none <- label_number(
    scale_cut = cut_short_scale(),
    prefix = "$",
    accuracy = 1
  )

  over_threshold <- !is.na(x) & abs(x) >= threshold

  case_when(
    is.na(x) ~ NA_character_,
    decimals_above ~ if_else(over_threshold, fmt_one(x), fmt_none(x)),
    !decimals_above ~ if_else(over_threshold, fmt_none(x), fmt_one(x))
  )
}


#' Billions-fixed formatter with decimals only for values under 10B
#'
#' @param x A numeric vector
#' @return A character vector of formatted labels

fmt_billions <- function(x) {
  fmt_one <- label_number(
    accuracy = 0.1,
    prefix = "$",
    scale = 1e-9,
    suffix = "B",
    big.mark = ","
  )
  fmt_none <- label_number(
    accuracy = 1,
    prefix = "$",
    scale = 1e-9,
    suffix = "B",
    big.mark = ","
  )

  case_when(
    is.na(x) ~ NA_character_,
    abs(x) < 10e9 ~ fmt_one(x),
    TRUE ~ fmt_none(x)
  )
}

# Import Populations Tab -------------------------------------------------

read_benes <- function(path) {
  tab <- "Populations"

  suppressMessages(
    df_anchor <- read_excel(
      path,
      sheet = tab,
      col_names = FALSE
    )
  )

  df_anchor <- df_anchor |>
    rename(what = 1) |>
    mutate(
      row = row_number(),
      .before = 1
    ) |>
    select(row, what) |>
    filter(
      str_detect(what, "^((Medicare|Medicaid) \\(|Medicaid & CHIP)")
    )

  df_anchor <- df_anchor |>
    mutate(
      row_end = lead(row) - 2,
      where = ifelse(
        !is.na(row_end),
        str_glue("A{row}:E{row_end}"),
        row - 1
      ),
      skip = case_when(is.na(row_end) ~ row)
    ) |>
    select(what, where)

  df_medicare <- read_excel(
    path,
    sheet = tab,
    range = df_anchor$where[1],
    .name_repair = make_clean_names
  )

  df_medicare <- df_medicare |>
    rename(sub_category = 1) |>
    select(-x) |>
    rm_notes()

  df_medicare <- df_medicare |>
    mutate(
      area = "Medicare",
      .before = 1
    ) |>
    pivot_longer(
      -c(sub_category, area),
      names_to = c("period_type", "data_year"),
      names_sep = "_",
      names_transform = list(
        period_type = toupper,
        data_year = as.integer
      )
    )

  df_medicaid <- read_excel(
    path,
    sheet = tab,
    skip = as.integer(df_anchor$where[2]),
    na = c("", "--"),
    .name_repair = make_clean_names
  )

  df_medicaid <- df_medicaid |>
    rename(sub_category = 1) |>
    select(-x) |>
    rm_notes()

  df_medicaid <- df_medicaid |>
    mutate(drop = is.na(pick(2)[[1]])) |>
    filter_out(drop == TRUE) |>
    select(-drop)

  df_medicaid <- df_medicaid |>
    mutate(
      area = "Medicaid & CHIP",
      # area = case_when(
      #   sub_category == "CHIP" ~ "CHIP",
      #   str_detect(df_anchor$what[2], "CHIP") ~ "Medicaid & CHIP",
      #   TRUE ~ "Medicaid"
      # ),
      .before = 1
    ) |>
    rename_with(~ str_replace(., "x", "fy_")) |>
    pivot_longer(
      -c(sub_category, area),
      names_to = c("period_type", "data_year"),
      names_sep = "_",
      names_transform = list(
        period_type = toupper,
        data_year = as.integer
      ),
      values_drop_na = TRUE
    )

  df_tab <- bind_rows(df_medicare, df_medicaid)

  df_tab <- df_tab |>
    mutate(
      category = str_extract(sub_category, "Part.*"),
      category = ifelse(sub_category %in% c("Total", "CHIP"), area, category),
      .after = 1
    ) |>
    fill(category) |>
    mutate(
      sub_category = ifelse(
        category == sub_category | sub_category == "CHIP",
        "Total",
        sub_category
      )
    )

  #adjust units
  df_tab <- df_tab |>
    mutate(value = value * 1e6)

  df_tab <- df_tab |>
    mutate(
      topic = "Enrollment",
      metric = "enrollment",
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  return(df_tab)
}


# Read Cost Sharing Tab --------------------------------------------------

read_costsharing <- function(path) {
  tab <- "Deductibles, Coins, Premiums"

  df_tab <- read_excel(
    path,
    sheet = tab,
    skip = 2,
    na = c("", "N/A"),
    .name_repair = make_clean_names
  ) |>
    rename(sub_category = 1)

  df_tab <- df_tab |>
    filter_out(is.na(sub_category)) |>
    filter_out(sub_category == "Inpatient Hospital") |>
    mutate(
      category = case_when(is.na(pick(2)[[1]]) ~ sub_category),
      category = case_when(
        str_detect(category, "(^Part |Premiums)") ~ category
      ),
      .before = 1
    ) |>
    fill(category)

  df_tab <- df_tab |>
    mutate(
      sub_category = recode_values(
        sub_category,
        "Coinsurance/Day" ~ "Coinsurance/Day (Days 61-90)",
        "Coinsurance/SNF Day" ~ "Coinsurance/SNF Day (Days 21-100)",
        default = sub_category
      )
    )

  df_tab <- df_tab |>
    pivot_longer(
      starts_with("cy_"),
      names_to = "data_year",
      names_prefix = "cy_",
      names_transform = list(data_year = as.integer),
      values_drop_na = TRUE
    )

  df_tab_prem_b <- df_tab |>
    filter(
      category == "Premiums",
      sub_category == "Part B"
    ) |>
    mutate(value = str_remove_all(value, "\\$")) |>
    separate_wider_delim(
      value,
      delim = "-",
      names = c("standard", "maximum")
    ) |>
    pivot_longer(
      c(standard, maximum),
      names_to = "bound"
    )

  df_tab <- df_tab |>
    filter_out(
      category == "Premiums",
      sub_category == "Part B"
    ) |>
    bind_rows(df_tab_prem_b)

  df_tab <- df_tab |>
    mutate(
      sub_category = ifelse(
        category == "Premiums" & sub_category == "Part A",
        "Part A (Full)",
        sub_category
      )
    )

  df_tab <- df_tab |>
    mutate(value = as.numeric(value))

  df_tab <- df_tab |>
    mutate(
      metric = case_when(
        str_detect(sub_category, "Deductible|Coinsurance") ~ str_extract(
          sub_category,
          "Deductible|Coinsurance"
        ) |>
          tolower(),
        sub_category == "Initial Coverage Limit" ~ "coverage_limit",
        sub_category == "Out-of-Pocket Threshold" ~ "out_of_pocket",
        TRUE ~ "premium"
      )
    )

  df_tab <- df_tab |>
    mutate(
      area = "Medicare",
      topic = "Cost Sharing",
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
      period_type = "CY"
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      bound,
      source,
      source_tab
    )

  return(df_tab)
}


# Read All Provider Tabs -------------------------------------------------

read_provider_tab <- function(path, tab) {
  n_skip <- tab |>
    recode_values(
      "Institutional Providers" ~ 2,
      "NonInstitutional Providers" ~ 3,
      "DMEPOS Providers" ~ 4
    )

  #import
  df_tab <- read_excel(
    path,
    sheet = tab,
    skip = n_skip,
    .name_repair = make_clean_names
  )

  #initial munging
  df_tab <- df_tab |>
    rename(
      category = 1,
      value = count
    ) |>
    filter_out(is.na(value)) |>
    select(-starts_with("x"))

  hospital_subset <- c(
    "Short Stay",
    "Psychiatric",
    "Rehabilitation",
    "Children's",
    "Long Term",
    "Critical Access",
    "Religious Non-Medical"
  )

  #clean up hospital disaggs
  df_tab <- df_tab |>
    filter(category != "Total Hospitals") |>
    mutate(
      sub_category = case_when(category %in% hospital_subset ~ category),
      category = ifelse(category %in% hospital_subset, "Hospitals", category),
      .after = 1
    )

  #add total to institutional providers which is missing (subtract labs)
  if (tab == "Institutional Providers") {
    df_tab <- tibble(
      category = "Total Providers",
      sub_category = NA,
      value = sum(df_tab$value) - df_tab[df_tab$category == "Labs", ]$value
    ) |>
      bind_rows(df_tab)
  }

  #relabel Total/Other DMEPOS to match other provider totals
  df_tab <- df_tab |>
    mutate(category = str_remove(category, " DMEPOS"))

  period_info <- extract_sheet_year(path, tab)

  #add meta data
  df_tab <- df_tab |>
    mutate(
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
      area = "Medicare",
      topic = "Providers",
      provider_type = tab |>
        str_remove(" Providers") |>
        str_replace("NonI", "Non-I"),
      metric = "count",
      data_year = period_info$data_year,
      period_type = period_info$period_type
    )

  #lab adjustments
  df_tab <- df_tab |>
    mutate(
      provider_type = ifelse(category == "Labs", "Lab", provider_type),
      category = ifelse(category == "Labs", "Total Providers", category)
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      provider_type,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  return(df_tab)
}

# Read all providers -----------------------------------------------------

read_all_providers <- function(path) {
  tibble(
    path = rep(path, 3),
    tab = c(
      "Institutional Providers",
      "NonInstitutional Providers",
      "DMEPOS Providers"
    )
  ) |>
    pmap(read_provider_tab) |>
    bind_rows()
}


# Import CMS Financial Data Tab ------------------------------------------

read_financial <- function(path) {
  tab <- "CMS Financial Data"

  #import
  df_tab <- read_excel(
    path,
    sheet = tab,
    skip = 2,
    col_names = c("sub_category", "value"),
    .name_repair = make_clean_names
  )

  #clean up notes
  df_tab <- df_tab |>
    filter_out(is.na(value)) |>
    rm_notes()

  #convert to correct units
  df_tab <- df_tab |>
    mutate(value = ifelse(sub_category == "FTE Employment", value, value * 1e6))

  #create area + category
  df_tab <- df_tab |>
    mutate(
      topic = ifelse(sub_category == "FTE Employment", "Staffing", "Financial"),
      area = "CMS",
      # ifelse(
      #   str_detect(sub_category, "Medicare|Medicaid|CHIP"),
      #   str_extract(sub_category, "Medicare|Medicaid|CHIP"),
      #   "CMS"
      # ),
      category = str_extract(
        sub_category,
        "(Federal Program Spending|Program Management|Fraud|FTE Employment)"
      ),
      metric = ifelse(
        sub_category == "FTE Employment",
        "count",
        "expenditures"
      ),
      sub_category = ifelse(
        sub_category == "FTE Employment",
        NA_character_,
        sub_category
      ),
      .before = 1
    ) |>
    fill(category)

  #remove totals
  df_tab <- df_tab |>
    filter_out(
      sub_category %in%
        c("Total Federal Program Spending", "Total Program Management")
    )

  period_info <- extract_sheet_year(path, tab)

  #add meta data
  df_tab <- df_tab |>
    mutate(
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
      data_year = period_info$data_year,
      period_type = period_info$period_type
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  return(df_tab)
}


# Import NHE -------------------------------------------------------------

read_nhe <- function(path) {
  tab <- "NHE"

  #import
  df_tab <- read_excel(
    path,
    sheet = tab,
    skip = 2,
    col_names = c("sub_category", "x", "value")
  )

  #clean up notes
  df_tab <- df_tab |>
    select(-x) |>
    filter_out(is.na(value)) |>
    rm_notes()

  #adjust units
  df_tab <- df_tab |>
    mutate(
      value = ifelse(
        sub_category %in% c("% of GDP", "Per Capita"),
        value,
        value * 1e9
      )
    )

  #groupings
  df_tab <- df_tab |>
    mutate(
      area = case_when(
        str_detect(sub_category, ("Medicare|Medicaid|CHIP")) ~ "CMS",
        str_detect(sub_category, "Department") ~ "Federal",
        TRUE ~ "National"
      ),
      category = ifelse(
        sub_category %in% c("Total", "% of GDP", "Per Capita"),
        "National Health Expenditures",
        "Health Insurance"
      ),
      metric = case_when(
        sub_category == "% of GDP" ~ "pct_gdp",
        sub_category == "Per Capita" ~ "per_capita",
        TRUE ~ "expenditures"
      ),
      .before = 1
    )

  #remove total row
  df_tab <- df_tab |>
    filter_out(sub_category == "Health Insurance")

  period_info <- extract_sheet_year(path, tab)

  #add meta data
  df_tab <- df_tab |>
    mutate(
      topic = "NHE",
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
      data_year = period_info$data_year,
      period_type = period_info$period_type
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  return(df_tab)
}


# Import Medicaid & CHIP Expenditures ------------------------------------

read_medicaid_exp <- function(path) {
  tab <- "Medicaid & CHIP Expenditures"

  df_tab <- read_excel(
    path,
    sheet = tab,
    skip = 4,
    col_names = c("sub_category", "value")
  )

  df_tab <- df_tab |>
    filter(!is.na(value)) |>
    rm_notes()

  df_tab <- df_tab |>
    mutate(value = value * 1e9)

  #remove total and add other
  df_tab <- df_tab |>
    filter(sub_category != "All Services") |>
    bind_rows(
      tibble(
        sub_category = "Other Services",
        value = sum(df_tab[df_tab$sub_category == "All Services", ]$value) -
          sum(df_tab[df_tab$sub_category != "All Services", ]$value)
      )
    )

  period_info <- extract_sheet_year(path, tab)

  df_tab <- df_tab |>
    mutate(
      area = "Medicaid & CHIP",
      topic = "Expenditures",
      category = "Payments (by Selected Type of Service)",
      metric = "expenditure",
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
      data_year = period_info$data_year,
      period_type = period_info$period_type
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  return(df_tab)
}

# Read Medicare Utilization ----------------------------------------------

read_medicare_util <- function(path) {
  tab <- "Medicare Utilization"

  #import
  df_tab <- read_excel(
    path,
    sheet = tab,
    skip = 4,
    col_names = c("sub_category", "persons_served", "x", "payments")
  )

  #subset to actual data
  df_tab <- df_tab |>
    select(-x) |>
    filter_out(is.na(persons_served))

  #adjust units
  df_tab <- df_tab |>
    mutate(
      persons_served = persons_served * 1e6,
      payments = payments * 1e9
    ) |>
    pivot_longer(
      c(persons_served, payments),
      names_to = "metric"
    )

  df_tab <- df_tab |>
    mutate(
      category = str_extract(sub_category, "(Total|Part (A|B))"),
      category = ifelse(category == "Total", "Total (A and/or B)", category),
      sub_category = ifelse(
        sub_category %in% c("Part A", "Part B"),
        "Total",
        sub_category
      ),
      .before = 1
    ) |>
    fill(category)

  period_info <- extract_sheet_year(path, tab)

  df_tab <- df_tab |>
    mutate(
      area = "Medicare",
      topic = "Utilization",
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
      data_year = period_info$data_year,
      period_type = period_info$period_type
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  return(df_tab)
}


# Read Medicare Part D ---------------------------------------------------

read_medicare_d <- function(path) {
  tab <- "Medicare Part D"

  #import
  df_tab <- read_excel(
    path,
    sheet = tab,
    skip = 3,
    col_names = c("sub_category", "value")
  )

  #subset to actual data
  df_tab <- df_tab |>
    filter_out(is.na(value))

  #adjust units
  df_tab <- df_tab |>
    mutate(
      value = ifelse(
        sub_category == "Utilizing Beneficiaries, in millions",
        value * 1e6,
        value * 1e9
      ),
      sub_category = str_remove(sub_category, ", in.*"),
      sub_category = str_remove(sub_category, "^Part D ")
    )

  df_tab <- df_tab |>
    mutate(
      metric = recode_values(
        sub_category,
        "Utilizing Beneficiaries" ~ "persons_served",
        "Prescription Drug Events" ~ "rx_events",
        default = "payments"
      ),
      sub_category = case_when(
        sub_category %in%
          c("Benefit Payments", "Administrative Expenses") ~ sub_category,
        TRUE ~ "Total"
      )
    )

  period_info <- extract_sheet_year(path, tab)

  df_tab <- df_tab |>
    mutate(
      area = "Medicare",
      topic = "Utilization",
      category = "Part D",
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab),
      data_year = period_info$data_year,
      period_type = period_info$period_type
    )

  #reoder
  df_tab <- df_tab |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  return(df_tab)
}


# Read in full file ------------------------------------------------------

import_fast_facts <- function(path) {
  shts <- excel_sheets(path)
  #read in all sheets
  df_benes <- read_benes(path)
  df_costsharing <- read_costsharing(path)
  df_medicare_util <- read_medicare_util(path)
  df_medicare_d <- read_medicare_d(path)
  df_providers <- read_all_providers(path)
  df_nhe <- read_nhe(path)
  df_financial <- read_financial(path)

  df_ff <-
    bind_rows(
      df_benes,
      df_costsharing,
      df_medicare_util,
      df_medicare_d,
      df_providers,
      df_nhe,
      df_financial
    )

  if ("Medicaid & CHIP Expenditures" %in% shts) {
    df_medicaid_exp <- read_medicaid_exp(path)
    df_ff <- bind_rows(df_ff, df_medicaid_exp)
  }

  df_ff <- df_ff |>
    relocate(bound, .after = value) |>
    relocate(provider_type, .after = sub_category)

  return(df_ff)
}


# IMPORT 2008-2012 MEDICARE POPULATION DATA ------------------------------

read_cms_prog_stats <- function(zip_file) {
  #unzip year file
  unzip(zip_file, exdir = dirname(zip_file), junkpaths = TRUE)

  #gather path to necessary pop data
  path <- list.files(
    dirname(zip_file),
    "(AB( |_)(3|9|15)|202.).xlsx",
    full.names = TRUE
  )

  #identify the right sheet to read in
  tab <- excel_sheets(path) |> str_subset("AB (3|9|15)")

  #identify type
  type <- case_when(
    str_detect(tab, "3") ~ "Total Medicare",
    str_detect(tab, "9") ~ "Orig Medicare",
    str_detect(tab, "15") ~ "MA and Other"
  )

  n_skip <- recode_values(
    type,
    "Total Medicare" ~ 2,
    "Orig Medicare" ~ 3,
    "MA and Other" ~ 3
  )

  #read in tab
  df <- read_excel(
    path,
    sheet = tab,
    skip = n_skip
  )

  #remove excess information & reshape
  df <- df |>
    filter(str_detect(Year, "[0-9]{4}")) |>
    rename(data_year = Year) |>
    pivot_longer(
      -data_year,
      names_to = "sub_category"
    )

  #add meta data
  df <- df |>
    mutate(
      topic = "Enrollment",
      area = "Medicare",
      category = str_extract(
        sub_category,
        "Part A and/or Part B|Part A and Part B|Part A|Part B"
      ),
      sub_category = str_remove(
        sub_category,
        "(Part A and/or Part B|Part A and Part B|Part A|Part B) "
      ),
      metric = "enrollment",
      period_type = "CY",
      data_year = as.numeric(data_year),
      .before = 1
    )

  #add source information
  df <- df |>
    mutate(
      source = basename(path),
      source_tab = tab,
      source_origin = extract_source(path, tab)
    )

  #add release year
  df <- df |>
    mutate(
      release_date = case_when(
        str_detect(
          basename(zip_file),
          "CPS MDCR TOTAL ENROLL AB"
        ) ~ "2018-01-01",
        str_detect(basename(zip_file), "CPS_MDCR_ENROLL_AB") ~ "2019-01-01",
        TRUE ~ str_glue("{str_extract(basename(zip_file), '[0-9]{4}')}-01-01")
      ) |>
        as.Date()
    )

  #subset to total overall and remove 2013 data (on data.cms.gov)
  df <- df |>
    filter(category == "Part A and/or Part B") |>
    filter_out(data_year == 2013)

  #subset
  if (type == "Total Medicare") {
    df <- df |>
      filter(sub_category %in% c("Aged", "Disabled"))
  } else {
    df <- df |>
      filter(sub_category == "Total") |>
      mutate(
        sub_category = recode_values(
          type,
          "Orig Medicare" ~ "Original Medicare Enrollment",
          "MA and Other" ~ "MA & Other Health Plan Enrollment"
        )
      )
  }

  #reorder
  df <- df |>
    relocate(sub_category, .after = category)

  #add is_latest to match FF dataset
  df <- df |>
    mutate(is_latest = FALSE)

  #remove excel files
  list.files(dirname(zip_file), "xlsx", full.names = TRUE) |> unlink()

  return(df)
}


# Import 2013-202* Medicare Population Data ------------------------------

read_cms_gov_pop <- function(path) {
  #import file
  suppressMessages(
    df <- read_csv(
      path,
      name_repair = make_clean_names
    )
  )

  #subset columns, reshape long, and align labeling with Fast Facts
  df <- df |>
    select(
      data_year = year,
      orgnl_mdcr_benes,
      ma_and_oth_benes,
      aged_tot_benes,
      dsbld_tot_benes
    ) |>
    pivot_longer(
      -data_year,
      names_to = "sub_category"
    ) |>
    mutate(
      category = "Parts A and/or B",
      sub_category = sub_category |>
        recode_values(
          "orgnl_mdcr_benes" ~ "Original Medicare Enrollment",
          "ma_and_oth_benes" ~ "MA & Other Health Plan Enrollment",
          "aged_tot_benes" ~ "Aged",
          "dsbld_tot_benes" ~ "Disabled"
        )
    )

  #add meta data
  df <- df |>
    mutate(
      area = "Medicare",
      topic = "Enrollment",
      metric = "enrollment",
      period_type = "CY",
      source = basename(path),
      source_origin = "data.cms.gov",
      release_date = basename(path) |>
        str_extract("[A-Za-z]{3}_[0-9]{4}") |>
        my()
    )

  return(df)
}


# IMPORT MEDICAID TREND DATA ---------------------------------------------

read_medicaid_scorecard <- function(path) {
  #import data, skipping metdata
  df <- read_csv(path, skip = 7, show_col_types = FALSE)

  #pivot wide to match structure where metrics are in one column
  df <- df |>
    pivot_longer(
      -str_subset(names(df), "Month|Enrollment Category"),
      names_to = "sub_category",
    )

  #adjust naming for file with total + children (diff structure)
  if ("Enrollment Category" %in% names(df)) {
    df <- df |>
      mutate(sub_category = `Enrollment Category`) |>
      select(-`Enrollment Category`)
  }

  #take CY latest reported
  df <- df |>
    mutate(
      Month = my(Month),
      release_date = max(Month)
    ) |>
    group_by(data_year = year(Month)) |>
    filter(Month == max(Month)) |>
    ungroup() |>
    select(sub_category, data_year, release_date, value)

  #adjust naming for subcategories to match Fast Facts
  df <- df |>
    mutate(
      value = as.integer(value),
      data_year = as.integer(data_year),
      sub_category = recode_values(
        sub_category,
        "Total Medicaid and CHIP Enrollment" ~ "Total",
        "Number of Full-Benefit Dually Eligible Individuals" ~ "Dual Eligible",
        "Medicaid Child and CHIP Enrollment" ~ "Children",
        "Number of Medicaid Expansion Adult Enrollees" ~ "Medicaid Expansion Adults"
      )
    )

  #grab the source origin found in meta data in file header
  file_source <- read_csv(
    path,
    skip = 4,
    n_max = 1,
    show_col_types = FALSE
  ) |>
    pull()

  #add consistent metadata
  df <- df |>
    mutate(
      area = "Medicaid & CHIP",
      topic = "Enrollment",
      category = "Medicaid & CHIP",
      metric = "enrollment",
      period_type = "CY",
      source = "medicare.gov",
      source_origin = file_source
    )

  #flag the latest year
  df <- df |>
    group_by(sub_category) |>
    mutate(is_latest = data_year == max(data_year)) |>
    ungroup()

  #reorder to match Fast Facts
  df <- df |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_origin,
      release_date
    )

  return(df)
}


# Import NHE by Type -----------------------------------------------------

read_nhe_types <- function(path) {
  #store temp directory
  dir_temp <- tempdir()

  #unzip zip file of NHE tables
  unzip(path, exdir = dir_temp, junkpaths = TRUE)

  #table/sheet of interest
  tab <- "Table 19"

  #identify table xlsx path
  path_xl <- list.files(dir_temp, tab, full.names = TRUE)

  #read in file
  df_nhe_type <- suppressMessages(
    read_xlsx(path_xl, skip = 6)
  )

  #sub categories needed
  v_nhe_type <-
    c(
      "Out of pocket",
      "Health Insurance",
      "Other Third Party Payers and Programs",
      "Government Public Health Activities",
      "Investment"
    )

  #coalesce first 6 cols to get the subcategory & filter to those rows
  df_nhe_type <- df_nhe_type |>
    mutate(
      sub_category = coalesce(
        ...1,
        `Levels in Millions`,
        ...3,
        ...4,
        ...5,
        ...6
      ),
      .before = 1
    ) |>
    select(sub_category, value = `Total National Health Expenditures`) |>
    filter(sub_category %in% v_nhe_type)

  #covert to millions
  df_nhe_type <- df_nhe_type |>
    mutate(value = value * 1e6)

  #extract year information for populating meta data
  v_year <- extract_sheet_year(path_xl, tab, n_rows = 1)

  df_nhe_type <- df_nhe_type |>
    mutate(
      area = "Medicare",
      topic = "Cost Sharing",
      category = "National Health Expenditures",
      metric = "expenditures",
      period_type = v_year$period_type,
      data_year = v_year$data_year,
      source = basename(path_xl),
      source_tab = tab,
      source_origin = extract_source(path_xl, "Table 19"),
      is_latest = TRUE
    )

  #reoder
  df_nhe_type <- df_nhe_type |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  #remove excel files
  list.files(dir_temp, "Table.*xlsx", full.names = TRUE) |> unlink()

  return(df_nhe_type)
}


# Import Home Health Agency (Deduplicated) -------------------------------

read_hha <- function(path) {
  dir_temp <- tempdir()

  unzip(path, exdir = dir_temp, junkpaths = TRUE)

  list.files(dir_temp, "MDCR", full.names = TRUE) |>
    unzip(exdir = dir_temp, junkpaths = TRUE)

  path_hha <- list.files(
    dir_temp,
    "MDCR HHA_CPS_07UHH_.*.xlsx",
    full.names = TRUE
  )

  tab <- "MDCR HHA 1_CPS_07UHH"

  df <- suppressMessages(
    read_xlsx(path_hha, sheet = tab, range = "$A$4:$K$12")
  )

  df <- df |>
    select(
      data_year = `Type of Entitlement and Calendar Year`,
      persons_served = `Total Persons With Utilization`,
      payments = `Total Program Payments`
    ) |>
    filter(!is.na(persons_served))

  df <- df |>
    mutate(data_year = as.integer(data_year)) |>
    pivot_longer(
      -data_year,
      names_to = "metric"
    )

  #flag the latest year
  df <- df |>
    mutate(is_latest = data_year == max(data_year))

  df <- df |>
    mutate(
      area = "Medicare",
      topic = "Utilization",
      category = "Total (A and/or B)",
      sub_category = "Home Health Agency",
      period_type = "CY",
      source = basename(path_hha),
      source_tab = tab,
      source_origin = extract_source(path_hha, tab)
    )

  #reoder
  df <- df |>
    relocate(
      area,
      topic,
      category,
      sub_category,
      metric,
      period_type,
      data_year,
      value,
      source,
      source_tab
    )

  #remove HHA files
  list.files(dir_temp, "MDCR HHA", full.names = TRUE) |> unlink()

  return(df)
}

# nolint end: object_usage_linter, return_linter.

# Interactive Repelled Labels -------------------------------------------

# Give each connector the category ID of its automatically placed label.
geom_text_repel_with_connectors <- function(...) {
  layer <- ggiraph::geom_text_repel_interactive(...)
  parent_geom <- layer$geom
  layer$geom <- ggplot2::ggproto(
    NULL,
    parent_geom,
    draw_panel = function(...) {
      tree <- parent_geom$draw_panel(...)
      class(tree) <- c("ff_interactive_repel_tree", class(tree))
      tree
    }
  )
  layer
}

makeContent.ff_interactive_repel_tree <- function(x) {
  tree <- NextMethod()
  # ggrepel names both the label and its connector with the source row index.
  connectors <- grep(
    "^segmentrepelgrob[0-9]+$",
    names(tree$children),
    value = TRUE
  )
  for (name in connectors) {
    row <- as.integer(sub("^segmentrepelgrob", "", name))
    curve <- tree$children[[name]]
    curve_args <- intersect(names(formals(grid::curveGrob)), names(curve))
    tree$children[[name]] <- do.call(
      ggiraph::interactive_curve_grob,
      c(curve[curve_args], list(data_id = tree$data$data_id[row]))
    )
  }
  tree
}


# Cost-sharing charts -----------------------------------------------------

#' Plot annual Medicare cost-sharing trends
#'
#' Draws a one-row faceted area chart for a single metric. Each facet label
#' shares its hover ID with the corresponding series, endpoint labels, and
#' year-and-amount tooltips.
#'
#' @param data The processed cost-sharing trends data frame (`df_cs_trend`).
#'   Pass all metrics to use the same year range across cards.
#' @param tooltip_label A character string shown before the dollar amount in
#'   each tooltip.
#' @param label_hjust Numeric horizontal justification for the endpoint value
#'   labels. Defaults to `0.5` (centered).
#' @return A ggplot object with interactive layers, ready for
#'   `ggiraph::girafe()`.
plot_cost_sharing <- function(data, tooltip_label, label_hjust = .5) {
  data |>
    ggplot(aes(
      data_year,
      value,
      group = ln_group,
      fill = fill_color,
      color = fill_color
    )) +
    geom_blank(aes(y = value * 1.1)) +
    geom_hline(yintercept = 0, color = ff_colors$elements[["axis"]]) +
    ggiraph::geom_area_interactive(aes(data_id = sub_category), alpha = .2) +
    geom_line(color = "white") +
    ggiraph::geom_line_interactive(aes(data_id = sub_category)) +
    geom_point(
      aes(y = val_pt),
      color = "white",
      na.rm = TRUE
    ) +
    ggiraph::geom_point_interactive(
      aes(y = val_pt, data_id = sub_category),
      na.rm = TRUE
    ) +
    ggiraph::geom_point_interactive(
      aes(
        tooltip = paste0(
          period_type,
          ": ",
          data_year,
          "\n",
          .env$tooltip_label,
          ": ",
          label_currency()(value)
        ),
        data_id = sub_category
      ),
      size = 12,
      alpha = 0
    ) +
    ggiraph::geom_text_interactive(
      aes(label = lab_val, data_id = sub_category),
      vjust = -1,
      hjust = label_hjust,
      na.rm = TRUE,
      family = "Source Sans 3",
      size = 8,
      color = ff_colors$elements[["annotation"]]
    ) +
    ggiraph::facet_wrap_interactive(
      vars(sub_category),
      nrow = 1,
      labeller = labeller(
        sub_category = ggiraph::labeller_interactive(
          aes(
            data_id = sub_category,
            label = str_replace_all(
              str_replace_all(sub_category, fixed("<br>"), "\n"),
              fixed("*"),
              ""
            )
          )
        )
      )
    ) +
    scale_x_continuous(
      breaks = range(
        unique(data$data_year),
        na.rm = TRUE
      ),
      expand = expansion(mult = c(0.1, 0.1))
    ) +
    scale_y_continuous(expand = c(.001, .001)) +
    scale_fill_identity() +
    scale_color_identity() +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_family = "Source Sans 3", base_size = 28) +
    theme(
      legend.position = "none",
      strip.text = ggiraph::element_text_interactive(
        color = ff_colors$elements[["title"]],
        face = "bold",
        hjust = 0
      ),
      axis.text.y = element_blank(),
      panel.grid = element_blank(),
      panel.spacing = grid::unit(5, "lines")
    )
}


# Medicaid enrollment charts --------------------------------------------

#' Plot annual Medicaid and CHIP enrollment
#'
#' Draws an interactive enrollment trend with labeled first and last years
#' and minor ticks for the intervening years. Faceted plots use a common
#' year range so series with earlier reporting cutoffs end before the last
#' tick.
#'
#' @param data The processed total or disaggregated Medicaid enrollment
#'   data frame (`df_medicaid_trend` or `df_medicaid_disagg_trend`).
#' @param label_size Numeric size of the endpoint value labels.
#' @param facet Logical. If `TRUE`, draw one panel per subpopulation in a
#'   single row, ordered by the latest enrollment value.
#' @return A ggplot object with interactive layers, ready for
#'   `ggiraph::girafe()`.
plot_medicaid_enrollment <- function(data, label_size, facet = FALSE) {
  year_range <- range(data$data_year, na.rm = TRUE)

  plot <- ggplot(
    data,
    aes(
      data_year,
      value,
      group = sub_category,
      fill = fill_color,
      color = fill_color
    )
  ) +
    geom_hline(yintercept = 0, color = ff_colors$elements[["axis"]]) +
    ggiraph::geom_area_interactive(aes(data_id = sub_category), alpha = .4) +
    geom_line(color = "white") +
    ggiraph::geom_line_interactive(aes(data_id = sub_category)) +
    geom_point(aes(y = val_pt), color = "white", na.rm = TRUE) +
    ggiraph::geom_point_interactive(
      aes(y = val_pt, data_id = sub_category),
      na.rm = TRUE
    ) +
    ggiraph::geom_text_interactive(
      aes(label = lab_val, data_id = sub_category),
      vjust = -1,
      na.rm = TRUE,
      family = "Source Sans 3",
      size = label_size,
      color = ff_colors$elements[["annotation"]]
    ) +
    ggiraph::geom_point_interactive(
      aes(
        data_id = sub_category,
        tooltip = paste0(
          period_type,
          ": ",
          data_year,
          "\n",
          sub_category,
          " Beneficiaries: ",
          label_number(
            accuracy = .1,
            scale_cut = cut_short_scale()
          )(value)
        )
      ),
      size = 12,
      alpha = 0,
      na.rm = TRUE
    ) +
    scale_x_continuous(
      breaks = year_range,
      minor_breaks = seq(year_range[1], year_range[2]),
      guide = guide_axis(minor.ticks = TRUE)
    ) +
    scale_y_continuous(expand = c(.001, .001)) +
    scale_color_identity() +
    scale_fill_identity() +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 35, base_family = "Source Sans 3") +
    theme(
      legend.position = "none",
      strip.text.x = ggiraph::element_text_interactive(
        color = ff_colors$elements[["title"]],
        face = "bold"
      ),
      strip.placement = "outside",
      axis.text.y = element_blank(),
      axis.ticks.x = element_line(color = "gray60"),
      axis.minor.ticks.x.bottom = element_line(color = "gray60"),
      panel.grid = element_blank(),
      panel.spacing = grid::unit(5, "lines")
    )

  if (facet) {
    plot <- plot +
      ggiraph::facet_wrap_interactive(
        vars(sub_category = fct_reorder2(sub_category, data_year, value)),
        nrow = 1,
        labeller = ggiraph::labeller_interactive(aes(data_id = sub_category))
      )
  }

  plot
}


# BUILD MARKDOWN DATA DICTIONARY -----------------------------------------

informant_to_md <- function(informant, data, path, title = "Data Dictionary") {
  m <- informant$metadata

  # collapse text to markdown; trim the indentation from multi-line strings
  clean <- function(x) {
    x |>
      as.character() |>
      paste(collapse = "\n\n") |>
      strsplit("\n") |>
      unlist() |>
      trimws() |>
      paste(collapse = "\n") |>
      gsub(pattern = "\n{3,}", replacement = "\n\n") |>
      trimws()
  }

  # named list of text blocks -> "## heading" + body
  sections <- function(lst, drop = character()) {
    lst <- lst[!startsWith(names(lst), "_") & !names(lst) %in% drop]
    purrr::imap_chr(lst, \(txt, nm) paste0("## ", nm, "\n\n", clean(txt)))
  }

  # make text safe for a single table cell:
  # escape pipes, turn newlines into <br>, tidy whitespace around existing <br>
  cell <- function(x) {
    x |>
      clean() |>
      gsub(pattern = "|", replacement = "\\|", fixed = TRUE) |>
      gsub(pattern = "\n\n+", replacement = "<br><br>") |>
      gsub(pattern = "\n", replacement = "<br>") |>
      gsub(pattern = "\\s*<br>\\s*", replacement = "<br>")
  }

  # split "description <br>Levels (n): a | b | c" into description and levels
  split_levels <- function(x) {
    x <- clean(x)
    loc <- regexpr("\\s*<br>\\s*Levels\\s*", x)
    if (loc == -1) {
      return(list(desc = x, levels = ""))
    }
    list(
      desc = substr(x, 1, loc - 1),
      levels = substring(x, loc + attr(loc, "match.length")) |>
        sub(pattern = "^:\\s*", replacement = "")
    )
  }

  # column types from the data itself
  types <- purrr::map_chr(data, \(x) class(x)[1])

  col_rows <- m$columns |>
    purrr::imap_chr(\(x, nm) {
      parts <- split_levels(x$info)
      sprintf(
        "| `%s` | %s | %s | %s |",
        nm,
        types[[nm]] %||% "",
        cell(parts$desc),
        cell(parts$levels)
      )
    })

  col_tbl <- c(
    "## Columns",
    "",
    "| Column | Type | Description | Levels |",
    "|---|---|---|---|",
    col_rows
  )

  out <- c(
    paste0("# ", title),
    "",
    paste(sections(m$table, drop = "name"), collapse = "\n\n"),
    "",
    paste(col_tbl, collapse = "\n"),
    "",
    paste(sections(m$methodology, drop = "creation"), collapse = "\n\n"),
    "",
    "---",
    "",
    paste0("_", clean(m$methodology$creation), "_")
  )

  writeLines(out, path)
}
