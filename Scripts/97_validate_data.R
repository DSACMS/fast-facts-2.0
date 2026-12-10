# Validate a refresh with the same preparation scripts used by the dashboard.
# Run from the repository root with Rscript Scripts/97_validate_data.R.

#' Build readable observation keys
#'
#' Optional fields can be missing. The resulting keys are used to match rows
#' across builds and identify observations in the report.
#'
#' @param data A data frame of observations.
#' @param keys Character vector of identifying column names in display order.
#' @return A character vector with one key per row.
validation_series <- function(data, keys) {
  parts <- lapply(data[keys], function(column) {
    ifelse(is.na(column), "<missing>", as.character(column))
  })
  do.call(paste, c(unname(parts), sep = " / "))
}

#' Compare observations with a previous build
#'
#' Report matched, added, and removed rows. Flag large relative value changes
#' among matched rows. Exclude keys that occur more than once in either build.
#'
#' @param old A data frame from the previous build.
#' @param new A data frame from the candidate build.
#' @param keys Character vector of columns used to match observations.
#' @param measures Character vector of numeric columns to compare.
#' @param report Callback accepting a severity, scope, and message.
#' @param label Scope to display alongside findings.
#' @param threshold Minimum absolute relative change to flag, expressed as a
#'   fraction of the previous value. Defaults to 0.20.
#' @return Called for its side effect of recording findings.
compare_values <- function(old, new, keys, measures, report, label,
                           threshold = 0.20) {
  if (!all(c(keys, measures) %in% names(old))) {
    report("WARN", label, "Previous data lack columns needed for comparison.")
    return(invisible(NULL))
  }
  old_key <- validation_series(old, keys)
  new_key <- validation_series(new, keys)
  duplicates <- union(unique(old_key[duplicated(old_key)]),
                      unique(new_key[duplicated(new_key)]))
  if (length(duplicates)) {
    report("WARN", label, paste("Excluded ambiguous keys from comparison.",
                               paste(head(duplicates, 5), collapse = "; ")))
    old <- old[!old_key %in% duplicates, , drop = FALSE]
    new <- new[!new_key %in% duplicates, , drop = FALSE]
    old_key <- old_key[!old_key %in% duplicates]
    new_key <- new_key[!new_key %in% duplicates]
  }
  previous <- match(new_key, old_key)
  report("INFO", label, sprintf(
    "%d matched, %d added, %d removed. %s",
    sum(!is.na(previous)), sum(is.na(previous)), sum(!old_key %in% new_key),
    paste(c(
      if (anyNA(previous)) paste("Added:", paste(head(new_key[is.na(previous)], 3), collapse = "; ")),
      if (any(!old_key %in% new_key)) paste("Removed:", paste(head(old_key[!old_key %in% new_key], 3), collapse = "; "))
    ), collapse = ". ")
  ))
  changes <- character()
  for (measure in measures) {
    prior <- old[[measure]][previous]
    current <- new[[measure]]
    if (!is.numeric(prior) || !is.numeric(current)) next
    relative <- abs(current - prior) / abs(prior)
    flagged <- which(!is.na(relative) & relative >= threshold)
    if (length(flagged)) {
      changes <- c(changes, sprintf(
        "%s (%s): %s to %s", new_key[flagged], measure,
        format(prior[flagged], trim = TRUE),
        format(current[flagged], trim = TRUE)
      ))
    }
  }
  if (length(changes)) {
    report("WARN", label, sprintf(
      "%d overlapping values changed by at least %g%%. %s",
      length(changes), threshold * 100, paste(head(changes, 5), collapse = "; ")
    ))
  }
}

#' Validate a Fast Facts data refresh
#'
#' Run from the repository root. Check registered source files, run the
#' production preparation scripts in a temporary workspace, and verify the
#' resulting Parquet and chart datasets. When baselines are available, compare
#' refreshed sources with Git HEAD and rebuilt data with existing data outputs.
#'
#' @param publish Logical. Copy validated Parquet and RDS outputs into
#'   `Dataout/` if there are no errors. Defaults to `FALSE`.
#' @param report_path Path for the Markdown report, relative to the repository
#'   root unless absolute.
#' @return Invisibly returns `NULL` on success. Prints a console summary and
#'   writes the report before raising an error if validation fails.
validate_refresh <- function(publish = FALSE, report_path = "validation-report.md") {
  root <- normalizePath(".")
  if (!file.exists("fast-facts.qmd")) stop("Run validation from the repository root.")
  stage <- tempfile("fast-facts-validation-")
  dir.create(stage)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)

  # Collect findings from every stage in the same report.
  findings <- list()
  report <- function(level, scope, message) {
    findings[[length(findings) + 1L]] <<- c(level, scope, message)
  }
  check <- function(scope, condition, failure, success = NULL) {
    if (!isTRUE(condition)) report("ERROR", scope, failure)
    else if (!is.null(success)) report("PASS", scope, success)
    isTRUE(condition)
  }
  has_errors <- function() any(vapply(findings, function(x) x[1] == "ERROR", TRUE))
  inspect <- function(scope, fn) {
    tryCatch(withCallingHandlers(fn(), warning = function(w) {
      report("WARN", scope, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) report("ERROR", scope, conditionMessage(e)))
  }
  finish <- function() {
    levels <- vapply(findings, function(x) x[1], "")
    summary <- sprintf(
      "%d errors, %d warnings, %d checks passed",
      sum(levels == "ERROR"), sum(levels == "WARN"), sum(levels == "PASS")
    )
    details <- vapply(findings, function(x) {
      message <- gsub("[\r\n]+", " ", x[3])
      message <- gsub("&", "&amp;", message, fixed = TRUE)
      message <- gsub("<", "&lt;", message, fixed = TRUE)
      message <- gsub(">", "&gt;", message, fixed = TRUE)
      paste0("- **", x[1], " — ", x[2], "** — ", message)
    }, "")
    writeLines(c("# Fast Facts data validation", "", summary, "", details), report_path)
    message("Fast Facts validation: ", summary, ". Report: ", report_path)
    for (finding in findings[levels == "ERROR"]) {
      message("  ", finding[2], ": ", finding[3])
    }
    if (has_errors()) stop("Fast Facts data validation failed.", call. = FALSE)
    invisible(NULL)
  }

  inspect("Input register", function() {
    register <- read.csv("Data/data-sources.csv", stringsAsFactors = FALSE)
    git <- Sys.which("git")
    # Resolve baseline files by source ID so renaming a file preserves the
    # comparison with the previous edition.
    baseline <- if (nzchar(git)) suppressWarnings(system2(
      git, c("show", "HEAD:Data/data-sources.csv"), stdout = TRUE, stderr = FALSE
    ))
    old_register <- if (length(baseline)) read.csv(text = baseline)
    ids <- c("fast_facts_current", "fast_facts_historical", "nhe_tables",
             "medicare_hha", "medicare_monthly_enrollment")
    stopifnot(!anyDuplicated(register$source_id), all(ids %in% register$source_id))
    for (i in seq_len(nrow(register))) {
      id <- register$source_id[i]
      path <- register$local_path[i]
      files <- Sys.glob(path)
      files <- files[file.exists(files) & !dir.exists(files)]
      if (!check(id, length(files) > 0, paste("Missing", path),
                 paste(length(files), "file(s) present at", path))) next
      if (register$refresh_policy[i] != "refresh") next
      if (!nzchar(git)) {
        report("INFO", id, "Git unavailable for source comparison.")
        next
      }
      old_path <- old_register$local_path[match(id, old_register$source_id)]
      if (length(old_path) != 1L || is.na(old_path)) old_path <- path
      committed <- suppressWarnings(system2(
        git, c("rev-parse", "--verify", shQuote(paste0("HEAD:", old_path))),
        stdout = TRUE, stderr = FALSE
      ))
      current <- system2(git, c("hash-object", "--", shQuote(path)), stdout = TRUE)
      status <- if (length(committed) == 1L && identical(committed, current)) {
        "Matches the checked-in file at HEAD."
      } else if (length(committed) == 1L) {
        paste("Contents differ from the checked-in file at HEAD:", old_path)
      } else {
        "This path has no baseline at HEAD. Review the new filename and reporting period."
      }
      report("INFO", id, status)
    }
    active <- list.files("Data/fast_facts", "[.]xlsx$", full.names = TRUE)
    active <- active[!startsWith(basename(active), "~$")]
    workbook <- register$local_path[match("fast_facts_current", register$source_id)]
    check("Current workbook", identical(active, workbook),
          "Keep exactly one active workbook at the path recorded in the register.")
    nhe <- list.files("Data/cms_gov", "nhe.*tables.zip", full.names = TRUE)
    check("NHE ZIP", identical(nhe, register$local_path[
      match("nhe_tables", register$source_id)
    ]), "Keep exactly one matching NHE ZIP at the path recorded in the register.")
    hha <- register$local_path[match("medicare_hha", register$source_id)]
    check("Home Health Agency ZIP", identical(hha, paste0(
      "Data/data_cms_gov/", "CMS Program Statistics - Medicare Home Health Agency.zip"
    )), "Use the Home Health Agency filename expected by the importer.")
    if (has_errors()) return(NULL)
    validate_refresh_inputs(register, workbook, nhe, hha, stage, check, inspect)
  })
  if (has_errors()) return(finish())

  # The preparation scripts use repository-relative paths. Link the input and
  # script directories, and give the candidate build its own Dataout directory.
  for (folder in c("Data", "Scripts")) {
    if (!file.symlink(file.path(root, folder), file.path(stage, folder))) {
      report("ERROR", "Staging", paste("Could not link", folder, "into the temporary build."))
    }
  }
  dir.create(file.path(stage, "Dataout"))
  if (has_errors()) return(finish())

  scripts <- c(
    "01_munge_fast-facts.R", "02_munge_addtl-sources.R",
    "21_prep_health-spending.R", "22_prep_medicare-utilization.R",
    "23_prep_medicare-cost-sharing.R", "24_prep_medicare-providers.R",
    "25_prep_medicaid.R"
  )
  for (script in scripts) {
    inspect(script, function() {
      # Run each step in a fresh R session and attribute any warnings to its script.
      result <- callr::r(function(script, stage) {
        setwd(stage)
        warnings <- character()
        error <- tryCatch(withCallingHandlers({
          source(file.path("Scripts", script))
          NULL
        }, warning = function(w) {
          warnings <<- c(warnings, conditionMessage(w))
          invokeRestart("muffleWarning")
        }), error = conditionMessage)
        list(error = error, warnings = unique(warnings))
      }, args = list(script, stage), user_profile = FALSE)
      for (warning in result$warnings) report("WARN", script, warning)
      if (is.null(result$error)) report("PASS", script, "Preparation completed.")
      else report("ERROR", script, result$error)
    })
    # Both imports are prerequisites. The chart preparation steps are independent
    # once the imports pass, so each can report its own failure.
    if (has_errors() && script %in% scripts[1:2]) return(finish())
  }
  candidate <- file.path(stage, "Dataout")
  inspect("Structured datasets", function() {
    validate_parquet(candidate, check, report)
  })
  inspect("Dashboard datasets", function() {
    validate_charts(candidate, check, report, inspect)
  })
  if (publish && !has_errors()) {
    files <- list.files(candidate, full.names = TRUE)
    check("Build outputs", all(file.copy(files, "Dataout", overwrite = TRUE)),
          "Could not copy all validated data into Dataout.",
          "Validated data copied into Dataout.")
  }
  finish()
}

#' Check the files eligible for refresh
#'
#' Check workbook release dates, required sheets and parsed observations,
#' NHE Table 19 membership, the Home Health Agency import range, and the
#' national annual Medicare enrollment extract.
#'
#' @param register Data frame loaded from `Data/data-sources.csv`.
#' @param workbook Path to the active Fast Facts workbook.
#' @param nhe Path to the National Health Expenditure tables ZIP.
#' @param hha Path to the Home Health Agency ZIP.
#' @param stage Temporary directory for extracting Home Health Agency files.
#' @param check Callback accepting a scope, condition, failure message, and
#'   optional success message. Returns whether the condition passed.
#' @param inspect Callback accepting a scope and a zero-argument function.
#'   Records warnings and errors raised by that function.
#' @return Called for its side effect of recording findings.
validate_refresh_inputs <- function(register, workbook, nhe, hha, stage,
                                    check, inspect) {
  inspect("Fast Facts workbook", function() {
    helpers <- new.env()
    suppressPackageStartupMessages(sys.source("Scripts/99_functions.R", helpers))
    files <- Sys.glob("Data/fast_facts/historic/*.xlsx")
    files <- c(workbook, files[!startsWith(basename(files), "~$")])
    releases <- helpers$gen_release_dt(data.frame(source = basename(files)))$release_date
    check("Workbook release dates", all(!is.na(releases)) &&
            !anyDuplicated(releases) && releases[1] == max(releases),
          "Workbook filenames must resolve to unique dates with the active workbook newest.",
          paste("Active release date:", releases[1]))
    sheets <- c(
      "Populations", "Deductibles, Coins, Premiums", "Medicare Utilization",
      "Medicare Part D", "Institutional Providers", "NonInstitutional Providers",
      "DMEPOS Providers", "NHE", "CMS Financial Data", "Medicaid & CHIP Expenditures"
    )
    missing <- setdiff(sheets, readxl::excel_sheets(workbook))
    if (check("Current workbook sheets", !length(missing),
              paste("Missing sheets:", paste(missing, collapse = ", ")),
              "All dashboard source sheets are present.")) {
      parsed <- suppressMessages(helpers$import_fast_facts(workbook))
      missing <- setdiff(sheets, parsed$source_tab)
      check("Current workbook parser", !length(missing) &&
              all(is.finite(parsed$value)) && all(!is.na(parsed$data_year)),
            paste("Check for empty sheets, missing years or nonnumeric values.",
                  "Empty sheets:", paste(missing, collapse = ", ")),
            paste(nrow(parsed), "observations with numeric values and years."))
    }
  })
  inspect("NHE Table 19", function() {
    members <- utils::unzip(nhe, list = TRUE)$Name
    check("NHE Table 19", sum(grepl("^Table 19.*[.]xlsx$", basename(members))) == 1L,
          "Expected one Table 19 workbook in the ZIP.")
  })
  inspect("Home Health Agency", function() {
    members <- utils::unzip(hha, list = TRUE)$Name
    nested <- grep("^MDCR.*[.]zip$", basename(members))
    if (!check("Home Health Agency ZIP", length(nested) == 1L,
               "Expected one nested MDCR ZIP.")) return(NULL)
    nested <- utils::unzip(hha, files = members[nested], exdir = stage, junkpaths = TRUE)
    members <- utils::unzip(nested, list = TRUE)$Name
    match <- grepl("^MDCR HHA_CPS_07UHH_.*[.]xlsx$", basename(members))
    if (!check("Home Health Agency workbook", sum(match) == 1L,
               "Expected one MDCR HHA_CPS_07UHH workbook.")) return(NULL)
    path <- utils::unzip(nested, files = members[match], exdir = stage, junkpaths = TRUE)
    raw <- suppressMessages(readxl::read_xlsx(
      path, sheet = "MDCR HHA 1_CPS_07UHH", range = readxl::cell_limits(c(4, 1), c(NA, 11))
    ))
    columns <- c("Type of Entitlement and Calendar Year",
                 "Total Persons With Utilization", "Total Program Payments")
    if (!check("Home Health Agency columns", all(columns %in% names(raw)),
               "The worksheet is missing year, persons served, or payments.")) return(NULL)
    labels <- raw[[columns[1]]]
    header <- which(labels == "All Beneficiaries")
    if (!check("Home Health Agency population", length(header) == 1L,
               "Expected one All Beneficiaries section.")) return(NULL)
    rows <- seq_along(labels)
    # Scan to the next beneficiary section to detect years beyond the fixed
    # import range. A4 is the header, so row 8 in raw corresponds to Excel row 12.
    section_end <- which(rows > header & !is.na(labels) & grepl("Beneficiaries", labels))
    end <- if (length(section_end)) min(section_end) else length(rows) + 1L
    rows <- which(rows > header & rows < end & grepl("^[0-9]{4}$", labels))
    years <- as.integer(labels[rows])
    check("Home Health Agency import range", length(rows) > 0 && all(rows <= 8) &&
            all(diff(years) == 1) &&
            all(vapply(raw[rows, columns[-1], drop = FALSE], function(col) {
              is.numeric(col) && all(is.finite(col) & col > 0)
            }, TRUE)),
          "All Beneficiaries years and both measures must fit A4:K12. Check for truncated years, gaps, or invalid values.",
          paste("Combined beneficiary data cover", paste(range(years), collapse = "–")))
  })
  inspect("Medicare Monthly Enrollment", function() {
    path <- register$local_path[register$source_id == "medicare_monthly_enrollment"]
    members <- utils::unzip(path, list = TRUE)$Name
    if (!check("Medicare Monthly Enrollment ZIP", length(members) == 1 &&
               grepl("[.]csv$", members[1], ignore.case = TRUE),
               "Expected a ZIP with exactly one CSV.")) return(NULL)
    data <- readr::read_csv(path, name_repair = janitor::make_clean_names,
                            show_col_types = FALSE)
    counts <- c("orgnl_mdcr_benes", "ma_and_oth_benes", "aged_tot_benes", "dsbld_tot_benes")
    required <- c("year", "month", "bene_geo_lvl", counts)
    if (!check("Medicare Monthly Enrollment columns", all(required %in% names(data)),
               paste("Missing:", paste(setdiff(required, names(data)), collapse = ", ")))) {
      return(NULL)
    }
    check("Medicare Monthly Enrollment records", nrow(data) > 0 &&
            !nrow(readr::problems(data)) && all(data$month == "Year") &&
            all(data$bene_geo_lvl == "National") && is.numeric(data$year) &&
            all(is.finite(data$year) & data$year == floor(data$year)) &&
            min(data$year) == 2013 && all(diff(sort(data$year)) == 1) &&
            all(vapply(data[counts], function(col) {
              is.numeric(col) && all(is.finite(col) & col > 0 & col == floor(col))
            }, TRUE)),
          "Expected one national annual row per year from 2013 and four positive integer counts.",
          paste("National annual data cover", paste(range(data$year), collapse = "–")))
    check("Medicare Monthly Enrollment filename", grepl(
      "^Medicare_Monthly_Enrollment_[A-Za-z]{3}_[0-9]{4}[.]zip$", basename(path)
    ) && !is.na(lubridate::my(sub("^.*Enrollment_(.*)[.]zip$", "\\1", basename(path)))),
    "Expected Medicare_Monthly_Enrollment_Mon_YYYY.zip with a valid month.")
  })
}

#' Validate structured and supplemented observations
#'
#' Check the required schema and values in both Parquet datasets. Check for
#' duplicate dashboard observations and verify the NHE reporting period. Compare
#' each topic with the latest existing Parquet of the same type.
#'
#' @param candidate Directory containing the newly built Parquet files.
#' @inheritParams validate_refresh_inputs
#' @inheritParams compare_values
#' @return Called for its side effect of recording findings.
validate_parquet <- function(candidate, check, report) {
  keys <- c("area", "topic", "category", "sub_category", "provider_type",
            "metric", "bound", "period_type", "data_year")
  required <- c(keys, "value", "source", "source_tab", "source_origin",
                "release_date", "is_latest")
  for (stem in c("CMSFastFacts_SD_", "CMSFastFactsPlus_SD_")) {
    pattern <- paste0("^", stem, "[0-9]{4}-[0-9]{2}[.]parquet$")
    paths <- list.files(candidate, pattern, full.names = TRUE)
    if (!check(stem, length(paths) == 1, "Expected one newly built Parquet file.")) next
    data <- arrow::read_parquet(paths)
    if (!check(stem, nrow(data) > 0 && all(required %in% names(data)),
               "Missing canonical columns or observations.")) next
    check(stem, is.numeric(data$data_year) && is.numeric(data$value) &&
            all(is.finite(data$data_year) & data$data_year == floor(data$data_year)) &&
            all(is.finite(data$value) & data$value >= 0) &&
            all(!is.na(data$source) & nzchar(data$source)) &&
            all(data$period_type %in% c("CY", "FY", "point-in-time")),
          "Invalid observation year, value, source, or period type.",
          paste(nrow(data), "canonical observations."))
    duplicate_keys <- unique(validation_series(data, keys)[duplicated(data[keys])])
    if (stem == "CMSFastFactsPlus_SD_") {
      check(stem, !length(duplicate_keys), paste(
        "Duplicate observations in dashboard data:", paste(head(duplicate_keys, 5), collapse = "; ")
      ))
      nhe <- data[which(data$category == "National Health Expenditures" &
                          data$is_latest), ]
      total <- nhe[nhe$sub_category == "Total", ]
      sources <- nhe[which(nhe$source_tab == "Table 19"), ]
      if (check("NHE reporting period", nrow(total) == 1L && nrow(sources) == 5L &&
                all(sources$data_year == total$data_year &
                      sources$period_type == total$period_type),
                "Align the five Table 19 spending categories with the Fast Facts NHE total period.",
                "Table 19 and Fast Facts NHE use the same reporting period.")) {
        if (total$value <= 0 || abs(sum(sources$value) / total$value - 1) > 0.01) {
          report("WARN", "NHE reconciliation",
                 "Table 19 spending categories differ from the Fast Facts NHE total by over 1%. Check units and revisions.")
        }
      }
    }
    old <- list.files("Dataout", pattern, full.names = TRUE)
    if (!length(old)) {
      report("INFO", stem, "No prior Parquet is available.")
      next
    }
    previous <- arrow::read_parquet(tail(sort(old), 1))
    for (topic in union(unique(data$topic), unique(previous$topic))) {
      compare_values(previous[which(previous$topic == topic), ],
                     data[which(data$topic == topic), ], keys, "value",
                     report, paste(stem, topic))
    }
  }
}

#' Validate the datasets used by the Quarto dashboard
#'
#' Check summary labels, required series, plotting coordinates, unique points,
#' and trend coverage in the five RDS bundles. Compare chart observations and
#' summary labels with the previous bundles when present.
#'
#' @param candidate Directory containing the newly built RDS bundles.
#' @inheritParams validate_refresh_inputs
#' @inheritParams compare_values
#' @return Called for its side effect of recording findings.
validate_charts <- function(candidate, check, report, inspect) {
  # Names match the RDS objects used by fast-facts.qmd. Series counts are
  # minimums so an intentional new service or payer can appear in the report.
  charts <- list(
    health_spending = c(df_nhe_gdp_share = 1, df_nhe_pc = 1,
                        df_nhe_sources = 5, df_insurance = 6, df_spend = 7),
    medicare = c(df_medicare_trend = 2, df_medicare_ribbon = 1,
                 df_medicare_disagg_trend = 2, df_medicare_util = 6,
                 df_part_d_util = 2, df_part_d_exp = 2),
    cost_sharing = c(df_cs_premiums = 4, df_cs_coinsurance = 3,
                     df_cs_deductibles = 3, df_cs_outofpocket = 1),
    providers = c(df_provider_inst = 1, df_provider_noninst = 1,
                  df_providers_dmepos = 1, df_hospital_subset = 7),
    medicaid = c(df_medicaid_trend = 1, df_medicaid_disagg_trend = 3,
                 df_medicaid_exp_sub = 7)
  )
  expected_series <- list(
    df_nhe_sources = c("Out of pocket", "Health Insurance", "Investment",
                       "Other Third-Party\nPayers and Programs",
                       "Government Public\nHealth Activities"),
    df_medicare_trend = c("Original Medicare", "Medicare Advantage"),
    df_medicare_disagg_trend = c("Aged", "Disabled"),
    df_medicare_util = c("Inpatient Hospital", "Skilled Nursing Facility", "Hospice",
                         "Physician/DME", "Outpatient", "Home Health Agency"),
    df_part_d_util = c("Utilizers", "Prescription Drug Events"),
    df_part_d_exp = c("Benefit Payments", "Administrative Expenses"),
    df_medicaid_trend = "Total",
    df_medicaid_disagg_trend = c("Children", "Dual Eligible", "Medicaid Expansion Adults")
  )
  trends <- c("df_nhe_pc", "df_medicare_trend", "df_medicare_disagg_trend",
              "df_part_d_util", "df_part_d_exp", "df_medicaid_trend",
              "df_medicaid_disagg_trend", names(charts$cost_sharing))
  box_names <- list(
    health_spending = c("nhe_total", "health_insurance", "fed_spend"),
    medicare = paste0("medicare_", c("total_enrollment", "total_persons_served",
                                    "total_payments", "part_d_enrollment",
                                    "part_d_persons_served", "part_d_payments")),
    providers = c("Institutional", "Non-Institutional", "DMEPOS", "Lab"),
    medicaid = c("medicaid_enrollment", "medicaid_payments")
  )
  for (bundle in names(charts)) {
    inspect(bundle, function() {
      filename <- paste0(bundle, ".rds")
      data <- readRDS(file.path(candidate, filename))
      baseline <- file.path("Dataout", filename)
      previous <- if (file.exists(baseline)) readRDS(baseline) else list()
      if (!length(previous)) report("INFO", bundle, "No prior chart bundle is available.")
      for (field in c("bans", "years")) {
        keys <- box_names[[bundle]]
        if (field == "years" && bundle == "health_spending") {
          keys <- c("nhe_yr", "fed_spend_yr")
        }
        if (is.null(keys)) next
        values <- data[[field]][keys]
        valid <- check(paste(bundle, field), all(keys %in% names(data[[field]])) &&
                !anyDuplicated(names(data[[field]])) &&
                all(!is.na(values) & nzchar(values) & values != "NA"),
              "Expected one populated value per dashboard label.")
        if (valid && length(previous[[field]])) {
          before <- previous[[field]][keys]
          changed <- which(!is.na(before) & before != values)
          if (length(changed)) {
            report("INFO", paste(bundle, field), paste(sprintf(
              "%s: %s to %s", keys[changed], before[changed], values[changed]
            ), collapse = "; "))
          }
        }
      }
      for (name in names(charts[[bundle]])) {
        chart <- data[[name]]
        if (!check(name, is.data.frame(chart) && nrow(chart) > 0,
                   "Chart dataset is empty or missing.")) next
        metrics <- switch(name, df_medicare_util = c("persons_served", "payments"),
                          df_medicare_ribbon = c("ymin", "ymax"), "value")
        series_col <- if (name == "df_nhe_gdp_share" || !"sub_category" %in% names(chart)) {
          intersect("category", names(chart))
        } else "sub_category"
        if (!check(name, all(c("data_year", metrics) %in% names(chart)),
                   "Missing plotting columns.")) next
        keys <- c(intersect("category", names(chart)), series_col, "data_year")
        keys <- unique(keys)
        if (name %in% trends) keys <- c(series_col, "data_year")
        if (name == "df_spend") {
          # Spending labels include percentages that change each release.
          chart$sub_category <- sub(" \\([0-9.]+%\\)$", "", chart$sub_category)
          if (is.data.frame(previous[[name]])) {
            previous[[name]]$sub_category <- sub(
              " \\([0-9.]+%\\)$", "", previous[[name]]$sub_category
            )
            previous[[name]]$category <- sub(
              " \\(\\$[0-9,.]+[KMBT]?\\)$", "", previous[[name]]$category
            )
          }
          chart$category <- sub(" \\(\\$[0-9,.]+[KMBT]?\\)$", "", chart$category)
        }
        labels <- if (length(series_col)) chart[[series_col]] else rep(name, nrow(chart))
        missing <- setdiff(expected_series[[name]], labels)
        valid <- check(name, !length(missing) && !anyNA(labels) &&
                         length(unique(labels)) >= charts[[bundle]][[name]] &&
                         !anyDuplicated(chart[keys]) &&
                         all(vapply(chart[c("data_year", metrics)], function(col) {
                           is.numeric(col) && all(is.finite(col) & col >= 0)
                         }, TRUE)),
                       paste("Check for missing series, duplicate points or invalid coordinates.",
                             "Missing series:", paste(missing, collapse = ", ")),
                       sprintf("%d plotted observations, %d–%d.", nrow(chart),
                               min(chart$data_year), max(chart$data_year)))
        if (!valid) next
        if (name %in% trends) {
          for (series in unique(labels)) {
            rows <- which(labels == series)
            rows <- rows[order(chart$data_year[rows])]
            years <- chart$data_year[rows]
            values <- chart$value[rows]
            check(paste(name, series), length(rows) >= 2,
                  "A trend requires at least two years.")
            if (any(diff(years) > 1)) {
              report("WARN", name, paste("Gap in annual coverage for", series))
            }
            jumps <- which(diff(years) == 1 &
                             abs(diff(values)) / abs(head(values, -1)) >= 0.20)
            if (length(jumps)) report("WARN", name, paste(
              series, "changed at least 20% over one year ending in",
              paste(years[jumps + 1L], collapse = ", ")
            ))
          }
        }
        if (name == "df_nhe_gdp_share") {
          check(name, nrow(chart) == 2 && abs(sum(chart$value) - 1) < 1e-8,
                "GDP share and its complement must sum to one.")
        }
        if (name == "df_medicare_trend") {
          check(name, all(table(chart$data_year) == 2) && 2016 %in% chart$data_year,
                "Both enrollment series must be present each year. The chart labels use 2016.")
        }
        old <- previous[[name]]
        if (is.data.frame(old)) {
          compare_values(old, chart, keys, metrics, report, name)
          if (length(setdiff(keys, "data_year")) && !name %in% trends &&
              all(c(keys, metrics) %in% names(old))) {
            series_keys <- setdiff(keys, "data_year")
            old_keys <- validation_series(old, series_keys)
            new_keys <- validation_series(chart, series_keys)
            prior <- match(new_keys, old_keys)
            next_year <- which(chart$data_year == old$data_year[prior] + 1)
            removed <- setdiff(old_keys, new_keys)
            if (length(removed)) report("WARN", name, paste(
              "Chart categories no longer present:", paste(head(removed, 5), collapse = "; ")
            ))
            for (metric in metrics) {
              before <- old[[metric]][prior[next_year]]
              after <- chart[[metric]][next_year]
              jumps <- next_year[which(abs(after - before) / abs(before) >= 0.20)]
              if (length(jumps)) report("WARN", name, paste(
                metric, "changed at least 20% from the prior reporting year for",
                paste(head(new_keys[jumps], 5), collapse = "; ")
              ))
            }
          }
          if (nrow(old) && "data_year" %in% names(old) &&
              max(chart$data_year) < max(old$data_year, na.rm = TRUE)) {
            report("WARN", name, "Latest chart year moved backwards.")
          }
        }
      }
    })
  }
}

# Run automatically at the command line. The render runner sources this file
# and calls validate_refresh(publish = TRUE) before rendering.
if (sys.nframe() == 0L) {
  validate_refresh()
}
