# Fast Facts data pipeline and lineage

This document describes the pipeline at the dataset and publishing-stage level. It focuses on why each stage exists, what crosses its boundary, and the grain of its outputs. For source URLs, refresh policies, and expected file layouts, see the [data source register](../Data/README.md). For operating instructions, see the [update runbook](UPDATE_RUNBOOK.md).

## Lineage at a glance

```mermaid
flowchart LR
  subgraph sources[Source snapshots]
    FF[Current and historical<br/>Fast Facts workbooks]
    NHE[NHE tables]
    MPS[Medicare program statistics<br/>and monthly enrollment]
    HHA[Home Health Agency tables]
    PREM[Part A premium fact sheets]
    MED[Medicaid Scorecard exports]
  end

  FF --> CORE[01 Standardize Fast Facts]
  CORE --> COREPQ[CMSFastFacts_SD_YYYY-MM.parquet]
  CORE --> RELEASE[fast-facts-release.yml]

  COREPQ --> PLUS[02 Enrich and reconcile]
  NHE --> PLUS
  MPS --> PLUS
  HHA --> PLUS
  PREM --> PLUS
  MED --> PLUS
  PLUS --> PLUSPQ[CMSFastFactsPlus_SD_YYYY-MM.parquet]

  PLUSPQ --> HEALTH[21 Health spending prep]
  PLUSPQ --> MEDICARE[22 Medicare prep]
  PLUSPQ --> COST[23 Cost-sharing prep]
  PLUSPQ --> PROVIDERS[24 Provider prep]
  PLUSPQ --> MEDICAID[25 Medicaid prep]
  PLUSPQ --> DICT[11 Data dictionary]

  HEALTH --> RDS[Five dashboard RDS bundles]
  MEDICARE --> RDS
  COST --> RDS
  PROVIDERS --> RDS
  MEDICAID --> RDS

  RDS --> QMD[fast-facts.qmd]
  RELEASE --> QMD
  QMD --> HTML[fast-facts.html]
  QMD --> CSV[downloads/*.csv]
  CSV --> HTML
  HTML --> PDF[Documents/CMSFastFacts_2026.pdf]
  DICT --> DICTPDF[CMSFastFacts_data-dictionary.pdf]

  VALIDATE{{97 Validation gate}} -. rebuilds and checks .-> CORE
  VALIDATE -. publishes only on success .-> PLUSPQ
  VALIDATE -. publishes only on success .-> RDS
```

`Scripts/31_render_views.R` is the end-to-end runner. It invokes the validation gate with publishing enabled, builds the dictionary, renders the dashboard, and prints the dashboard PDF.

## Canonical observation grain

Both Parquet datasets use the same canonical schema. Their grain is **one measured value for one program/topic/category/subcategory/provider type/metric/bound/period type/data year combination**.

The validator enforces uniqueness in the enriched dataset using this key:

```text
area + topic + category + sub_category + provider_type + metric + bound
     + period_type + data_year
```

`value` is the numeric measurement. `source`, `source_tab`, `source_origin`, and `release_date` carry lineage metadata, while `is_latest` identifies the latest data year within an area and topic. Dimension fields that do not apply to an observation may be missing.

## Stages

### 0. Register and stage source snapshots

**Purpose.** Keep the build reproducible and record where each local snapshot came from, how it should be refreshed, and which importer consumes it.

**Inputs.** [`Data/data-sources.csv`](../Data/data-sources.csv) plus the source files under `Data/`:

- current and historical CMS Fast Facts Excel workbooks;
- National Health Expenditure (NHE) tables ZIP;
- Medicare total, Original Medicare, Medicare Advantage, monthly enrollment, and Home Health Agency ZIPs;
- the project-created Part A reduced-premium CSV; and
- three Medicaid Scorecard CSV exports for Medicaid/CHIP, dual-eligible, and expansion-adult enrollment.

**Outputs.** Versioned or locally retained source snapshots available to the import scripts. This stage does not reshape observations.

**Grain.** One register row per logical source dataset. The files themselves retain their upstream grain until imported.

### 1. Standardize Fast Facts (`01_munge_fast-facts.R`)

**Purpose.** Convert differently shaped sheets from multiple Fast Facts editions into one historical, analysis-ready schema.

**Inputs.** The active workbook in `Data/fast_facts/` and archived workbooks below `Data/fast_facts/historic/`. Shared workbook parsers and normalization helpers live in `Scripts/99_functions.R`.

**Processing boundary.** The stage selects the latest workbook release in each release year, imports its supported sheets, normalizes names and units, and keeps the newest release when the same observation appears in multiple workbooks.

**Outputs.**

- `Dataout/CMSFastFacts_SD_YYYY-MM.parquet`, the Fast Facts-only canonical observations;
- `Dataout/fast-facts-release.yml`, the release subtitle used by Quarto.

**Grain.** One canonical observation as defined above. Duplicate workbook releases are resolved using `topic`, `area`, `category`, `sub_category`, `metric`, `bound`, `data_year`, and `release_date`; the YAML has one release-level subtitle.

### 2. Enrich and reconcile (`02_munge_addtl-sources.R`)

**Purpose.** Extend historical trends, fill gaps, and substitute preferred sources where Fast Facts alone is incomplete or would double-count.

**Inputs.** The Fast Facts-only Parquet plus all supplemental sources listed in stage 0.

**Processing boundary.** Supplemental importers map every source into the canonical schema. Their main contributions are:

- NHE Table 19 spending by type;
- Medicare enrollment history from program statistics and the monthly enrollment extract;
- combined Parts A and/or B Home Health Agency persons served and payments;
- reduced Part A premiums for 2021–2022; and
- Medicaid/CHIP subgroup enrollment history from Scorecard exports.

Supplemental observations replace Fast Facts observations that share `area`, `sub_category`, and `data_year`; all remaining rows are appended. This replacement rule is intentionally broader than the full canonical key and should be reviewed when a new supplemental series is added.

**Output.** `Dataout/CMSFastFactsPlus_SD_YYYY-MM.parquet`, the canonical dataset used by all downstream products.

**Grain.** One canonical observation. Unlike the Fast Facts-only file, the enriched output is required to be unique on the full canonical key.

### 3. Prepare dashboard datasets (`21`–`25` scripts)

**Purpose.** Turn the reusable canonical data into small, presentation-ready datasets so the Quarto document mainly renders rather than performs business transformations.

**Input.** The most recent `CMSFastFactsPlus_SD_YYYY-MM.parquet` found in `Dataout/`.

**Outputs and grains.** Each script writes one named list as an RDS bundle. Bundles also contain formatted headline values, reporting-year labels, plot labels/colors, and source footnotes.

| Script and bundle | What it prepares | Principal dataframe grain |
| --- | --- | --- |
| `21_prep_health-spending.R` → `health_spending.rds` | NHE totals, GDP share, per-capita trend, spending sources, insurance spending, and federal program spending | Annual NHE observation for trends; otherwise one latest-period spending category or subcategory. The GDP-share display also creates one complementary “Other” row. |
| `22_prep_medicare-utilization.R` → `medicare.rds` | Enrollment/utilization headlines, Original Medicare versus Medicare Advantage trends, aged/disabled trends, service utilization and payments, and Part D trends | One year × enrollment group or Part D measure; service comparison is one latest-period service category with `persons_served` and `payments` pivoted into columns. |
| `23_prep_medicare-cost-sharing.R` → `cost_sharing.rds` | Premium, coinsurance, deductible, and out-of-pocket trends | One year × cost-sharing item/bound, split into four plot-specific dataframes. |
| `24_prep_medicare-providers.R` → `providers.rds` | Provider headlines, institutional/non-institutional/DMEPOS categories, and a hospital subset | One latest-period provider type × category; the hospital subset is one hospital subcategory. |
| `25_prep_medicaid.R` → `medicaid.rds` | Enrollment/expenditure headlines, total and subgroup enrollment trends, and expenditure by service | One year × enrollment subgroup for trends; one latest-period service subcategory for expenditures. |

### 4. Validate and publish (`97_validate_data.R`)

**Purpose.** Prevent a malformed or surprising refresh from replacing published build products.

**Inputs.** The source register, staged source files, existing `Dataout/` baselines, and the stage 1–3 scripts.

**Processing boundary.** Validation rebuilds both Parquet files and all five RDS bundles in a temporary directory. It checks required inputs and layouts, canonical columns and key uniqueness, valid years/values/period types, required chart series, chart-point uniqueness, trend coverage, NHE reconciliation, and changes from the previous build. Large changes and coverage gaps are reported as warnings; structural failures are errors.

**Outputs.** `validation-report.md` plus candidate build products. With `publish = TRUE`, candidate Parquet and RDS files are copied to `Dataout/` only when there are no validation errors.

**Grain.** Checks operate at source-file, canonical-observation, chart-series, and individual chart-point levels. This is a quality gate; it does not define a new business dataset.

Running `Rscript Scripts/97_validate_data.R` validates without publishing. The end-to-end runner calls `validate_refresh(publish = TRUE)`.

### 5. Build the data dictionary (`11_build_dictionary.R`)

**Purpose.** Document the enriched canonical dataset for analysts and data consumers.

**Input.** The most recent enriched Parquet file.

**Output.** `Documents/CMSFastFacts_data-dictionary.pdf`. A temporary HTML report is created during printing and then removed.

**Grain.** One document describing the dataset as a whole, with column-level definitions and sampled categorical values.

### 6. Render dashboard and release artifacts (`fast-facts.qmd` and `31_render_views.R`)

**Purpose.** Assemble the five dashboard bundles into the public interactive dashboard and printable release.

**Inputs.** All `.rds` files in `Dataout/`, `Dataout/fast-facts-release.yml`, shared functions/colors, styles, logo assets, and the Quarto source.

**Outputs.**

- `fast-facts.html`, the interactive dashboard;
- `Documents/CMSFastFacts_2026.pdf`, the Chrome-printed dashboard;
- the data dictionary PDF from stage 5.

**Grain.** One release containing five subject-area dashboard pages: Health Spending, Medicare Enrollment & Utilization, Medicare Cost Sharing, Medicare Providers, and Medicaid.

### 7. Export public chart data (`fast-facts.qmd`)

**Purpose.** Give dashboard users CSV versions of the data behind individual visualizations.

**Inputs.** Selected dataframes from the five RDS bundles.

**Outputs.** Chart-specific files in `downloads/*.csv`, packaged as dashboard resources. `export_download()` retains applicable public fields, removes display-only annotations, and standardizes filenames.

**Grain.** The same chart-point grain as the selected dashboard dataframe: generally year × series for trends or latest period × category for comparisons.

## Build entry points

| Command | Effect |
| --- | --- |
| `Rscript Scripts/97_validate_data.R` | Rebuild and validate in temporary storage; write a report; do not publish candidate outputs. |
| `Rscript Scripts/31_render_views.R` | Validate, publish successful Parquet/RDS outputs, build the dictionary, render HTML, and print the dashboard PDF. |
| `quarto render fast-facts.qmd` | Render from existing RDS/YAML/download artifacts only; it does not run the upstream data pipeline. |

Shared code in `Scripts/99_functions.R` supplies import, normalization, formatting, and download-export helpers. `Scripts/98_color_system.R` supplies presentation metadata and does not change data lineage.
