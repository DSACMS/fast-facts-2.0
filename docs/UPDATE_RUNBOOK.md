# Fast Facts 2.0 data update runbook

Draft for the maintainer preparing a new dashboard edition. Use the [source register](../Data/data-sources.csv) for download pages, exact input paths, expected layouts, and refresh policies.

## 1. Set up the build

Work from the repository root on a branch for the update. Use the R version recorded in [renv.lock](../renv.lock) and make sure Quarto and Chrome or Chromium are available. The data dictionary and dashboard PDF steps use Chrome.

```sh
Rscript -e 'renv::restore()'
quarto --version
```

Check that the [historical Fast Facts workbooks](../Data/fast_facts/historic/README.md) are present. They are ignored by Git. If an edition is missing, use the project archive or contact OEDA/IPAG using the address in the inventory. When a [new Fast Facts Excel file](https://data.cms.gov/fact-sheet/cms-fast-facts) is available, store it in the [Fast Facts folder](../Data/fast_facts/) and move the prior version into to the [historical Fast Facts folder](../Data/fast_facts/historic/) for processing with the other historic files. 

Keep a copy of the prior dashboard or its release artifacts for comparison. Note the intended Fast Facts edition in your update notes.

## 2. Check and stage source files

| Input | What to check |
| --- | --- |
| CMS Fast Facts workbook | Download the new workbook when available. Move the outgoing workbook to `Data/fast_facts/historic/`. Put the new workbook in `Data/fast_facts/` and compare its sheets with the register. Check that `gen_release_dt()` in [Scripts/99_functions.R](../Scripts/99_functions.R) recognizes the new filename and returns the intended release month and year. |
| National Health Expenditure tables | Check the Historical page for a new tables ZIP. Confirm that it contains the Table 19 workbook and that the expected column and layout are present. Keep one ZIP matching the importer’s `nhe.*tables.zip` pattern in `Data/cms_gov/`. |
| Medicare Home Health Agency | Check for a newer edition of the Home Health Agency tables. Preserve the outer ZIP filename and nested layout in the register. Confirm that the import range still captures the intended calendar years, combined Parts A and/or B counts, and program payments. |

Record the edition or reporting period checked for each source and whether you replaced the file or retained the existing one. If you retain an older supplemental ZIP for reproducibility, store it outside the active input directories. Keep the Medicaid Scorecard exports and the other inputs marked `pinned` as listed in the register. If refreshing Medicare Monthly Enrollment, use a national annual extract and update its path in the register. Update the register if a path, source link, or expected layout changes.

Run the validator from the repository root before rendering:

```sh
Rscript Scripts/97_validate_data.R
```

Open `validation-report.md` after the command finishes. The validator checks the refreshed sources, confirms pinned files are present, and rebuilds the Parquet and chart data in a temporary directory. Errors return a nonzero exit status. Warnings flag potential changes for review, including value changes of 20% or more. Review added and removed observations and reporting years as well. The validator compares refreshed files with Git HEAD and compares rebuilt data with the existing `Dataout/` files. Run it before building or committing the refresh to retain those comparison points. The full dashboard runner runs the same checks before copying validated data to `Dataout/`.

## 3. Update plot alt text

Open the dashboard from step 3 and review every plot card across all five tabs. Each plot’s alt text lives in its Quarto chunk in [fast-facts.qmd](../fast-facts.qmd) under `#| fig-alt:`. Add alt text to new plot cards and revise existing descriptions when the displayed data or takeaway changes.

1. Ask your coding agent to use the repository’s [write_alt_text.md skill](../.codex/skills/fast-facts-workflow/write_alt_text.md) to review `fast-facts.qmd`. For a single plot, give it the chunk’s `label`.
2. Compare the suggested text with the rendered chart and its updated data. Start with the chart type, describe what it measures and how it groups the data, then give the main takeaway. Verify any years, units, values, or rankings mentioned. If the chart has a caption, use the alt text to add information the caption leaves out.

The local skill is based on [Emil Hvitfeldt’s Quarto alt-text workflow](https://emilhvitfeldt.com/post/claude-code-alt-text-quarto/).

## 4. Build the dashboard

The dashboard subtitle comes from `Dataout/fast-facts-release.yml`, which [Scripts/01_munge_fast-facts.R](../Scripts/01_munge_fast-facts.R) generates from the latest Fast Facts release date in the structured dataset. If producing the dashboard PDF through the runner, check the hard-coded PDF filename in [Scripts/31_render_views.R](../Scripts/31_render_views.R).

The chart-download chunk in `fast-facts.qmd` is disabled with `eval: false`. For a release with chart CSVs, enable the chunk for the build to regenerate files in `downloads/`. Review the mapping in [assets/download-buttons.html](../assets/download-buttons.html).

```sh
Rscript Scripts/31_render_views.R
```

The runner builds and validates both Parquet datasets and the five dashboard data bundles, generates the data dictionary PDF, renders the HTML, and attempts to print the dashboard PDF.

| Expected output | What to look for |
| --- | --- |
| Structured and supplemented datasets | `Dataout/CMSFastFacts_SD_YYYY-MM.parquet` and `Dataout/CMSFastFactsPlus_SD_YYYY-MM.parquet`. The suffix is the build month, which may differ from the source edition and its reporting periods. Downstream scripts select the latest matching filename. Check that the pair selected for this build is the intended one, especially when rebuilding an older edition. |
| Dashboard data | `health_spending.rds`, `medicare.rds`, `cost_sharing.rds`, `providers.rds`, and `medicaid.rds` in `Dataout/`. |
| Dashboard and downloads | `fast-facts.html`, its companion resources, and the chart CSVs if export was enabled. Preserve the relative paths between the HTML and its companion files when moving the dashboard. |
| PDFs | `Documents/CMSFastFacts_data-dictionary.pdf` and, when the print step succeeds, the dashboard PDF at the path configured in the runner. If the dashboard PDF is missing tabs, use the [manual capture workflow](../README.md#capturing-screenshots). |

If validation fails, use the report to identify the stage and check its source paths and schema against the register. If only the dictionary PDF step fails, you can render an HTML preview with `quarto render fast-facts.qmd` using the validated data already written by the runner.

## 5. Validate the update

- [ ] Compare the new structured and supplemented datasets with the prior build. Look for unexplained changes in row counts, duplicate observations, missing values, or missing source metadata. Review the differences by topic and reporting year.
- [ ] Open all five dashboard tabs and Notes. Spot-check at least one headline figure per tab against the source workbook or supplemental table. Confirm that each figure shows the correct reporting period and units.
- [ ] Spot-check the refreshed supplemental figures, including Table 19 spending and combined Home Health Agency figures if those files changed. For overlapping Medicare or Medicaid enrollment years, confirm which source supplies the displayed rows. The supplemental importer replaces Fast Facts rows when `area`, `sub_category`, and `data_year` match.
- [ ] Check the release subtitle, footnotes, and chart alt text for old years or values. Open chart downloads and compare a few rows with their charts, including every cost-sharing download link.
- [ ] Open each PDF being handed off and check that the expected content is present and readable.

## 6. Prepare the handoff

Record which inputs changed, their editions and reporting periods, any parser or definition changes, and the checks performed. Retain enough information to identify the exact input files and code revision used for the build. Follow the repository’s [release guidance](../README.md#development-and-software-delivery-lifecycle) for the review and approval process.

Confirm the delivery destination, required files, and reviewing role with the project team before publishing. Add those details here for the next update.
