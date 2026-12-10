# Data sources

[Open the source register](data-sources.csv) to find a description of each dataset, its source page, local file, refresh policy, import script, and dashboard use. Paths in the register are relative to the repository root. The historical Fast Facts workbooks share one entry because they use the same importer and maintenance process. See the [historical workbook inventory](fast_facts/historic/README.md) for individual filenames.

## Refresh policies

| Policy | What to do |
| --- | --- |
| `refresh` | Check for a new edition when preparing a dashboard update. Review the format and reporting period before replacing the current input. |
| `pinned` | Keep the listed snapshot for historical use. A newer upstream release does not trigger a replacement. |
| `archive` | Retain earlier editions so historical trends can be rebuilt. The historical Fast Facts workbooks are stored locally and ignored by Git. |

## Import details that matter when updating

- The Fast Facts importer scans the current and historical workbook folders and reads release dates from filenames. Keep earlier workbooks in `fast_facts/historic/` and check that the new filename parses to the intended release date.
- Keep one National Health Expenditure tables ZIP in `cms_gov/` that matches the importer’s filename pattern. The Home Health Agency importer expects the exact outer ZIP filename in the register.
- Keep one file per measure in `medicaid_scorecard/`. The importer reads all files in that folder whose names contain `mac`. The Medicare Monthly Enrollment importer reads its path from the register and expects a national annual extract.
- When supplemental rows match Fast Facts on `area`, `sub_category`, and `data_year`, the supplemental import replaces those Fast Facts rows. This includes overlapping rows from Medicare Monthly Enrollment and the Medicaid Scorecard snapshots.

Update the register when an input path, source link, expected layout, or refresh policy changes. The URLs were carried forward from the repository’s source notes. Blank contact fields indicate that the repository does not record a contact.
