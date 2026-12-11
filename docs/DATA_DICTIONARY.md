# Data Dictionary for CMS Fast Facts

## Overview

The CMS Fast Facts includes summary information on total program enrollment, utilization, expenditures, as well as total number of Medicare providers, including physicians by specialty area.

This version of the CMS Fast Fact as a "standardized dataset", unifying the data structure from the 10+ Excel files so all the data can live in the same dataset. This makes it easier for analyst to work with the data for analysis and visualization purposes. Another change here as well as is this file contains historic data from CMS Fast Facts releases since 2020, not just the most recent release.

The most recent release (PDF and Excel) as well as methodology can be found on [Data.CMS.gov](https://data.cms.gov/fact-sheet/cms-fast-facts) and the open source source code on [GitHub](https://github.com/DSACMS/fast-facts-2.0)

## What's New in 2026

-   Medicare Populations, CY 2025
-   Medicaid & CHIP Populations, CY 2025
-   Medicare Deductibles, Coinsurance, Premiums, CY 2026
-   Original Medicare Persons Served and Payments by Type of Service, CY 2024
-   Medicare Part D Utilization and Expenditures, CY 2024
-   Medicaid & CHIP Payments by Type of Service, FY 2024
-   Medicare Institutional Providers, CY 2024
-   Medicare Non-Institutional Providers by Specialty, CY 2024
-   Medicare Durable Medical Equipment Prosthetics, Orthotics & Supplies (DMEPOS) Providers by Specialty, CY 2024
-   Medicare Prepaid Contracts, February 2026
-   National Health Expenditures, CY 2024
-   CMS Financial Data, FY 2025

## Columns

| Column | Type | Description | Levels |
|---|---|---|---|
| `area` | character | Various "programatic" buckets the data are sorted into. | (5): CMS \| Federal \| Medicaid & CHIP \| Medicare \| National |
| `topic` | character | Key topical segments of the reported CMS data. | (8): Cost Sharing \| Enrollment \| Expenditures \| Financial \| NHE \| Providers \| Staffing \| Utilization |
| `category` | character | Each topic is disaggregated into a number of different categories | (48): Emergency Medicine \| Pathology \| Part D \| Part B \| Anesthesiology \| Non-Physician Practitioners \| Part A and/or Part B \| Program Management, ... |
| `sub_category` | character | Finer disaggregations of `category` | (63): Out-of-Pocket Threshold \| Expansion Adult \| Religious Non-Medical \| Benefit Payments \| Total Health Care Fraud & Abuse Control Funding \| Coinsurance/Day (Days 61-90) \| Investment \| Disabled, ... |
| `provider_type` | character | For providers only, specifies their "type" | (4): DMEPOS \| Institutional \| Lab \| Non-Institutional |
| `metric` | character | Specifies what is being measured in `value` | (14): persons_served \| out_of_pocket \| count \| coinsurance \| rx_events \| enrollment \| payments \| premium, ... |
| `period_type` | character | Specifies whether the reporting `year` is a calendar year (CY) or fiscal year (FY) | (2): CY \| FY |
| `data_year` | numeric | The associated year for the reported `value`.  Due to reporting lags, the `data_year` may be one or more years prior to the CMS Fast Facts`release_date`. Each `topic` in a given release may cover one or more years. | 2008-2026 |
| `value` | numeric | The value associated with the reported `metric`. Values have been adjusted from the CMS Fast Facts Excel file into their correct units. For example, for the financial data (`topic == 'Financial'`), the data are reported in millions of USD. In the Excel file, the CHIP value is `19,457`; in this dataset, that number has been converted to the correct units, `19,457,000,000`  ((CALC)) |  |
| `bound` | character | Relevant for only Part B Premiums (`topic == "Cost Sharing"`): specifies whether the value is the Standard or Maximum value | (2): maximum \| standard |
| `source` | character | Identifies the CMS Fast Facts Excel file where the data was sourced from. When there were multiple releases within a given year, the lastest release from that year was used. |  |
| `source_tab` | character | Identifies specific sheet from the CMS Fast Facts Excel file where the data was sourced from. | (15): Medicare Part D \| Deductibles, Coins, Premiums \| MDCR ENROLL AB 15 \| Medicare Utilization \| MDCR ENROLL AB 9 \| Table 19 \| CMS Financial Data \| DMEPOS Providers, ... |
| `source_origin` | character | Identifies where the data originated from within CMS. | (15): CMS/Office of Financial Management \| CMS/Office of Enterprise Data & Analytics/Centers for Medicaid and CHIP Services \| CMS/Office of the Actuary \| Medicaid Budget and Expenditure System (MBES) Enrollment \| Centers for Medicare & Medicaid Services, Office of Enterprise Data and Analytics, CMS Chronic Conditions Data Warehouse. \| CMS/Office of Enterprise Data & Analytics \| Quarterly Enrollment Snapshots \| Centers for Medicare & Medicaid Services, Office of the Actuary, National Health Statistics Group., ... |
| `release_date` | Date | The month and year of the release (a data sorted in ISO format, `YYYY-MM-DD`), extracted from the CMS Fast Facts Excel file name. |  |
| `is_latest` | logical | Boolean that specifies if the reported value is from the latest reported year as this might be different across each `metric`. |  |

## Source Reference Information & Methodology (Apr 2026 Release)

**Populations**

_Medicare Enrollment_

The data reported in the Medicare Populations table come from CMS administrative enrollment data for beneficiaries enrolled in the Medicare program.  The data are sourced from the [CMS Chronic Conditions Data Warehouse (CCW)](https://www2.ccwdata.org/web/guest/home/), a database with 100% of Medicare enrollment and claims data. Additional historic data were sourced from [CMS Program Statistics](https://data.cms.gov/collection/cms-program-statistics) and [Medicare Monthly Enrollment Data](https://data.cms.gov/summary-statistics-on-beneficiary-enrollment/medicare-and-medicaid-reports/medicare-monthly-enrollment) on Data.CMS.gov.

The Medicare enrollment counts are determined using a person-year methodology. For each calendar year, total person-year counts are determined by summing the total number of months that each beneficiary is enrolled in Parts A and/or B during the year and dividing by 12. Using this methodology, a beneficiary’s partial-year enrollment may be counted in more than 1 category (i.e., entitlement type and health care delivery), where appropriate.

_Medicaid & CHIP Enrollment_

The Medicaid and Children’s Health Insurance Program (CHIP) enrollment counts come from the Medicaid & CHIP Scorecard.

-   The total and children counts are sourced from the [State Medicaid and CHIP Applications Eligibility Determinations, and Enrollment Data](https://data.medicaid.gov/dataset/6165f45b-ca93-5bb5-9d06-db29c692a360/data?conditions%5B0%5D%5Bproperty%5D=report_date&conditions%5B0%5D%5Bvalue%5D=2021-04-01&conditions%5B0%5D%5Boperator%5D=%3D&conditions%5B1%5D%5Bproperty%5D=preliminary_updated&conditions%5B1%5D%5Bvalue%5D=U&conditions%5B1%5D%5Boperator%5D=%3D).

-   The dual-eligible enrollment count are sourced from the MMCO Statistical & Analytic Reports: [Enrollment Snapshots of dual-eligible beneficiaries](https://www.cms.gov/Medicare-Medicaid-Coordination/Medicare-and-Medicaid-Coordination/Medicare-Medicaid-Coordination-Office/Analytics).

-   The adult expansion count are sourced from the Medicaid Budget and Expenditure System’s [Medicaid Enrollment – New Adult Group data](https://data.medicaid.gov/dataset/6c114b2c-cb83-559b-832f-4d8b06d6c1b9/data?conditions%5b0%5d%5bresource%5d=t&conditions%5b0%5d%5bproperty%5d=enrollment_month&conditions%5b0%5d%5bvalue%5d%5b0%5d=10&conditions%5b0%5d%5bvalue%5d%5b1%5d=11&conditions%5b0%5d%5bvalue%5d%5b2%5d=12&conditions%5b0%5d%5boperator%5d=in&conditions%5b1%5d%5bresource%5d=t&conditions%5b1%5d%5bproperty%5d=enrollment_year&conditions%5b1%5d%5bvalue%5d=2020&conditions%5b1%5d%5boperator%5d==).

-   Additional historic sub-population trend data sourced from the [Medicaid & CHIP Scorecard](https://www.medicaid.gov/state-overviews/scorecard/welcome)

**Medicare Deductibles, Coinsurance & Premiums**

The Medicare deductible, coinsurance and premiums information reported in this table are sourced from the following:
-   [Medicare Part A and Part B Costs](https://www.medicare.gov/basics/costs/medicare-costs)
-   [Medicare Part D Costs](https://www.medicare.gov/drug-coverage-part-d/costs-for-medicare-drug-coverage/)

**Medicare Utilization and Payments by Type of Service**

The counts and amounts in the table and charts are sourced from CMS administrative enrollment and claims data for fee-for-service beneficiaries enrolled in Medicare, available from the CCW database.

**Medicare Part D Utilization and Expenditures**

The utilization data (Utilizing Beneficiaries and Prescription Drug Events) for this table come from CMS administrative enrollment data for beneficiaries enrolled in the Medicare Part D program, available from the CCW database. The Part D expenditures data presented in the table are sourced from the [Medicare Trustees Report](https://www.cms.gov/oact/tr).

**Medicaid & CHIP Payments by Selected Type of Service**

The data presented in the table and chart come from the [Medicaid & CHIP Scorecard](https://www.medicaid.gov/state-overviews/scorecard/annual-medicaid-chip-expenditures/index.html). The Scorecard is sourced from the Medicaid Budget and Expenditure System/State Children's Health Insurance Program Budget and Expenditure System [(MBES/CBES)](https://www.medicaid.gov/medicaid/financial-management/state-expenditure-reporting-for-medicaid-chip/expenditure-reports-mbescbes/index.html).

**Medicare Institutional Providers**

The counts reported in this table are sourced from the [Provider of Services (POS)](https://data.cms.gov/provider-characteristics/hospitals-and-other-facilities/provider-of-services-file-hospital-non-hospital-facilities). The POS data contain characteristics of institutional providers, such as hospitals and other types of healthcare facilities.

**Medicare Non-Institutional Providers by Specialty**

The counts reported in this table come from Medicare fee-for-service Part B claims data, available from the CCW database, and represent professionals providing services to Original Medicare beneficiaries for all Part B non-institutional services (excluding DMEPOS services).

**Medicare Durable Medical Equipment, Prosthetics, Orthotics and Supplies (DMPOS) Providers by Specialty**

The counts reported in this table come from Medicare fee-for-service Part B claims data, available from the CCW database, and represent DMEPOS professionals providing services to Original Medicare beneficiaries for DMEPOS services.

**Medicare Prepaid Contracts**

The data for this table are sourced from the latest available [Monthly Contract and Enrollment Summary Report](https://www.cms.gov/Research-Statistics-Data-and-Systems/Statistics-Trends-and-Reports/MCRAdvPartDEnrolData/Monthly-Contract-and-Enrollment-Summary-Report).

**National Health Expenditures**

The data for this table are sourced from the [National Health Expenditure Accounts (NHEA)](https://www.cms.gov/research-statistics-data-and-systems/statistics-trends-and-reports/nationalhealthexpenddata/nationalhealthaccountshistorical), which are the official estimates of total health care spending in the United States.

**CMS Financial Data**

The data for this table are sourced from the [Budget Appendix](https://www.whitehouse.gov/omb/budget/appendix/) of the President’s Budget of the United States Government, prepared by the Office of Management and Budget.

---

_Dataset generated 2026-12-11_
