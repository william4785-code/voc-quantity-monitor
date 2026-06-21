# VOC Quantity Monitor

An R-based environmental monitoring workflow for calculating and tracking
volatile organic compound usage from inventory transactions and chemical
composition data.

> This repository contains a sanitized portfolio version. Company files,
> supplier names, internal locations, transaction records, and chemical master
> data are not included.

## Key Features

- Imports transaction workbooks from a configurable directory
- Reads a chemical composition and package-volume master file
- Automatically combines worksheets across multiple Excel files
- Matches inventory part numbers with regulated chemical compositions
- Calculates VOC and hazardous constituent quantities in kilograms
- Summarizes usage by operational location
- Tracks daily and cumulative VOC consumption
- Monitors progress toward a configurable usage threshold
- Estimates days remaining before the threshold is reached
- Visualizes VOC, toluene, xylene, benzene, and ethylbenzene trends
- Reports unmatched part numbers for data-quality review

## Calculation Logic

For each matched inventory transaction, chemical usage is calculated from:

```text
transaction quantity × package volume × chemical percentage
```

The workflow produces estimates for:

- Total volatile organic compounds (VOCs)
- Toluene
- Xylene
- Benzene
- Ethylbenzene

The unit conversion follows the assumptions used by the source chemical master
file. Confirm density and concentration conventions before adapting the
calculation to another dataset.

## Threshold Monitoring

The monitor compares cumulative VOC usage with `VOC_THRESHOLD_KG`. It estimates
the remaining days using the average daily increase over the latest
`ETA_LOOKBACK_DAYS`.

## Technology

- R
- Excel
- `readxl`
- `dplyr`, `tidyr`, `purrr`, and `stringr`
- `lubridate`
- `readr`
- `ggplot2`

## Project Structure

```text
.
├── scripts/
│   └── voc_quantity_monitor.R
├── .env.example
├── .gitignore
└── README.md
```

## Configuration

Set these environment variables before running the monitor:

```text
TRANSACTION_DATA_DIR
CHEMICAL_MASTER_FILE
INBOUND_TRANSACTION_TYPE
REPORT_LABEL
VOC_THRESHOLD_KG
ETA_LOOKBACK_DAYS
```

See `.env.example` for non-sensitive example values.

## Installation

```r
install.packages(c(
  "readxl", "dplyr", "janitor", "readr", "stringr",
  "lubridate", "ggplot2", "purrr", "tidyr", "forecast"
))
```

## Running the Monitor

After configuring the source files:

```r
source("scripts/voc_quantity_monitor.R", encoding = "UTF-8")
```

The transaction workbooks are expected to contain location, transaction date,
transaction type, part number, and quantity fields. The chemical master file
must provide package volume and chemical-percentage columns.

## Main Outputs

- Transaction-to-chemical match diagnostics
- Location-level chemical usage summaries
- Daily VOC usage trends
- Cumulative VOC threshold charts
- Estimated days remaining to the configured threshold
- Multi-chemical cumulative trend charts

## Data Privacy and Compliance

Do not commit real inventory files, chemical master workbooks, supplier
information, internal locations, or regulatory reports. This project supports
monitoring and analysis but does not replace formal environmental compliance
calculations or professional review.
