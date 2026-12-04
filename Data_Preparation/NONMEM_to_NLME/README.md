# NONMEM to NLME Data Conversion (Long to Wide)

> **Disclaimer:** This script is provided **as-is** as an illustrative example for educational and reference purposes only. It is **not** a validated or supported Certara software product and was **not** developed under the Software Development Life Cycle (SDLC) and SOPs used for the `Certara.RsNLME` R package.
>
> The underlying `pivot_nonmem_wide()` function has been checked on tested sample datasets; however, the separated runner-script interface (`run_nonmem_to_nlme_conversion.R`) has not been separately QC'd. Users and organizations should review, verify, and govern this code in accordance with their own policies for example or third-party scripts. For validated software, note that the `Certara.RsNLME` R package itself follows Certara SOPs.

## Overview

In NONMEM datasets, multiple observation types (`DV`) and multiple dosing types (`AMT`) are typically stored in a **long** format distinguished by a compartment or dependent variable identifier column (such as `CMT` or `DVID`). NLME models commonly map separate dose and observation columns in a **wide** format (for example, `AMT1`, `AMT2`, `DV3`, `DV5`).

This example demonstrates how to convert a long-format NONMEM-ready CSV dataset into a wide-format CSV dataset for use with `Certara.RsNLME`, accompanied by a sample input dataset and its expected wide-format output so you can verify the workflow immediately.

## Files

- `run_nonmem_to_nlme_conversion.R` — User-editable runner script where you configure the input file name and pivot variable (`CMT` or `DVID`) and invoke `pivot_nonmem_wide()`.
- `pivot_nonmem_wide.R` — Defines the `pivot_nonmem_wide()` conversion function (authored by Alice R. Toms and Stephen Duffull).
- `PKPD_Data.csv` — Sample long-format NONMEM-style PK/PD input dataset.
- `PKPD_Data_wide.csv` — Reference wide-format output produced from `PKPD_Data.csv`.

## Prerequisites

### R Packages

`pivot_nonmem_wide()` loads the following packages:

- `dplyr`
- `tidyr`
- `magrittr`

### Input Dataset Requirements

- Input file must be in `.csv` format.
- **Required columns** (defaults shown; custom column names can be mapped via function arguments `id_var`, `cmt_var`, `amt_var`, `dv_var`):
  - `ID` — Subject identifier
  - `CMT` (or `DVID` via `cmt_var`) — Compartment / analyte / observation pivot variable
  - `AMT` — Dose amount
  - `DV` — Dependent variable (observation)
- **Optional columns:**
  - `RECN` — Record number (created automatically if absent)
  - `LNDV` — Log-transformed dependent variable (pass `lndv_var = "LNDV"` or your column name to pivot `LNDV` columns alongside `DV`)
- Additional columns (e.g., `TIME`, `MDV`, covariates such as `WT`, `AGE`, `SEX`) are retained automatically.

## Quick Start

1. Open R or RStudio and set your working directory to `Data_Preparation/NONMEM_to_NLME/`.
2. Inspect `run_nonmem_to_nlme_conversion.R` and verify (or edit) the input parameters:

   ```r
   fileName      <- "PKPD_Data" # CSV file name without the .csv extension
   pivotVariable <- "CMT"       # Typically "CMT" or "DVID"
   ```

3. Run the script:

   ```r
   source("run_nonmem_to_nlme_conversion.R")
   ```

4. The script writes `<fileName>_wide.csv` (e.g., `PKPD_Data_wide.csv`) to the working directory. Compare your output against the included reference `PKPD_Data_wide.csv` to confirm everything runs as expected before adapting `run_nonmem_to_nlme_conversion.R` to your own dataset.

## Custom Column Mapping

If your dataset uses non-default column names or includes log-transformed observations (`LNDV`), pass the optional arguments directly to `pivot_nonmem_wide()`:

```r
source("pivot_nonmem_wide.R")

pivot_nonmem_wide(
  dataFileIn   = file.path(getwd(), "my_data.csv"),
  dataFileName = "my_data",
  id_var       = "ID",
  cmt_var      = "DVID",
  amt_var      = "AMT",
  dv_var       = "DV",
  lndv_var     = "LNDV" # optional
)
```
