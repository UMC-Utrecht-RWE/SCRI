
# SCRI

<!-- badges: start -->

[![R-CMD-check](https://github.com/UMC-Utrecht-RWE/SCRI/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/UMC-Utrecht-RWE/SCRI/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

## SCRI: Self-Controlled Risk Interval analysis for repeated exposures

SCRI is an R package for performing Self-Controlled Risk Interval (SCRI) analyses. It supports flexible study designs with multiple reference dates, repeated exposures or doses, and configurable risk-window priorities.

The package provides an end-to-end workflow for:
- validating study inputs and window definitions,
- constructing analysis windows from exposure and reference dates,
- resolving overlapping or censored windows,
- matching outcome records to analysis windows,
- preparing analytical datasets,
- and estimating event counts, person-time, incidence rate ratios, and confidence intervals using conditional logistic regression.

### Core workflow

The main workflow is built around `scri()`, which combines the individual steps into a single analysis pipeline. For more fine-grained control, the workflow can be run step by step with:

- `construct_window()` — generate analysis windows from reference dates
- `wrangle_window()` — censor and resolve overlapping windows
- `add_records()` — link outcome records to analysis windows
- `scri()` — run the full validated SCRI pipeline

### Design highlights

- Supports repeated exposures and multiple reference dates
- Allows configurable window-priority rules for overlapping exposure windows
- Includes validation helpers for study populations, window metadata, and model names
- Uses explicit identifiers and outcome fields for clearer data handling
- Designed for reproducible, transparent SCRI analyses

### Getting started

See the package vignette and function documentation for a complete worked example and details on data requirements, window construction, and model configuration.

## SCCS design

The same pipeline can run a self-controlled case series (SCCS) with `design = "sccs"`. Instead of a fixed control window, the control time of each person is their observation period outside of the exposure windows:

- The **observation period** is taken from `start_followup_criteria` (latest date) and `end_followup_criteria` (earliest date); no extra input is needed.
- `window_metadata` holds only the **exposure windows** (e.g. `risk`). Before windows are constructed, `compute_control_windows()` clips them to each person's observation period and adds the person-specific windows `control_pre` and `control_post`. The result is an id-level metadata table that `construct_window()` accepts.
- Control time before and after exposure is **pooled** into a single `control` window, which is the default `reference_window`.
- The model is a conditional Poisson regression. Use `only_first_date = FALSE` to analyse recurrent events.

``` r
result <- scri(
  study_population = study_population,
  window_metadata = window_metadata, # exposure windows only
  records_table = records_table,
  reference_date_name = "covid_vaccine_1",
  start_followup_criteria = "op_start_date",
  end_followup_criteria = c("death_date", "general_end_fup"),
  only_first_date = FALSE,
  design = "sccs"
)
```

The SCCS design assumes that observation does not depend on the occurrence of the event.
