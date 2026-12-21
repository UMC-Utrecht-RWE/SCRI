# Plan: SCCS design support (`design = "sccs"`)

## Decisions (from user)
1. Observation period comes from the existing `start_followup_criteria` / `end_followup_criteria` columns.
2. A person may have multiple observation periods.
3. Selected via `scri(design = "sccs")` (default `"scri"`), no separate function.
4. Optional pre-exposure window.
5. `design = "sccs"` with `only_first_date = TRUE` emits a warning.

## Open assumptions (confirm or correct)
- **Multiple periods representation**: `study_population` has one row per (id, observation period). A derived `obs_period_id` (row order within `id`) is added internally. Current code assumes one row per `id` (merges by `id` in `construct_window()`), so keys must change to `c("id", "obs_period_id")`.
- **Vector criteria**: observation start = latest of `start_followup_criteria` per row; end = earliest of `end_followup_criteria` per row (same min-ignoring-NA logic as `wrangle_window()`).
- **Window metadata for SCCS** defines only the *risk* windows (offsets from the reference date). Control (baseline) windows are derived, not user supplied.
- Window offsets: keep existing semantics (`start = ref + start_window`, `end = start + length_window`).

## Steps

### 1. Input validation (`R/validation_functions.R`)
- `validate_study_population()`: add optional `allow_multiple_rows_per_id` (TRUE for SCCS). When FALSE keep current behaviour.
- For SCCS: require non-NA observation start/end (after combining criteria), start <= end, and no overlapping observation periods within the same `id`.
- New `validate_design(design, only_first_date)`: `match.arg(design, c("scri", "sccs"))`; warn `"design = 'sccs' with only_first_date = TRUE: only the first event per window is used; SCCS usually uses all events."` when both hold.

### 2. New pre-step `compute_control_windows()` (new `R/compute_control_windows.R`)
Inputs: `study_population`, `window_metadata` (risk windows), `reference_date_name`, `start_followup_criteria`, `end_followup_criteria`, `pre_exposure_days = 0`.
Per (id, obs_period_id, reference date) with the reference date inside the observation period:
- risk span = [min risk start, max risk end]
- if `pre_exposure_days > 0`: add window `pre_exposure` = [first risk start - pre_exposure_days, first risk start - 1]
- `control_pre` = [obs start, (pre-exposure start or first risk start) - 1]
- `control_post` = [last risk end + 1, obs end]
- clip risk/pre-exposure windows to the observation period; drop windows with length <= 0.
- Return an expanded metadata table keyed by `id`, `obs_period_id`, `outcome`, `reference_date_name`, `window_name`, `start_window`, `length_window` (offsets relative to the reference date, so downstream code is unchanged).
- Save as intermediate `sccs_window_metadata.csv` when `save_intermediate` is set.
- Open point: gaps between risk windows that are not contiguous are treated as control (`control_between`) only if requested; initial version errors/warns when risk windows are non-contiguous.

### 3. Adapt `construct_window()` (`R/construct_window.R`)
- Accept per-person metadata: if `window_metadata` contains `id` (and `obs_period_id`), merge by those keys instead of the cross join on a dummy key.
- Carry `obs_period_id` through `melt`, `dcast` and the final merge (`id_column` becomes a vector of keys).
- Static metadata path (SCRI) stays unchanged; existing tests must keep passing.

### 4. Adapt `wrangle_window()`
- Censoring: keep as is (windows already inside the observation period; end criteria still trim).
- Handle windows that are NA for some people (dropped controls): the rank check `all(col_ranks == col_ranks[, 1])` breaks with NA starts and heterogeneous window sets. Replace with an ordering check that ignores NA, or skip for SCCS.
- Overlap-priority rules by `t0_date` group on `c("id", "obs_period_id")`. Provide a default SCCS priority table or skip priority for SCCS (to decide while implementing).

### 5. `add_records()` / `prepare_analytical_dataset()`
- Join keys gain `obs_period_id`; records are matched by date within windows (no change to the date logic).
- `only_first_date = FALSE` is the sensible SCCS default; `scri()` defaults stay unchanged for `design = "scri"`.

### 6. `apply_analysis()` / `compute_scri_stats()`
- Strata in the clogit model: use `strata(id, obs_period_id)` for SCCS (otherwise just `id`).
- Reference window = a derived control window (`control_pre`; allow combining pre and post as one `control` reference by giving both the same label, or by pooling their events and person-time).
- Model name via `validate_model_name()`; `get_DefaultModels()` should take a `design` argument instead of hard-coding `"scri"`.

### 7. `scri()` orchestration (`R/scri.R`)
- New args: `design = c("scri", "sccs")`, `pre_exposure_days = 0`.
- Flow when `design == "sccs"`: validate -> `rename_anchor` -> `compute_control_windows()` -> `construct_window()` (per-person metadata) -> rest of the pipeline.
- Docs: update roxygen, README, add an SCCS section to the vignette.

### 8. Tests (testthat)
- `test-compute_control_windows.R`: single period, multiple periods, window clipped by obs end, empty control dropped, pre-exposure on/off, reference date outside the period.
- Validation tests for overlapping periods, NA bounds, and the `only_first_date` warning (`expect_warning`).
- `construct_window` with per-person metadata and the unchanged SCRI path.
- End-to-end `scri(design = "sccs")` on a small synthetic data set with a hand-computed IRR (e.g. discordant counts, as in `test-apply_analysis.R`).
- Run `devtools::test()`, `lintr::lint_package()` (80 chars), `styler::style_pkg()` and `devtools::check()`.

## Risks
- Changing the unique key from `id` to `(id, obs_period_id)` touches several merges; the biggest regression risk is in `construct_window()` and `add_records()` SQL.
- SCCS properly needs age adjustment and often a different event handling; out of scope here and linked to the unfinished `apply_timevarying()`.
- A person with several reference dates (doses) in one observation period gives overlapping risk/control windows; the priority-rule logic for this needs care.
