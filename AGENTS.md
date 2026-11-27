# AGENTS.md — SSM

R package **SSM** (*Sewage treatment plant surface water model*): catchment-based
micropollutant routing model for sewage treatment plants (STPs) and lakes in a
river network.
Authors: Martin Loos (`mloos@envibee.ch`, R code & maintainer) and
Rebekka Gulde (`rebekka.gulde@vsa.ch`, application & dataset).

Snapshot: **v2.7** (`DESCRIPTION` Date: `2026-10-15`).

---

## Environment & boundaries

- Working directory / package root: `C:\PART_4\MS\R_packages\SSM`
- Respect the global working-directory boundary: only operate under
  `C:\PART_4\MS` (plus the approved scratch folder
  `C:\Users\mloos\AppData\Local\Temp\opencode`).
- Package dependency (`Imports` in `DESCRIPTION`): `openxlsx` (used via
  `openxlsx:::read.xlsx`, `openxlsx:::createWorkbook`, `openxlsx:::addWorksheet`,
  `openxlsx:::writeData`, `openxlsx:::saveWorkbook`).

## Standard workflow (devtools)

See `inst/develope_Swisssfm.r`:

- Load during development: `devtools::load_all("C:/PART_4/MS/R_packages/SSM")`
- Regenerate help pages (`.Rd` in `man/`):
  `devtools::document(pkg = "C:/PART_4/MS/R_packages/SSM")`
- Install locally:
  `devtools::install("C:/PART_4/MS/R_packages/SSM", dependencies = FALSE)`
- Note on `NAMESPACE`: `NAMESPACE` exports `make_topology`, `calc_load`, and
  `wrap_table`. The roxygen blocks in `R/*.r` currently do not carry `@export`
  tags, so `NAMESPACE` is tracked directly — verify `NAMESPACE` is intact
  after running `devtools::document()`.
- Bump `Version` and update `Date` in `DESCRIPTION` for user-visible changes.

## Working style & Git policy

- **Plan before edit**: For larger changes — new features, changes to calculation
  logic, input table schema changes, or refactors — first analyse and present a
  short plan (affected files, proposed changes, edge cases) and **wait for user
  confirmation before editing**.
- Localized fixes (typos, documentation, small targeted edits explicitly
  requested) may be applied directly.
- **Git is author-owned**: Do not run `git add`, `git commit`, `git push`, or
  any history-modifying git command unless explicitly requested in the current
  prompt. Read-only commands (`git status`, `git diff`, `git log`, `git show`)
  are always allowed.

---

## Package structure

| Path | Purpose |
| --- | --- |
| `R/wrap_table.R` | Exported high-level wrapper `wrap_table()`: scenario filtering, STP rerouting, STP discharge calculation, min/max load & concentration calculation via `calc_load()`, wastewater fraction metrics, CSV/XLSX export. |
| `R/calc_load.r` | Exported core model `calc_load()`: per-node compound input & STP elimination (`"compound_specific"` or `"node_specific"`), upstream-to-downstream load routing with lake elimination and optional absolute loads, topology matrix inversion. |
| `R/make_topology.r` | Exported helper `make_topology()`: builds direct adjacency or full upstream reachability matrix $(I - A)^{-1}$ from `ID` and `ID_next`. |
| `R/input_table.r` | Roxygen documentation for the lazy-loaded dataset `input_table`. |
| `data/input_table.rda` | Lazy-loaded example `input_table` data.frame (683 rows). |
| `inst/extdata/model_inputs.xlsx` | Excel version of `input_table` (sheet `"model_inputs"`). **Rows 1–2 contain comments/descriptions; column headers are in row 3** (`startRow = 3`). Keep in sync with `data/input_table.rda` when schema or data change. |
| `inst/run_SSM_script.r` | End-user template script for loading `model_inputs.xlsx`, configuring scenario parameters, and running `wrap_table()`. |
| `inst/develope_Swisssfm.r` | Developer script (`install`, `load_all`, `document`). |
| `R/SSM-internal.R`, `R/Swisssfm2-internal.R` | Legacy `.Last` session hooks from earlier package skeleton (`Swisssfm2`). |

---

## Data model & calculation pipeline

### 1. Input table schema (`input_table` / `inst/extdata/model_inputs.xlsx`)

Required and optional columns used by `wrap_table()`:

- **Topology & population (always required)**:
  - `ID`: unique node identifier (Swiss STPs, foreign STPs, lakes, frontier nodes).
  - `ID_next`: `ID` of the immediately downstream node (`NA` if terminal node).
  - `inhabitants`: connected population for STP nodes (`0` or `NA` for lakes).
    Note: `wrap_table()` strips literal `.` characters (`gsub(".", "", ...)`)
    before coercing to numeric.
- **River discharge (always required)**:
  - `Q347_L_s_min`, `Q347_L_s_max` (or custom column names passed via
    `use_columns_local_river_discharge`): minimum and maximum low-flow river
    discharge `[L/s]` at the node. Must satisfy `min <= max`.
  - `Q347_includes_localSTPdischarge`: logical (`TRUE`/`FALSE`).
    - `TRUE`: river discharge already includes the local STP effluent (measured
      downstream of the STP, or node is a lake/non-STP node).
    - `FALSE`: river discharge was measured upstream of the STP; `wrap_table()`
      adds `STP_local_discharge_L_s` to the local river discharge when computing
      local/cumulated concentrations and river wastewater fractions.
- **STP discharge (column must exist in `input_table`)**:
  - `STP_local_discharge_L_s`: STP effluent discharge `[L/s]` (`0` for lakes).
    Used when `STP_discharge_method = "STP_discharge_input"`.
- **Treatment steps (required when `compound_elimination_method = "compound_specific"`)**:
  - `nitrification`, `denitrification`, `P_elimination`: `"TRUE"`/`"FALSE"`
    (also accepts `"yes"`/`"no"`, `"ja"`/`"nein"`) for STPs; `"none"` for lakes
    (all three must be `"none"` for a lake node).
  - `type_advanced_treatment`: one of `"GAC"`, `"combi"`, `"ozonation"`,
    `"PAC"`, `"undefined"`, `"redirection"`, or empty/`NA`.
  - `starting_year_advanced_treatment`: 4-digit year from which
    `type_advanced_treatment` (including `"redirection"`) takes effect.
  - `redirecting_STP_target_STP_ID`: target STP `ID` when
    `type_advanced_treatment == "redirection"`.
- **Node-specific STP elimination (required when `compound_elimination_method = "node_specific"`)**:
  - `STP_elimination_min`, `STP_elimination_max` (or custom names via
    `use_STP_elimination_rate`): elimination fractions in `[0, 1]` (`0` or `NA`
    for lakes). Cannot be non-zero on the same node as lake elimination.
- **Lake elimination (required when `with_lake_elimination = TRUE`)**:
  - `lake_elimination_min`, `lake_elimination_max`: elimination fractions in
    `[0, 1]` for lake nodes (`0` or `NA` for STPs).
- **Additional absolute loads (required when `add_absolute_load = TRUE`)**:
  - `additional_absolut_load` (note spelling without `e`): direct load `[g/d]`
    added to `load_local_g_d` without STP elimination.

### 2. Execution order in `wrap_table()`

1. **Min/Max sorting & validation**:
   - `compound_load_gramm_per_capita_and_day` (length 2) is sorted
     **decreasingly** (`[1]` = max input load, `[2]` = min input load).
   - `compound_elimination_STP` (2-row data.frame): row 1 must be `<=` row 2
     (row 1 = min elimination → used with max input load in loop `n = 1`;
     row 2 = max elimination → used with min input load in loop `n = 2`).
   - `use_columns_local_river_discharge` (length 2): column 1 (`min` discharge)
     is used in loop `n = 1` (producing `*_max` concentrations) and for all
     `Fraction_STP_discharge_*` columns; column 2 (`max` discharge) is used in
     loop `n = 2` (producing `*_min` concentrations).
2. **STP rerouting (`STP_reroute = TRUE`)**:
   - Finds rows where `type_advanced_treatment == "redirection"` and
     `starting_year_advanced_treatment <= STP_scenario_year`.
   - Adds their `inhabitants` and `STP_local_discharge_L_s` to the target STP
     (`redirecting_STP_target_STP_ID`). Chained redirection of a target STP is
     rejected with an error.
   - Re-points any upstream nodes whose `ID_next` was the redirected STP to the
     redirected STP's downstream `ID_next` (following chains if needed), then
     removes the redirected STP rows from `input_table`.
3. **Scenario year filtering (`STP_filter_steps = TRUE`)**:
   - Sets `type_advanced_treatment <- NA` for nodes where
     `starting_year_advanced_treatment > STP_scenario_year`.
4. **STP local discharge (`STP_discharge_method`)**:
   - `"inhabitants"` (default): computes
     `STP_local_discharge_L_s = inhabitants * STP_discharge_per_capita / (24 * 60 * 60)`
     for all nodes.
   - `"STP_discharge_input"`: reads `input_table$STP_local_discharge_L_s`
     (`NA` replaced by `0`). Validates that all nodes with
     `Q347_includes_localSTPdischarge == FALSE` have `STP_local_discharge_L_s > 0`.
5. **Load & concentration loop (`n = 1` for max, `n = 2` for min)**:
   - Calls `SSM:::calc_load(...)` to compute `input_load_local_g_d`,
     `load_local_g_d`, `load_cumulated_g_d`, `inhabitants_cumulated`, and
     `node_count_cumulated`.
   - In `calc_load()`, `"compound_specific"` remaining fraction is:
     $$\prod (1 - e_{\text{step}})$$
     using `nitrification` if present, otherwise `COD_treatment`, multiplied by
     $(1 - e_{\text{denitrification}})$, $(1 - e_{\text{P\_elimination}})$, and
     $(1 - e_{\text{advanced}})$ when those steps are active.
   - Cumulated loads are propagated from headwaters downstream; at each node `k`
     (once all upstream inputs have arrived), `load_cumulated_g_d[k]` is
     multiplied by `(1 - lake_eliminination_rates[k])` before being passed to
     `ID_next[k]`.
   - Concentrations `[µg/L]` are calculated as:
     `(load_g_d / 86400) * 1e6 / STP_local_discharge_river_loop`
     where `STP_local_discharge_river_loop` adds `STP_local_discharge_L_s` on
     nodes with `Q347_includes_localSTPdischarge == FALSE`.
6. **Topology matrix & wastewater fractions**:
   - Calls `calc_load(..., return_data = "matrix")` to obtain the inverted
     routing matrix `topo_matrix = solve(diag(len) - A)`, where column `j` has
     `1` for node `j` and all nodes upstream of `j`.
   - Computes `STP_cumulated_discharge_L_s` and cumulated discharge per
     mutually exclusive STP treatment class (`"only_C_degradation"`,
     `"nitrification"`, `"denitrification"`, `"has_treatment"`) via
     `topo_matrix`.
   - Computes `Fraction_STP_discharge_of_river_local`,
     `Fraction_STP_discharge_of_river_cumulated`, and
     `Fraction_STP_discharge_without_advanced_treatment_of_river_cumulated`
     using `use_columns_local_river_discharge[1]`.
7. **Return or export**:
   - If `path_out = NULL`: returns `result_table` as a data.frame.
   - If `path_out` is set: writes `<scenario_name>_topo_matrix.csv` and either
     `<scenario_name>.csv` (`write_csv = TRUE`) or `<scenario_name>.xlsx`
     (`write_csv = FALSE`), prepending 3 header rows with model parameters and
     optionally binding `add_columns_from_input_table`.

---

## Known subtleties & pitfalls

1. **Time units (`[d]` vs `[s]`)**:
   - Compound loads (`[g/d]`) and `STP_discharge_per_capita` (`[L/(capita·d)]`)
     are per **day**.
   - Discharges (`Q347_*`, `STP_local_discharge_L_s`) are per **second**
     (`[L/s]`). Conversion factor is `24 * 60 * 60 = 86400`.
2. **`STP_discharge_method` is currently a global argument, not an input column**:
   - `STP_discharge_method` in `wrap_table()` applies to all rows at once
     (`"inhabitants"` vs `"STP_discharge_input"`).
   - Although cell `H2` in `inst/extdata/model_inputs.xlsx` states
     *"Discharge of from each STP (can be empty, if calculated from inhabitants)"*,
     `R/wrap_table.R` (line 377) currently sets `NA` entries in
     `STP_local_discharge_L_s` to `0` when
     `STP_discharge_method = "STP_discharge_input"` rather than falling back to
     `inhabitants * STP_discharge_per_capita / 86400`. (In `model_inputs.xlsx`,
     all STP rows currently have `STP_local_discharge_L_s` pre-filled with
     `inhabitants * 375 / 86400`, e.g., node `3701` Ossingen (ZH) has
     `inhabitants = 2835`, `STP_local_discharge_L_s = 12.3046875`, and
     `Q347 = 10`.)
3. **Duplicate `STP_local_discharge_L_s` column in exported files**:
   - `result_table` always contains the calculated output column
     `STP_local_discharge_L_s`. If `add_columns_from_input_table` also includes
     `"STP_local_discharge_L_s"` (as in `inst/run_SSM_script.r` when
     `all_columns <- TRUE`), the exported table contains two columns named
     `STP_local_discharge_L_s` (first the raw input column, later the calculated
     result column).
4. **Historical parameter/column spellings (do not rename without migration)**:
   - `additional_absolut_load` (missing `e`) in `input_table` / `wrap_table()`.
   - `lake_eliminination_rates` (extra `in`) in `calc_load()`.
5. **Internal calls via `SSM:::`**:
   - `wrap_table()` calls `SSM:::calc_load(...)` (lines 420 and 446). When
     testing modified `calc_load()` code, ensure it is loaded into the `SSM`
     namespace via `devtools::load_all()` or `devtools::install()`, not only
     sourced into `.GlobalEnv`.
