# Unified Bilingual Shiny Nomogram Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Build a unified, bilingual (FR/EN) `bslib` Shiny web application combining the clinical (18-predictor) and paraclinical (31-predictor) 60-day severe mastitis survival nomogram models with clean grouped inputs, hover tooltips, and survival curve visualization.

**Architecture:** A single `app.R` (`bslib::page_navbar`) backed by two modular R files: `R/translations.R` (FR/EN dictionary for all labels, tooltips, choices, and messages) and `R/model_utils.R` (loading both `hdnom` models and datasets, mapping grouped UI inputs to exact `newx` dummy matrices, and computing point + 0–60d survival curve predictions). Switching between Clinical and Paraclinical modes or FR/EN languages preserves all entered clinical values.

**Tech Stack:** R, `shiny`, `bslib`, `bsicons`, `ggplot2`, `hdnom`, `markdown`, `testthat`

**Spec:** [2026-12-14-shiny-nomogram-ui-design.md](file:///home/antigravity/tlpudem/nomograms/docs/superpowers/specs/2026-12-14-shiny-nomogram-ui-design.md)

## Global Constraints

- Stack: R Shiny with `bslib` (Bootstrap 5), `bsicons`, `ggplot2`, `hdnom`, `markdown`.
- Deployable to `shinyapps.io` using relative paths (`model/`, `data/`, `R/`).
- Exact model fidelity: `newx` passed to `hdnom::predict()` must match the exact column names and order of `data/clinical_x.csv` (18 columns) and `data/paraclinical_x.csv` (31 columns).
- Existing `SurvivalAnalysis.R` must remain untouched.
- Switching Clinical ↔ Paraclinical or FR ↔ EN must not reset entered clinical values.

## Review Focus

- **NA or out-of-range numeric inputs** (e.g., user clears a numeric box leaving `NA` or types a negative value): `build_newx()` must clamp or fall back to safe defaults / show a clear validation message instead of crashing `hdnom::predict()`.
- **Prediction time `pred_at` boundary values** (`pred_at = 0` or `pred_at = 60` or `NA`): `predict_survival_point()` and `predict_survival_curve()` must handle `0` and `60` cleanly without `hdnom` errors.
- **Mutually exclusive dummy encoding**: Selecting `"alert"` vs `"slightly"` vs `"severely"` for General State (and similarly Appetite, CRT, Dehydration, Bacteriology) must always produce valid one-hot / all-zero reference vectors in `newx`.
- **Language switch state preservation**: Switching `lang` between `"fr"` and `"en"` must update labels, choices, tooltips, and About text while preserving current input values.
- **Model switch state preservation**: Toggling `paraclinical_mode` ON/OFF must show/hide the paraclinical card without resetting clinical inputs.

---

### Task 1: Stage Model & Data Assets + About Pages

**Files:**
- Create: `model/clinical_model.rdata` (copied from `hdnom-appmaker-master.zip`)
- Create: `model/paraclinical_model.rdata` (copied from `Statistics.zip`)
- Create: `data/clinical_x.csv`, `data/clinical_y.csv` (from `hdnom-appmaker-master.zip`)
- Create: `data/paraclinical_x.csv`, `data/paraclinical_y.csv` (from `Statistics.zip`)
- Create: `about_en.md`, `about_fr.md`

**Interfaces:**
- Produces:
  - `model/clinical_model.rdata`, `model/paraclinical_model.rdata` (each containing `fit`)
  - `data/clinical_x.csv`, `data/clinical_y.csv`, `data/paraclinical_x.csv`, `data/paraclinical_y.csv`
  - `about_en.md`, `about_fr.md`

- [ ] **Step 1: Copy model and dataset files into `model/` and `data/`**

Copy the extracted assets from scratch into `model/` and `data/` with the target filenames.

- [ ] **Step 2: Verify file presence and CSV column counts**

Run: `head -n 1 data/clinical_x.csv | tr ',' '\n' | wc -l && head -n 1 data/paraclinical_x.csv | tr ',' '\n' | wc -l`
Expected: `18` and `31`

- [ ] **Step 3: Create `about_en.md` and `about_fr.md`**

Include the Université de Montréal attribution, brief description of the Clinical (18 predictors) and Paraclinical (31 predictors) 60-day severe mastitis survival nomograms, and the medical/veterinary disclaimer.

- [ ] **Step 4: Commit**

```bash
git add model/ data/ about_en.md about_fr.md
git commit -m "chore: add clinical and paraclinical nomogram models, data, and about pages"
```

---

### Task 2: Bilingual Dictionary (`R/translations.R`)

**Files:**
- Create: `R/translations.R`
- Test: `tests/testthat/test-translations.R`

**Interfaces:**
- Produces:
  - `TRANSLATIONS` (named list with `en` and `fr` sublists)
  - `tr(key, lang = "fr")` -> character string
  - `tr_choices(key, lang = "fr")` -> named character vector for `selectInput` (values are stable internal codes like `"alert"`, `"slightly"`, `"severely"`, names are localized labels)

- [ ] **Step 1: Write the failing test in `tests/testthat/test-translations.R`**

```r
test_that("all keys exist in both en and fr", {
  source("../../R/translations.R", local = TRUE)
  expect_equal(sort(names(TRANSLATIONS$en)), sort(names(TRANSLATIONS$fr)))
  expect_true(is.character(tr("app_title", "fr")))
  expect_true(is.character(tr("app_title", "en")))
  expect_named(tr_choices("general_state_choices", "fr"))
  expect_equal(unname(tr_choices("general_state_choices", "fr")),
               unname(tr_choices("general_state_choices", "en")))
})
```

- [ ] **Step 2: Run test to verify it fails**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-translations.R')"`
Expected: FAIL (file not found)

- [ ] **Step 3: Implement `R/translations.R`**

Define `TRANSLATIONS$en` and `TRANSLATIONS$fr` covering: app title, navbar tabs, model toggle label/tooltip, language toggle, section headers (History/Signalment, Clinical Exam, Mammary Exam, Paraclinical & Bacteriology, Prediction), all 21 grouped UI variable labels, units, and hover tooltips, choice vectors (`general_state_choices`, `appetite_choices`, `crt_choices`, `dehydration_choices`, `bacteriology_choices`), buttons (`Predict`, `Reset`), and result/plot labels.

- [ ] **Step 4: Run test to verify it passes**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-translations.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/translations.R tests/testthat/test-translations.R
git commit -m "feat: add FR/EN translations dictionary and tests"
```

---

### Task 3: Model Utilities & Input-to-Matrix Mapping (`R/model_utils.R`)

**Files:**
- Create: `R/model_utils.R`
- Test: `tests/testthat/test-model_utils.R`

**Interfaces:**
- Consumes: `model/*.rdata`, `data/*.csv`
- Produces:
  - `load_nomogram_bundle(mode = c("clinical", "paraclinical"))` -> list(`fit`, `x`, `y`, `cols`)
  - `DEFAULTS` -> named list of median/reference default values for all 21 UI inputs
  - `build_newx(input_list, mode = c("clinical", "paraclinical"), target_cols)` -> `1 x N` numeric matrix with exact `colnames` matching `target_cols`
  - `predict_survival_point(bundle, newx, pred_at)` -> numeric scalar in `[0, 1]`
  - `predict_survival_curve(bundle, newx, times = seq(0, 60, by = 5))` -> `data.frame(time = numeric(), survival = numeric())`

- [ ] **Step 1: Write the failing tests in `tests/testthat/test-model_utils.R`**

Include tests for:
1. `build_newx()` produces exact 18 columns for `"clinical"` and 31 columns for `"paraclinical"`.
2. Categorical dummy encoding for `general_state`, `appetite`, `crt`, `dehydration`, and `bacteriology` is mutually exclusive (at most one `1` per group).
3. `NA` or missing numeric inputs fall back to `DEFAULTS` without `NA` in `newx`.
4. `predict_survival_point()` returns a finite number in `[0, 1]` for `pred_at = 0`, `30`, and `60`.
5. `predict_survival_curve()` returns a data frame with `time` and `survival` columns in `[0, 1]`.

- [ ] **Step 2: Run test to verify it fails**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-model_utils.R')"`
Expected: FAIL (file not found)

- [ ] **Step 3: Implement `R/model_utils.R`**

Implement `load_nomogram_bundle()`, `DEFAULTS` (using the dataset medians), `build_newx()` (mapping grouped UI values and clamping/fallback for `NA`), `predict_survival_point()`, and `predict_survival_curve()`.

- [ ] **Step 4: Run test to verify it passes**

Run: `Rscript -e "testthat::test_file('tests/testthat/test-model_utils.R')"`
Expected: PASS

- [ ] **Step 5: Commit**

```bash
git add R/model_utils.R tests/testthat/test-model_utils.R
git commit -m "feat: add model loading, matrix mapping, and prediction utilities"
```

---

### Task 4: Unified `bslib` Shiny Application (`app.R`)

**Files:**
- Create: `app.R`

**Interfaces:**
- Consumes: `R/translations.R`, `R/model_utils.R`, `about_en.md`, `about_fr.md`
- Produces: Complete runnable Shiny app (`shinyApp(ui, server)`)

- [ ] **Step 1: Implement `app.R` UI with `bslib::page_navbar`**

- Theme: `bslib::bs_theme(version = 5, preset = "flatly")` with subtle custom CSS for clean card spacing and percentage KPI display.
- Navbar controls:
  - `Home` tab (`layout_columns` 2-column responsive layout: left = structured input cards + Clinical/Paraclinical `input_switch` + Reset button; right = prediction time slider/numeric `0–60`, Predict button, survival probability KPI card + progress bar + `ggplot2` 0–60 day survival curve).
  - `About` tab (renders `about_fr.md` or `about_en.md` based on selected language).
  - Navbar right-aligned language selector (`FR` / `EN`).
- Tooltips: wrap labels with `bslib::tooltip(..., bsicons::bs_icon("info-circle"), ...)` for every clinical/paraclinical variable.

- [ ] **Step 2: Implement `app.R` server logic**

- Load both bundles (`clinical_bundle`, `paraclinical_bundle`) once at startup.
- Use `conditionalPanel` (or `bslib` visibility) for the Paraclinical & Bacteriology card so clinical inputs are never destroyed or reset when toggling `paraclinical_mode`.
- Observe `lang` changes using `updateNumericInput`, `updateSelectInput`, `updateCheckboxInput` / `bslib::update_switch` (preserving current `input[[id]]` values) so switching FR ↔ EN updates all labels, choices, and tooltips in place.
- Observe `reset_btn` to restore `DEFAULTS`.
- Compute prediction reactively on `calc_pred_btn` (and initial load with defaults) and render KPI percentage, risk bar, and `ggplot2` survival curve.

- [ ] **Step 3: Verify app loads and runs cleanly**

Run: `Rscript -e "shiny::loadSupport('.'); source('app.R'); cat('App loaded OK\n')"` and run `testthat::test_dir('tests/testthat')`.
Expected: `App loaded OK` and all tests PASS.

- [ ] **Step 4: Commit**

```bash
git add app.R
git commit -m "feat: implement unified bilingual bslib Shiny nomogram app"
```

---

### Self-Review Checklist (Completed)
- **Spec coverage:** Unified Clinical/Paraclinical switch (Task 4), preserved clinical inputs (Task 4), FR/EN language toggle (Tasks 2 & 4), grouped categorical/logical/numeric inputs with tooltips & median defaults (Tasks 2, 3, 4), KPI + 0–60d survival curve (Tasks 3 & 4), About pages (Tasks 1 & 4).
- **Type consistency:** `tr()`, `tr_choices()`, `load_nomogram_bundle()`, `DEFAULTS`, `build_newx()`, `predict_survival_point()`, `predict_survival_curve()` signatures match across Tasks 2, 3, and 4.
- **Review focus:** All 5 failure modes (`NA` inputs, `pred_at` boundaries, mutually exclusive dummy encoding, language state preservation, model switch state preservation) are covered by tests in Tasks 2–3 and UI design in Task 4.
