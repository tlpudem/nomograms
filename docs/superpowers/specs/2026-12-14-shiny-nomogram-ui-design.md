# Design: Unified Bilingual Shiny Nomogram Interface

**Date:** 2026-12-14
**Repository:** `tlpudem/nomograms`

## 1. Intent & Why

Clinicians using the severe mastitis 60-day survival nomograms currently have to visit two separate `shinyapps.io` URLs (clinical vs. paraclinical), decipher raw dummy-encoded column names (e.g., `General.State_Slightly.Depressed (0, 1)`), and interpret a single unformatted decimal output.

This redesign unifies both models into a single, modern, bilingual (**FR / EN**) R Shiny application that matches veterinary clinical workflow, prevents contradictory categorical inputs, guides users with hover tooltips and units, and displays both the 60-day survival probability and the predicted 0–60 day survival curve.

## 2. Goals, Non-Goals & Anti-Goals

### Goals
- **Single unified app** with a switch/slide control to toggle between the **Clinical** model (18 predictors) and the **Paraclinical** model (31 predictors).
- **Preserve clinical inputs** when toggling between Clinical and Paraclinical modes.
- **Bilingual UI (FR / EN)** via a top-bar language selector that updates all labels, tooltips, section titles, and About content without resetting entered values.
- **Clean, clinical inputs**:
  - Group dummy-encoded columns into single categorical selectors (e.g., *General State*: Alert / Slightly depressed / Severely depressed).
  - Use Yes/No switches for binary predictors (`Downer.Cow`, `Several.affected.quarters`, `diarrhea`, `Toxic.Neutrophils`).
  - Use numeric inputs with units, sensible default values (medians from the training dataset), and min/max bounds.
  - Provide hover tooltips (`bslib::tooltip`) with clinical descriptions and units/reference context.
- **Richer prediction output**: formatted survival probability (e.g., `72.3%`) at the chosen time point (default `60` days), visual progress bar, and a 0–60 day predicted survival curve (`ggplot2`).

### Non-Goals
- Retraining or altering the `hdnom` (`fit_aenet`) model weights or statistical methodology.
- Replacing Shiny with a non-R frontend framework.

### Anti-Goals
- Allowing contradictory dummy states (e.g., selecting both "Slightly Depressed" and "Severely Depressed" simultaneously).
- Resetting user inputs when switching language or model mode.

## 3. Constraints

- **Stack**: R Shiny with `bslib` (Bootstrap 5), `bsicons`, `ggplot2`, `hdnom`, `markdown`.
- **Compatibility**: Must remain deployable to `shinyapps.io` with relative paths (`model/`, `data/`, `R/`).
- **Exact model fidelity**: `newx` passed to `hdnom::predict()` must have the exact column names and order expected by `clinical_model.rdata` (18 columns) and `paraclinical_model.rdata` (31 columns).

## 4. Approaches Considered

1. **Approach 1 (Selected): Unified `bslib` (Bootstrap 5) + `ggplot2` Shiny App**
   - Modern card-based layout (`bslib::page_navbar`), native `bslib::input_switch` and `bslib::tooltip`, clean responsive grid, and `ggplot2` survival curve.
   - *Trade-off*: Adds `bslib`, `bsicons`, and `ggplot2` (all standard CRAN packages compatible with `shinyapps.io`).
2. **Approach 2 (Rejected): Minimalist Bootstrap 3 (`flatly.css`) + custom CSS/JS**
   - *Trade-off*: Fewer dependencies, but brittle custom JS/CSS for tooltips, switching, and mobile responsiveness.

## 5. Architecture & File Structure

```
nomograms/
├── SurvivalAnalysis.R          # Existing analysis script (untouched)
├── app.R                       # Main Shiny entrypoint (or ui.R + server.R)
├── R/
│   ├── translations.R          # FR / EN dictionary for all UI strings, labels, tooltips
│   └── model_utils.R           # Model loading, input-to-matrix mapping, survival curve helper
├── model/
│   ├── clinical_model.rdata    # From hdnom-appmaker-master.zip
│   └── paraclinical_model.rdata# From Statistics.zip
├── data/
│   ├── clinical_x.csv
│   ├── clinical_y.csv
│   ├── paraclinical_x.csv
│   └── paraclinical_y.csv
├── about_en.md
└── about_fr.md
```

### Input Mapping (Grouped UI → Dummy Matrix)
- **Signalement / History**:
  - `Days.in.milk` (numeric, days)
  - `Lactation.Number` (numeric, parity)
- **Clinical Exam**:
  - `Downer.Cow` (Yes/No → `0`/`1`)
  - `General.State` (Select: Alert → `0,0` | Slightly Depressed → `1,0` | Severely Depressed → `0,1`)
  - `Appetite` (Select: ≥ 50% / Normal → `0,0` | ~25% → `0,1` | 0% / Anorexic → `1,0`)
  - `Temperature` (numeric, °C)
  - `Heart.Rate` (numeric, bpm)
  - `Respiratory.Rate` (numeric, breaths/min)
  - `Capillary.Refilling.Time` (Select: < 2s → `0,0` | 2s → `1,0` | > 2s → `0,1`)
  - `Ruminal.Frequency` (numeric, contractions / 2 min)
  - `Dehydration` (Select: Absence → `0,0,0` | Light → `1,0,0` | Moderate → `0,1,0` | Severe → `0,0,1`)
  - `diarrhea` (Yes/No → `0`/`1`)
- **Mammary Exam**:
  - `Several.affected.quarters` (Yes/No → `0`/`1`)
- **Paraclinical & Bacteriology** (shown when Paraclinical switch is ON):
  - `Troponin`, `Lactate` (mmol/L), `Hematocrit` (%), `Platelets`, `Leucocytes`, `Neutrophils`, `Band.Neutrophils` (×10⁹/L), `Toxic.Neutrophils` (Yes/No), `Monocytes` (×10⁹/L), `Fibrinogen`
  - `Bacteriology` (Select: No pathogen / Other → `0,0,0` | Gram-negative → `1,0,0` | Gram-positive → `0,1,0` | Yeast → `0,0,1`)

## 6. Left to the Builder

- Verify R package availability / syntax and test `hdnom::predict()` matrix shapes for both models if R is available in the environment (or install R / `hdnom` if feasible).
- Populate `about_en.md` and `about_fr.md` based on the existing `about.md` disclaimer and Université de Montréal context.
