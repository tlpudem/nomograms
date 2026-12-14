test_that("build_newx produces exact column names and counts for clinical and paraclinical", {
  source("../../R/model_utils.R", local = TRUE)

  clin_bundle <- load_nomogram_bundle("clinical", base_dir = "../..")
  para_bundle <- load_nomogram_bundle("paraclinical", base_dir = "../..")

  expect_equal(length(clin_bundle$cols), 18L)
  expect_equal(length(para_bundle$cols), 31L)

  mat_c <- build_newx(DEFAULTS, "clinical", clin_bundle$cols)
  mat_p <- build_newx(DEFAULTS, "paraclinical", para_bundle$cols)

  expect_equal(colnames(mat_c), clin_bundle$cols)
  expect_equal(colnames(mat_p), para_bundle$cols)
  expect_equal(nrow(mat_c), 1L)
  expect_equal(nrow(mat_p), 1L)
  expect_false(anyNA(mat_c))
  expect_false(anyNA(mat_p))
})

test_that("categorical dummy encoding is mutually exclusive", {
  source("../../R/model_utils.R", local = TRUE)
  para_bundle <- load_nomogram_bundle("paraclinical", base_dir = "../..")

  inputs <- DEFAULTS
  inputs$general_state <- "slightly"
  inputs$appetite <- "0"
  inputs$crt <- "plus2"
  inputs$dehydration <- "severe"
  inputs$bacteriology <- "gram_pos"

  mat <- build_newx(inputs, "paraclinical", para_bundle$cols)
  expect_equal(as.numeric(mat[1, "General.State_Slightly.Depressed"]), 1)
  expect_equal(as.numeric(mat[1, "General.State_Severely.Depressed"]), 0)
  expect_equal(as.numeric(mat[1, "Appetite_0"]), 1)
  expect_equal(as.numeric(mat[1, "Appetite_0.25"]), 0)
  expect_equal(as.numeric(mat[1, "Capillary.Refilling.Time_2s"]), 0)
  expect_equal(as.numeric(mat[1, "Capillary.Refilling.Time_Plus.2s"]), 1)
  expect_equal(as.numeric(mat[1, "Dehydration_Light"]), 0)
  expect_equal(as.numeric(mat[1, "Dehydration_Moderate"]), 0)
  expect_equal(as.numeric(mat[1, "Dehydration_Severe"]), 1)
  expect_equal(as.numeric(mat[1, "bacteriology.gramm.neg"]), 0)
  expect_equal(as.numeric(mat[1, "bacteriology.gramm.pos"]), 1)
  expect_equal(as.numeric(mat[1, "bacteriology.yeast"]), 0)
})

test_that("NA numeric inputs fall back to defaults cleanly", {
  source("../../R/model_utils.R", local = TRUE)
  clin_bundle <- load_nomogram_bundle("clinical", base_dir = "../..")

  inputs <- DEFAULTS
  inputs$temperature <- NA_real_
  inputs$heart_rate <- NULL

  mat <- build_newx(inputs, "clinical", clin_bundle$cols)
  expect_false(anyNA(mat))
  expect_equal(as.numeric(mat[1, "Temperature"]), DEFAULTS$temperature)
  expect_equal(as.numeric(mat[1, "Heart.Rate"]), DEFAULTS$heart_rate)
})

test_that("predict_survival_point and predict_survival_curve return valid probabilities", {
  source("../../R/model_utils.R", local = TRUE)
  clin_bundle <- load_nomogram_bundle("clinical", base_dir = "../..")
  para_bundle <- load_nomogram_bundle("paraclinical", base_dir = "../..")

  mat_c <- build_newx(DEFAULTS, "clinical", clin_bundle$cols)
  mat_p <- build_newx(DEFAULTS, "paraclinical", para_bundle$cols)

  for (t in c(0, 30, 60)) {
    pc <- predict_survival_point(clin_bundle, mat_c, t)
    pp <- predict_survival_point(para_bundle, mat_p, t)
    expect_true(is.numeric(pc) && length(pc) == 1L && !is.na(pc) && pc >= 0 && pc <= 1)
    expect_true(is.numeric(pp) && length(pp) == 1L && !is.na(pp) && pp >= 0 && pp <= 1)
  }

  curve <- predict_survival_curve(clin_bundle, mat_c)
  expect_true(is.data.frame(curve))
  expect_equal(names(curve), c("time", "survival"))
  expect_true(all(curve$survival >= 0 & curve$survival <= 1))
})
