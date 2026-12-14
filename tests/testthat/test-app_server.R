test_that("reset_btn updates prediction_result back to DEFAULTS", {
  # Extract ui and server from app.R without launching shinyApp
  app_env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd("../..")
  on.exit(setwd(old_wd), add = TRUE)

  exprs <- parse("app.R")
  # Evaluate everything except the final shinyApp(...) call
  for (i in seq_len(length(exprs) - 1L)) {
    eval(exprs[[i]], envir = app_env)
  }

  shiny::testServer(app_env$server, {
    session$setInputs(
      lang = "fr",
      paraclinical_mode = FALSE,
      pred_at = 60,
      days_in_milk = 30,
      lactation_number = 8,
      downer_cow = TRUE,
      general_state = "severely",
      appetite = "0",
      temperature = 36.5,
      heart_rate = 150,
      respiratory_rate = 80,
      crt = "plus2",
      ruminal_frequency = 0,
      dehydration = "severe",
      diarrhea = TRUE,
      several_quarters = TRUE
    )
    session$setInputs(calc_pred_btn = 1)
    severe_prob <- prediction_result()$prob

    # Compute expected default probability directly
    clin_bundle <- app_env$clinical_bundle
    default_mat <- app_env$build_newx(app_env$DEFAULTS, "clinical", clin_bundle$cols)
    expected_default_prob <- app_env$predict_survival_point(clin_bundle, default_mat, 60)

    expect_true(abs(severe_prob - expected_default_prob) > 0.05)

    # Clicking reset_btn must update prediction_result to default probability
    session$setInputs(reset_btn = 1)
    expect_equal(prediction_result()$prob, expected_default_prob, tolerance = 1e-6)
  })
})
