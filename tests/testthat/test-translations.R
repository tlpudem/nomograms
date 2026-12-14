test_that("all keys exist in both en and fr", {
  source("../../R/translations.R", local = TRUE)
  expect_equal(sort(names(TRANSLATIONS$en)), sort(names(TRANSLATIONS$fr)))
  expect_true(is.character(tr("app_title", "fr")))
  expect_true(is.character(tr("app_title", "en")))
  expect_named(tr_choices("general_state_choices", "fr"))
  expect_equal(
    unname(tr_choices("general_state_choices", "fr")),
    unname(tr_choices("general_state_choices", "en"))
  )
})
