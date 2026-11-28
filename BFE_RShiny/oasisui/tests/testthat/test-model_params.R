# Model settings driving the output configuration widgets

test_that("model_pla_default reads the pla computation setting (#317)", {
  on <- list(computation_settings = list(boolean_parameters = list(
    list(name = "other", default = FALSE),
    list(name = "pla", desc = "Post Loss Amplification", default = TRUE))))
  expect_true(model_pla_default(on))
  off <- on
  off$computation_settings$boolean_parameters[[2]]$default <- FALSE
  expect_false(model_pla_default(off))
})

test_that("model_pla_default falls back on the deprecated model_settings$pla, then FALSE", {
  expect_true(model_pla_default(list(model_settings = list(pla = TRUE))))
  expect_false(model_pla_default(list(model_settings = list(event_set = list()))))
  expect_false(model_pla_default(NULL))
})

test_that("the computation setting wins over the deprecated flag", {
  both <- list(model_settings = list(pla = TRUE),
               computation_settings = list(boolean_parameters = list(list(name = "pla", default = FALSE))))
  expect_false(model_pla_default(both))
})
