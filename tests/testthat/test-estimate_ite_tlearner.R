test_that("T-Learner ITE Estimated Correctly", {
  # Generate sample data
  skip_on_cran()
  set.seed(8697)
  dataset_cont <- generate_cre_dataset(n = 100, rho = 0, n_rules = 2, p = 10,
                                       effect_size = 0.5,
                                       binary_outcome = FALSE)
  y <- dataset_cont[["y"]]
  z <- dataset_cont[["z"]]
  X <- dataset_cont[["X"]]
  or_method <- "SL.xgboost"

  # Incorrect data inputs
  expect_error(estimate_ite_tlearner(y = "test", z, X, or_method))
  expect_error(estimate_ite_tlearner(y, z = "test", X, or_method))
  expect_error(estimate_ite_tlearner(y, z, X = NA, or_method))

  # Correct outputs
  ite <- expect_warning(estimate_ite_tlearner(y, z, X, or_method))
  expect_true(length(ite) == length(y))
  expect_true(class(ite) == "numeric")

  expect_true(all(is.finite(ite)))

  # Reproducible results: same seed, same estimates
  set.seed(1)
  ite_a <- suppressWarnings(estimate_ite_tlearner(y, z, X, or_method))
  set.seed(1)
  ite_b <- suppressWarnings(estimate_ite_tlearner(y, z, X, or_method))
  expect_identical(ite_a, ite_b)
})
