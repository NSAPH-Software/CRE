test_that("AIPW ITE Estimated Correctly", {
  # Generate sample data
  skip_on_cran()
  set.seed(8697)
  dataset_cont <- generate_cre_dataset(n = 100, rho = 0, n_rules = 2, p = 10,
                                       effect_size = 0.5,
                                       binary_outcome = FALSE)
  y <- dataset_cont[["y"]]
  z <- dataset_cont[["z"]]
  X <- dataset_cont[["X"]]
  ps_method <- "SL.xgboost"
  or_method <- "SL.xgboost"

  # Incorrect data inputs
  expect_error(estimate_ite_aipw(y = "test", z, X, ps_method, or_method))
  expect_error(estimate_ite_aipw(y, z = "test", X, ps_method, or_method))
  expect_error(estimate_ite_aipw(y, z, X = NA, ps_method, or_method))

  # Correct outputs
  ite_result <- estimate_ite_aipw(y, z, X, ps_method, or_method)
  expect_true(length(ite_result) == length(y))
  expect_true(class(ite_result) == "numeric")

  expect_true(all(is.finite(ite_result)))

  # Reproducible results: same seed, same estimates
  set.seed(1)
  ite_a <- estimate_ite_aipw(y, z, X, ps_method, or_method)
  set.seed(1)
  ite_b <- estimate_ite_aipw(y, z, X, ps_method, or_method)
  expect_identical(ite_a, ite_b)
})
