test_that("estimate_cate reports the ATE p-value (not its standard error) when B = 1", {
  set.seed(2024)
  ite <- rnorm(200, mean = 0.3, sd = 1)
  expected <- summary(stats::lm(ite ~ 1))$coefficients[1, ]

  # No rules selected
  res <- estimate_cate(NULL, character(0), ite, B = 1, subsample = 1)
  expect_equal(res$P_Value[1], unname(expected["Pr(>|t|)"]))
  expect_false(isTRUE(all.equal(res$P_Value[1], unname(expected["Std. Error"]))))

  # With rules selected, the ATE row must carry the same p-value
  rules_matrix <- cbind(rep(c(0, 1), 100), rep(c(1, 1, 0, 0), 50))
  res <- estimate_cate(rules_matrix, c("r1", "r2"), ite, B = 1, subsample = 1)
  expect_equal(res$Rule[1], "(ATE)")
  expect_equal(res$P_Value[1], unname(expected["Pr(>|t|)"]))
  expect_true(all(res$P_Value >= 0 & res$P_Value <= 1))
})
