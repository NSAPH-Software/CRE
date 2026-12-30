test_that("predict uses the intervention variables the rules were discovered on", {
  X <- data.frame(a = c(0, 1, 0, 1), b = c(0, 0, 1, 1), c = c(1, 1, 1, 0))
  # Rules index the intervention-variable subset: X[,1] is `c`, X[,2] is `b`
  object <- structure(list(
    rules = c("X[,1]>0.5", "X[,2]>0.5"),
    CATE = data.frame(Rule = c("(ATE)", "c>0.5", "b>0.5"),
                      Estimate = c(1, 2, -3)),
    hyper_params = list(intervention_vars = c("c", "b"))
  ), class = "cre")
  expected <- 1 + 2 * (X$c > 0.5) - 3 * (X$b > 0.5)
  expect_equal(as.numeric(predict(object, X)), expected)
})

test_that("filter_correlated_rules handles a single rule", {
  rules <- "X[,1]>0.5"
  rules_matrix <- matrix(c(0, 1, 1, 0), ncol = 1, dimnames = list(NULL, rules))
  out <- filter_correlated_rules(rules_matrix, rules, t_corr = 1)
  expect_equal(colnames(out), rules)
  expect_equal(dim(out), c(4L, 1L))
})

test_that("estimate_ite_tpoisson accepts a matrix and an offset", {
  set.seed(3)
  n <- 400
  X <- cbind(x1 = rbinom(n, 1, 0.5), x2 = runif(n, 1, 3))
  z <- rbinom(n, 1, 0.5)
  y <- rpois(n, X[, "x2"] * exp(0.2 + 0.5 * z * X[, "x1"]))
  ite <- estimate_ite_tpoisson(y, z, X, offset = "x2")
  expect_length(ite, n)
  expect_true(all(is.finite(ite)))
})

test_that("predict still accepts X already restricted to the intervention variables", {
  X <- data.frame(c = c(1, 1, 1, 0), b = c(0, 0, 1, 1))
  object <- structure(list(
    rules = c("X[,1]>0.5", "X[,2]>0.5"),
    CATE = data.frame(Rule = c("(ATE)", "c>0.5", "b>0.5"),
                      Estimate = c(1, 2, -3)),
    hyper_params = list(intervention_vars = c("c", "b"))
  ), class = "cre")
  expect_equal(as.numeric(predict(object, X)),
               1 + 2 * (X$c > 0.5) - 3 * (X$b > 0.5))
})
