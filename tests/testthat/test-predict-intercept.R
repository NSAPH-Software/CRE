make_prediction_fixture <- function(intercept = 2.5,
                                    rules = c("X[,1] > 0", "X[,2] > 0"),
                                    contributions = c(1.25, -0.75)) {
  structure(list(
    rules = rules,
    CATE = data.frame(Rule = c("(ATE)", rules),
                      Estimate = c(intercept, contributions))
  ), class = "cre")
}

test_that("predict includes the intercept for selected and overlapping rules", {
  X <- data.frame(x1 = c(0, 1, 0, 1), x2 = c(0, 0, 1, 1))
  object <- make_prediction_fixture()
  expect_equal(as.numeric(predict(object, X)), c(2.5, 3.75, 1.75, 3))
})

test_that("predict includes a negative intercept for selected rules", {
  X <- data.frame(x1 = c(0, 1, 0, 1), x2 = c(0, 0, 1, 1))
  object <- make_prediction_fixture(intercept = -2.5)
  expect_equal(as.numeric(predict(object, X)), c(-2.5, -1.25, -3.25, -2))
})

test_that("predict includes the intercept with one selected rule", {
  X <- data.frame(x1 = c(0, 1, 0, 1), x2 = c(0, 0, 1, 1))
  object <- make_prediction_fixture(rules = "X[,1] > 0", contributions = 1.25)
  expect_equal(as.numeric(predict(object, X)), c(2.5, 3.75, 2.5, 3.75))
})

test_that("predict includes the intercept for a single new observation", {
  object <- make_prediction_fixture()
  X <- data.frame(x1 = 1, x2 = 1)
  expect_equal(as.numeric(predict(object, X)), 3)
})

test_that("predict still works when the intercept is zero", {
  X <- data.frame(x1 = c(0, 1, 0, 1), x2 = c(0, 0, 1, 1))
  object <- make_prediction_fixture(intercept = 0)
  expect_equal(as.numeric(predict(object, X)), c(0, 1.25, -0.75, 0.5))
})

test_that("predict returns the positive intercept when no rules are selected", {
  X <- data.frame(x1 = c(0, 1, 0, 1), x2 = c(0, 0, 1, 1))
  object <- make_prediction_fixture(rules = NULL, contributions = numeric())
  expect_equal(as.numeric(predict(object, X)), rep(2.5, 4))
})

test_that("predict returns the negative intercept when no rules are selected", {
  X <- data.frame(x1 = c(0, 1, 0, 1), x2 = c(0, 0, 1, 1))
  object <- make_prediction_fixture(intercept = -2.5, rules = NULL,
                                    contributions = numeric())
  expect_equal(as.numeric(predict(object, X)), rep(-2.5, 4))
})
