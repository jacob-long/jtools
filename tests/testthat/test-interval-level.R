test_that("linear model intervals respect int.width", {
  fit <- lm(mpg ~ wt, data = mtcars)
  nd <- data.frame(wt = c(2, 3))
  for (kind in c("confidence", "prediction")) {
    expected <- predict(fit, nd, interval = kind, level = .8)
    out <- make_predictions(fit, "wt", new_data = nd, int.type = kind,
                            int.width = .8)
    expect_equal(out$ymin, unname(expected[, "lwr"]))
    expect_equal(out$ymax, unname(expected[, "upr"]))
  }
})

test_that("an explicit covariance matrix controls interval width", {
  fit <- lm(mpg ~ wt, data = mtcars)
  nd <- data.frame(wt = c(2, 3))
  base <- make_predictions(fit, "wt", new_data = nd)
  out <- make_predictions(fit, "wt", new_data = nd, vcov = 4 * vcov(fit))
  expect_equal(out$mpg, base$mpg)
  pred <- make_predictions(fit, "wt", new_data = nd, int.type = "prediction",
                           vcov = vcov(fit), int.width = .8)
  expected <- predict(fit, nd, interval = "prediction", level = .8)
  expect_equal(pred$ymin, unname(expected[, "lwr"]))
  expect_equal(out$ymax - out$ymin, 2 * (base$ymax - base$ymin))
})

test_that("aliased coefficients do not invalidate confidence intervals", {
  fit <- lm(mpg ~ wt + I(2 * wt) + hp, data = mtcars)
  nd <- data.frame(wt = c(2, 3), hp = c(100, 150))
  expected <- predict(fit, nd, interval = "confidence")
  for (v in list(vcov(fit), vcov(fit, complete = FALSE))) {
    expect_warning(
      out <- make_predictions(fit, "wt", new_data = nd, vcov = v),
      "rank-deficient"
    )
    expect_equal(out$ymin, unname(expected[, "lwr"]))
    expect_equal(out$ymax, unname(expected[, "upr"]))
  }
})
