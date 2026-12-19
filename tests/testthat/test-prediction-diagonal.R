test_that("robust prediction SEs use the diagonal of the joint covariance", {
  fit <- lm(mpg ~ wt * factor(cyl), data = mtcars)
  v <- sandwich::vcovHC(fit, type = "HC3")
  for (rows in list(1, 1:5)) {
    nd <- mtcars[rows, ]
    x <- model.matrix(fit)[rows, , drop = FALSE]
    expected <- sqrt(diag(x %*% v %*% t(x)))
    out <- predict_rob(fit, .vcov = v, newdata = nd)
    expect_equal(out$se.fit, expected)
  }
})
