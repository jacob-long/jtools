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
  full <- vcov(fit)
  reduced <- vcov(fit, complete = FALSE)
  for (v in list(full, reduced, unname(full), unname(reduced),
                 full[4:1, 4:1], reduced[3:1, 3:1])) {
    expect_warning(
      out <- make_predictions(fit, "wt", new_data = nd, vcov = v),
      "rank-deficient"
    )
    expect_equal(out$ymin, unname(expected[, "lwr"]))
    expect_equal(out$ymax, unname(expected[, "upr"]))
  }
})

test_that("covariances must identify the model coefficients unambiguously", {
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  v <- vcov(fit)
  nd <- mtcars[1:2, ]
  expected <- predict(fit, nd, se.fit = TRUE)
  expect_equal(predict_rob(fit, v[3:1, c(2, 1, 3)], nd)$se.fit, expected$se.fit)
  expect_error(predict_rob(fit, v[1:2, ], nd), "square")
  expect_error(predict_rob(fit, diag(2), nd), "square")
  expect_error(predict_rob(fit, v[c(1, 1, 3), ], nd), "names")
  colnames(v)[2] <- "wrong"
  expect_error(predict_rob(fit, v, nd), "names")
  colnames(v) <- NULL
  expect_error(predict_rob(fit, v, nd), "names")
})

test_that("Matrix covariance objects give the same bounds as base matrices", {
  skip_if_not_installed("Matrix")
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  nd <- mtcars[1:2, ]
  v <- 4 * vcov(fit)
  expected <- make_predictions(fit, "wt", new_data = nd, vcov = v)
  for (sparse in c(TRUE, FALSE)) {
    out <- make_predictions(fit, "wt", new_data = nd,
                            vcov = Matrix::Matrix(v[3:1, 3:1], sparse = sparse))
    expect_equal(out, expected)
  }
})

test_that("custom covariance preserves formula and argument offsets", {
  d <- transform(mtcars, exposure = wt)
  fits <- local({
    units_per_day <- 24
    list(glm(carb ~ hp + offset(log(exposure / units_per_day)), data = d,
             family = poisson()),
         glm(carb ~ hp, offset = log(exposure / units_per_day), data = d,
             family = poisson()),
         glm(carb ~ hp + offset(log(drat)), data = d,
             offset = log(exposure / units_per_day), family = poisson()))
  })
  units_per_day <- 12
  nd <- data.frame(hp = c(120, 130), exposure = c(3, 4), drat = c(3, 4))
  for (fit in fits) {
    expected <- make_predictions(fit, "hp", new_data = nd)
    out <- make_predictions(fit, "hp", new_data = nd, vcov = vcov(fit))
    expect_equal(out, expected)
    expect_equal(predict_rob(fit)$fit, predict(fit))
  }
  for (fit in fits[1:2]) {
    expect_equal(get_offset_name(fit), "exposure")
    for (data in list(NULL, d)) {
      out <- suppressMessages(make_predictions(
        fit, "hp", data = data, pred.values = nd$hp, set.offset = 3,
        vcov = vcov(fit)
      ))
      expected <- predict(fit, transform(nd, exposure = 3), type = "response")
      expect_equal(out$carb, unname(expected))
    }
  }
  expect_error(make_new_data(fits[[3]], "hp", data = d, set.offset = 1),
               "Multiple offset")
  grid <- suppressMessages(make_new_data(fits[[3]], "hp", data = d,
                                        set.offset = 1, at = list(drat = 3)))
  expect_true(all(grid$drat == 3 & grid$exposure == 1))
})

test_that("supplied covariances respect offsets defined inside a function", {
  fit_models <- function() {
    multiplier <- 2
    list(lm(mpg ~ wt + offset(log(hp * multiplier)), data = mtcars),
         glm(mpg ~ wt, data = mtcars, offset = log(hp * multiplier)))
  }
  nd <- data.frame(wt = c(2, 3), hp = c(90, 110))
  for (fit in fit_models()) {
    out <- make_predictions(fit, "wt", new_data = nd, vcov = vcov(fit))
    expect_equal(out$mpg, unname(predict(fit, nd)))
  }
})
