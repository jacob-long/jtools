test_that("random intercept variance is added on the linear predictor scale", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  out <- predict_merMod(fit, newdata = data.frame(Days = 0), re.form = NA,
                        se.fit = TRUE, use.re.var = TRUE)
  expected <- vcov(fit)[1, 1] + lme4::VarCorr(fit)$Subject[1, 1]
  expect_equal(unname(out$se.fit)^2, unname(expected))

  fit <- lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd),
                     data = lme4::cbpp, family = binomial())
  nd <- data.frame(period = "1")
  out <- predict_merMod(fit, newdata = nd, re.form = NA, type = "response",
                        se.fit = TRUE, use.re.var = TRUE)
  p <- plogis(lme4::fixef(fit)[1])
  expected <- vcov(fit)[1, 1] + lme4::VarCorr(fit)$herd[1, 1]
  expect_equal(unname(out$se.fit), unname(sqrt(expected) * p * (1 - p)))
})

test_that("random slopes contribute variance at each predictor value", {
  skip_if_not_installed("lme4")
  nd <- data.frame(Days = 0:2)
  added <- function(fit, data = nd) {
    variance <- function(include) {
      out <- predict_merMod(fit, newdata = data, re.form = NA,
                            se.fit = TRUE, use.re.var = include)
      unname(out$se.fit)^2
    }
    variance(TRUE) - variance(FALSE)
  }

  fit <- lme4::lmer(Reaction ~ Days + (0 + Days | Subject), lme4::sleepstudy)
  expect_equal(added(fit), c(0, 1, 4) * lme4::VarCorr(fit)$Subject[1, 1])

  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  v <- lme4::VarCorr(fit)$Subject
  expected <- function(x) v[1, 1] + 2 * x * v[1, 2] + x^2 * v[2, 2]
  expect_equal(added(fit), expected(nd$Days))
  expect_equal(added(fit, NULL), expected(lme4::sleepstudy$Days))

  fit <- lme4::lmer(Reaction ~ 1 + (Days || Subject), lme4::sleepstudy)
  v <- lme4::VarCorr(fit)
  expect_equal(added(fit), v[[1]][1, 1] + nd$Days^2 * v[[2]][1, 1])
})

test_that("a random-only slope uses the training transformation", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ 1 + (0 + scale(Days) | Subject), lme4::sleepstudy)
  nd <- data.frame(Days = 2)
  out <- predict_merMod(fit, newdata = nd, re.form = NA, se.fit = TRUE,
                        use.re.var = TRUE)
  days <- lme4::sleepstudy$Days
  z <- (nd$Days - mean(days)) / sd(days)
  expected <- vcov(fit)[1, 1] + z^2 * lme4::VarCorr(fit)$Subject[1, 1]
  expect_equal(unname(out$se.fit)^2, unname(expected))
})
