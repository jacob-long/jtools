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
