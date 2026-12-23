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
  fitted <- predict_merMod(fit, type = "response", se.fit = TRUE)
  expect_equal(fitted$fit, predict(fit, type = "response"))
  expect_equal(predict_merMod(fit, re.form = NA), predict(fit, re.form = NA))
})

test_that("random slope variance depends on the prediction row", {
  skip_if_not_installed("lme4")
  nd <- data.frame(Days = c(0, 2, 9))
  for (form in list(Reaction ~ Days + (Days | Subject),
                    Reaction ~ Days + (0 + Days | Subject))) {
    fit <- lme4::lmer(form, lme4::sleepstudy)
    v <- lme4::VarCorr(fit)$Subject
    added <- nd$Days^2 * v["Days", "Days"]
    if (nrow(v) == 2) added <- added + v[1, 1] + 2 * nd$Days * v[1, 2]
    fixed <- predict_merMod(fit, nd, re.form = NA, se.fit = TRUE)
    out <- make_predictions(fit, "Days", new_data = nd, add.re.variance = TRUE,
                            message = FALSE)
    expect_equal(out$Reaction, unname(fixed$fit))
    expect_equal(out$ymax - out$Reaction,
                 qt(.975, df.residual(fit)) * sqrt(unname(fixed$se.fit)^2 + added))
  }
})

test_that("random-slope designs reproduce lme4's fitted variance by row", {
  skip_if_not_installed("lme4")
  d <- transform(lme4::sleepstudy, batch = factor((as.integer(Subject) + Days) %% 3),
                 day = factor(Days %% 3))
  d$Reaction <- d$Reaction + c(-30, 0, 30)[d$batch]
  rows <- c(1, 2, 10)
  nd <- d[rows, c("Days", "day")]
  for (form in list(Reaction ~ Days + (1 | batch) + (Days | Subject),
                    Reaction ~ Days + (Days || Subject),
                    Reaction ~ Days + (scale(Days) | Subject),
                    Reaction ~ Days + (0 + day | Subject))) {
    fit <- lme4::lmer(form, d)
    # Use the fitted sparse design as an independent reference for new data
    # without group labels and for predictions on the original rows.
    z <- lme4::getME(fit, "Lambdat") %*% lme4::getME(fit, "Zt")
    expected <- colSums(as.matrix(z)^2) * sigma(fit)^2
    original <- predict_merMod(fit, se.fit = TRUE, use.re.var = TRUE)
    fixed <- predict_merMod(fit, se.fit = TRUE, re.form = NA)
    out <- predict_merMod(fit, nd, re.form = NA, se.fit = TRUE, use.re.var = TRUE)
    expect_equal(original$fit, predict(fit))
    expect_equal(original$se.fit^2 - fixed$se.fit^2, expected)
    expect_equal(out$se.fit, original$se.fit[rows])
    one <- droplevels(d[1, ])
    conditional <- predict_merMod(fit, one, se.fit = TRUE, use.re.var = TRUE)
    expect_equal(conditional$fit, original$fit[1])
    expect_equal(conditional$se.fit, original$se.fit[1])
    one$Subject <- "new"
    expect_equal(predict_merMod(fit, one, allow.new.levels = TRUE),
                 predict(fit, one, allow.new.levels = TRUE))
  }
})

test_that("mixed-model offsets are included once on the link scale", {
  skip_if_not_installed("lme4")
  fit <- local({
    units <- 10
    lme4::glmer(incidence ~ period + (1 | herd), data = lme4::cbpp,
                family = poisson(), offset = log(size / units))
  })
  nd <- data.frame(period = "1", size = c(5, 10, 20))
  out <- predict_merMod(fit, nd, re.form = NA, type = "response", se.fit = TRUE)
  expect_equal(unname(out$fit), exp(lme4::fixef(fit)[1]) * nd$size / 10)
  expect_equal(unname(out$se.fit), unname(out$fit) * sqrt(vcov(fit)[1, 1]))
  points <- make_predictions(fit, "period", new_data = nd, interval = FALSE)
  expect_equal(unname(points$incidence), unname(out$fit))
  expect_false(any(c("ymin", "ymax") %in% names(points)))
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
