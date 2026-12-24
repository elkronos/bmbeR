# Named slope priors and the direct prior-data conflict statistic (2.1.2).

test_that("named slope values are matched to coefficients, not used by position", {
  d <- data.frame(y = 1:6 + 0, x = c(1, 3, 2, 5, 4, 6), g = factor(rep(c("a", "b", "c"), 2)))
  prep <- function(slope) prepare_prior_config(prior_config(slope = slope), y ~ x + g, d)
  cfg <- prep(prior_spec("student_t", location = c(gc = 3, x = 1, gb = 2),
                         scale = c(gb = 20, gc = 30, x = 10), df = c(x = 4, gc = 6, gb = 5)))
  p <- prior_args_from_config(cfg)$prior
  expect_equal(p$location, c(1, 2, 3))
  expect_equal(p$scale, c(10, 20, 30))
  expect_equal(p$df, c(4, 5, 6))
  # Preparing the result again changes nothing.
  expect_equal(prepare_prior_config(cfg, y ~ x + g, d), cfg)
  # Native rstanarm priors behave the same way.
  p <- prior_args_from_config(prep(rstanarm::normal(0, c(gc = 3, gb = 2, x = 1))))$prior
  expect_equal(p$scale, c(1, 2, 3))
  # Without names, values are used by position.
  expect_equal(prior_args_from_config(prep(prior_spec("normal", 0, c(1, 2, 3))))$prior$scale, c(1, 2, 3))
})

test_that("names that do not match the coefficients are an error", {
  d <- data.frame(y = 1:6 + 0, x = c(1, 3, 2, 5, 4, 6), z = c(2, 1, 4, 3, 6, 5))
  prep <- function(scale) {
    prepare_prior_config(prior_config(slope = prior_spec("normal", 0, scale)), y ~ x + z, d)
  }
  expect_error(prep(c(x = 1, typo = 2)), "Unknown: typo. No value for: z")
  expect_error(prep(c(x = 1)), "No value for: z")
  expect_error(prior_spec("normal", 0, c(x = 1, 2)), "Name either all")
  expect_error(prior_spec("normal", 0, c(x = 1, x = 2)), "more than one value")
  expect_error(build_stanarm_priors(slope_config = prior_spec("normal", 0, c(x = 1, z = 2))),
               "cannot match named values")
})

test_that("names on intercept and auxiliary priors are ignored", {
  s <- quantile(1:9, 0.5)
  cfg <- prior_config(intercept = prior_spec("normal", s, s), aux = prior_spec("normal", 0, s))
  expect_identical(cfg$intercept, prior_spec("normal", 5, 5))
  expect_identical(cfg$aux, prior_spec("normal", 0, 5))
})

test_that("a named prior reaches the fitted model", {
  skip_if_no_stan()
  data(kidiq, package = "rstanarm", envir = environment())
  fit <- suppressWarnings(fit_model_with_prior(
    kidiq, kid_score ~ mom_iq + mom_hs,
    prior_config = prior_config(slope = prior_spec("normal", 0, c(mom_hs = 10, mom_iq = 1))),
    chains = 1, iter = 300, refresh = 0, on_nonconvergence = "ignore"))
  tab <- prior_table(fit)
  expect_equal(tab$scale[match(c("mom_iq", "mom_hs"), tab$variable)], c(1, 10))
})

test_that("a direct conflict_z takes precedence over a weak likelihood", {
  s <- data.frame(prior_mean_sens = 0.5, prior_sd_sens = -0.4, lik_sd_sens = -0.01, conflict_z = 3)
  expect_equal(diagnose_sensitivity(s, 0.05, 2), "weak likelihood")
  expect_equal(diagnose_sensitivity(s, 0.05, 2, direct = TRUE), "prior-data conflict")
})

test_that("conflicts in small gaussian samples are detected", {
  skip_if_no_stan()
  # The true slope is 4 prior SDs from the prior mean. The approximation from
  # the posterior missed this in most samples of this size.
  z <- vapply(1:4, function(i) {
    d <- withr::with_seed(i, data.frame(x1 = rnorm(10), x2 = rnorm(10), e = rnorm(10)))
    d$y <- 4 * d$x1 + d$e
    fit <- suppressWarnings(rstanarm::stan_glm(y ~ x1 + x2, data = d, prior = rstanarm::normal(0, 1),
                                               chains = 2, iter = 1000, refresh = 0, seed = i))
    ps <- prior_sensitivity(fit)
    row <- ps$summary[ps$summary$variable == "x1", ]
    expect_equal(row$diagnosis, "prior-data conflict")
    expect_equal(ps$conflict_method,
                 c(`(Intercept)` = "direct", x1 = "direct", x2 = "direct", sigma = "approximate"))
    m <- summary(lm(y ~ x1 + x2, d))$coefficients["x1", 1:2]
    expect_equal(row$conflict_z, unname(-m[1] / sqrt(1 + (m[2] * qt(0.975, 7) / qnorm(0.975))^2)))
    # Only power-scaled priors get the direct statistic.
    expect_equal(prior_sensitivity(fit, pars = "x1", scale_priors = "x2")$conflict_method,
                 c(x1 = "approximate"))
    row$conflict_z
  }, numeric(1))
  expect_true(all(z < -2))
})

test_that("the maximum-likelihood fit matches glm() for weights, offsets and counts", {
  skip_if_no_stan()
  d <- withr::with_seed(1, data.frame(x = rnorm(40, 3), tr = rep(c(10, 20), 20), w = rep(1:2, 20),
                                      e = runif(40, 1, 3), y = rnorm(40)))
  d$s <- withr::with_seed(2, rbinom(40, d$tr, 0.4))
  d$prop <- d$s / d$tr
  d$b <- factor(ifelse(d$s > median(d$s), "yes", "no"))
  d$n <- withr::with_seed(3, rpois(40, 2 * d$e))
  d$cx <- d$x - mean(d$x)
  same <- function(fit, ref, ratio = 1) {
    m <- mle_prior_scale(fit)
    expect_equal(unname(m$est), unname(coef(ref)), tolerance = 1e-6)
    expect_equal(unname(m$se), unname(sqrt(diag(vcov(ref)))) * ratio, tolerance = 1e-5)
  }
  # suppressWarnings(): the short chains are irrelevant here.
  sg <- function(...) suppressWarnings(rstanarm::stan_glm(..., data = d, chains = 1, iter = 100,
                                                          refresh = 0))
  same(sg(cbind(s, tr - s) ~ x, family = binomial()),
       glm(cbind(s, tr - s) ~ cx, binomial(), d))
  same(suppressWarnings(rstanarm::stan_glm(prop ~ x, family = binomial(), data = d, weights = tr,
                                           chains = 1, iter = 100, refresh = 0)),
       glm(cbind(s, tr - s) ~ cx, binomial(), d))
  same(sg(b ~ x, family = binomial()), glm(b ~ cx, binomial(), d))
  same(sg(n ~ x + offset(log(e)), family = poisson()), glm(n ~ cx + offset(log(e)), poisson(), d))
  # Weights count observations, so they act like repeated rows.
  same(suppressWarnings(rstanarm::stan_glm(y ~ x, data = d, weights = w, chains = 1, iter = 100,
                                           refresh = 0)),
       lm(y ~ I(x - mean(d$x)), d[rep(1:40, d$w), ]), ratio = qt(0.975, 58) / qnorm(0.975))
  # Without an intercept, predictors are not centred.
  same(sg(y ~ 0 + x), lm(y ~ 0 + x, d), ratio = qt(0.975, 39) / qnorm(0.975))
})

test_that("conflict_z falls back to the approximation without a usable ML fit", {
  skip_if_no_stan()
  d <- data.frame(x = c(1:6, 11:16) / 5, y = rep(0:1, each = 6))   # separated
  fit <- suppressWarnings(rstanarm::stan_glm(y ~ x, family = binomial(), data = d, chains = 1,
                                             iter = 400, refresh = 0))
  expect_null(mle_prior_scale(fit))
  ps <- prior_sensitivity(fit)
  expect_true(all(ps$conflict_method == "approximate"))
  expect_true(all(is.finite(ps$summary$conflict_z)))
})
