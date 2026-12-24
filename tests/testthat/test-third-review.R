# Regression tests for the third review (bmbeR 2.1.1), one per finding. The
# first part needs no Stan fits.

test_that("the design matches stan_glm(): unused levels, subset, contrasts, empty cells", {
  set.seed(1)
  d <- data.frame(y = rnorm(40), x = rnorm(40, 5),
                  g = factor(rep(c("a", "b"), 20), levels = c("a", "b", "c")))
  cfg <- empirical_bayes_priors(d, y ~ x + g)
  expect_silent(bmbeR:::prepare_prior_config(cfg, y ~ x + g, d))
  two <- prior_config(slope = prior_spec("normal", 0, c(1, 2)))
  expect_silent(bmbeR:::prepare_prior_config(two, y ~ x + g, d))
  cut <- 5
  des <- bmbeR:::model_design(y ~ x, d, list(subset = quote(x > cut)))
  expect_equal(unname(des$X[, "x"]), d$x[d$x > 5])
  des <- bmbeR:::model_design(y ~ g, d, list(contrasts = list(g = "contr.sum")))
  expect_identical(colnames(des$X), c("(Intercept)", "g1"))
  d$h <- factor(ifelse(d$g == "b", "u", rep(c("u", "v"), each = 2)))
  expect_identical(colnames(bmbeR:::model_design(y ~ g * h, d)$X), c("(Intercept)", "gb", "hv"))
  expect_error(bmbeR:::model_design(y ~ x, d, list(subset = quote(x > 1e6))), "No observations")
})

test_that("a data-informed intercept prior is re-expressed only when it is still the derived one", {
  set.seed(1)
  d <- data.frame(x = rnorm(60, 5))
  d$y <- 1 + d$x + rnorm(60)
  cfg <- empirical_bayes_priors(d, y ~ x)
  own <- cfg
  own$intercept <- prior_spec("normal", 0, 1)
  expect_identical(bmbeR:::prepare_prior_config(own, y ~ x, d[1:20, ])$intercept, own$intercept)
  # Re-expressing twice gives the same prior as going there directly.
  direct <- bmbeR:::prepare_prior_config(cfg, y ~ x, d[1:20, ])
  via <- bmbeR:::prepare_prior_config(bmbeR:::prepare_prior_config(cfg, y ~ x, d[30:60, ]), y ~ x, d[1:20, ])
  expect_equal(via$intercept, direct$intercept)
})

test_that("components replaced in a prior_config are validated", {
  cfg <- prior_config()
  cfg$aux <- rstanarm::exponential(2)
  expect_equal(bmbeR:::as_prior_config(cfg)$aux$rate, 2)
  cfg$aux <- "nonsense"
  expect_error(bmbeR:::as_prior_config(cfg), "Could not interpret the aux prior")
})

test_that("rstanarm priors without a scale get rstanarm's default for their role", {
  expect_equal(prior_config(aux = rstanarm::normal())$aux$scale, 1)
  expect_equal(prior_config(intercept = rstanarm::normal())$intercept$scale, 2.5)
  expect_error(prior_config(intercept = prior_spec("student_t", 0, 1, df = c(3, 4))), "single location")
})

test_that("`y ~ .` with weights does not use the weights as a predictor", {
  set.seed(1)
  d <- data.frame(y = rnorm(30), a = rnorm(30), b = rnorm(30))
  w <- rep(1:2, 15)
  cfg <- empirical_bayes_priors(d, y ~ ., weights = w)
  expect_identical(attr(cfg, "terms"), c("(Intercept)", "a", "b"))
  expect_equal(cfg$slope$location, unname(coef(lm(y ~ ., d, weights = w))[-1]))
})

test_that("no intercept prior is derived when rstanarm places it on the extreme linear predictor", {
  set.seed(1)
  d <- data.frame(x = runif(80))
  d$y <- rgamma(80, 5, 5 * (1 + d$x))
  expect_warning(cfg <- empirical_bayes_priors(d, y ~ x, family = Gamma()), "extreme linear predictor")
  expect_null(cfg$intercept)
  expect_length(cfg$slope$location, 1)
  expect_output(print(cfg), "unit-information")
  expect_silent(cfg <- empirical_bayes_priors(d, y ~ x, family = Gamma("log")))
  expect_false(is.null(cfg$intercept))
  expect_error(prior_predictive_check(d, y ~ x, family = Gamma()), "Use the log link")
})

test_that("truncated priors integrate to one", {
  pri <- data.frame(variable = c("(Intercept)", "(Intercept)", "s"),
                    role = c("intercept", "intercept", "aux"),
                    dist = c("normal", "student_t", "normal"),
                    location = c(1, -1, 3), scale = c(2, 1, 0.5), df = c(NA, 4, NA),
                    lower = c(0, -Inf, 3), upper = c(Inf, 0, Inf), stringsAsFactors = FALSE)
  for (i in 1:3) {
    f <- function(x) bmbeR:::prior_density_grid(pri[i, ], x)
    from <- pri$lower[i]
    to <- pri$upper[i]
    expect_equal(integrate(f, from, to)$value, 1, tolerance = 1e-4)
    x <- if (is.finite(from)) from + 0.3 else to - 0.3
    d <- matrix(x, 1, 1, dimnames = list(NULL, pri$variable[i]))
    expect_equal(unname(bmbeR:::prior_log_density(d, pri[i, ])[1, 1]), log(f(x)))
  }
  expect_equal(bmbeR:::prior_sd(pri), c(NA, NA, 0.5 * sqrt(1 - 2 / pi)))
})

test_that("scores survive large samples and zero densities", {
  set.seed(1)
  y <- rep(0:1, each = 5e4)
  expect_equal(bmbeR:::auc_rank(y, y), 1)
  x <- cbind(rep(-Inf, 3), c(-Inf, 0, 0))
  expect_equal(bmbeR:::log_mean_exp_cols(x), c(-Inf, log(2 / 3)))
})

test_that("ties do not make posterior predictive p-values extreme", {
  expect_equal(bmbeR:::mid_p(rep(0, 100), 0), 0.5)
  expect_equal(bmbeR:::mid_p(c(0, 1, 1, 2), 1), 0.5)
  expect_equal(bmbeR:::mid_p(rep(2, 10), 1), 1)
})

test_that("truncated proportion counts are reported", {
  expect_warning(bmbeR:::check_proportion_counts(c(0.29, 0.5), c(100, 10), binomial()), "1 observation")
  expect_silent(bmbeR:::check_proportion_counts(c(0.25, 0.5), c(100, 10), binomial()))
})

# Tests that fit Stan models --------------------------------------------------

quick_fit <- function(...) {
  suppressWarnings(fit_model_with_prior(..., chains = 2, iter = 600, refresh = 0,
                                        on_nonconvergence = "ignore"))
}

review_data <- function(n = 120) {
  set.seed(1)
  d <- data.frame(x = rnorm(n, 5), h = factor(sample(letters[1:6], n, TRUE)))
  d$y <- 1 + d$x + rnorm(n)
  d$count <- rpois(n, 1.2)
  d$b <- rbinom(n, 1, 0.5)
  d$w <- rep(c(0.5, 2), length.out = n)
  d$trials <- 8
  d$prop <- rbinom(n, 8, 0.3) / 8
  d
}

test_that("`subset` is respected by the checks made before and after fitting", {
  skip_if_no_stan()
  d <- review_data()
  cfg <- suppressMessages(empirical_bayes_priors(d, y ~ x, method = "power", a0 = 1))
  fit <- quick_fit(d, y ~ x, prior_config = cfg, subset = x > 5.5)
  expect_equal(attr(fit, "bmb_prior_config")$intercept$location,
               sum(coef(lm(y ~ x, d)) * c(1, mean(d$x[d$x > 5.5]))))
  pc <- suppressWarnings(prior_predictive_check(d, y ~ x, subset = x > 5, refresh = 0))
  expect_equal(pc$y, d$y[d$x > 5])
  expect_s3_class(plot(pc), "ggplot")
})

test_that("the intercept prior is rebuilt correctly for the inverse link", {
  skip_if_no_stan()
  set.seed(1)
  d <- data.frame(x = runif(60, 0, 2))
  d$y <- rgamma(60, 5, 5 * (1 + 0.5 * d$x))
  fit <- quick_fit(d, y ~ x, family = Gamma(),
                   prior_config = prior_config(intercept = prior_spec("normal", 2, 0.01)))
  # A tight prior pins the parameter it acts on.
  theta <- bmbeR:::prior_scale_draws(fit)
  expect_equal(mean(theta[, "(Intercept)"]), 2, tolerance = 0.01)
  expect_lt(sd(theta[, "(Intercept)"]), 0.02)
  pt <- prior_table(fit)
  expect_equal(pt$lower[1], 0)
  expect_output(print(prior_sensitivity(fit)), "smallest linear predictor")
  expect_s3_class(plot_prior_posterior(fit), "ggplot")
})

test_that("the location of an auxiliary prior is kept", {
  skip_if_no_stan()
  d <- review_data()
  fit <- quick_fit(d, y ~ x, prior_config = prior_config(aux = prior_spec("normal", 3, 0.5)),
                   prior_PD = TRUE)
  pt <- prior_table(fit)
  expect_equal(pt$location[3], 3)
  s <- as.matrix(fit)[, "sigma"]
  ks <- suppressWarnings(stats::ks.test(s, function(q) 2 * pnorm(q, 3, 0.5) - 1))  # ties
  expect_lt(ks$statistic, 0.08)
  # Draws from the prior are not a posterior.
  expect_error(prior_sensitivity(fit), "prior_PD")
  expect_error(workflow_report(fit), "prior_PD")
  expect_error(evaluate_model_performance(fit, d), "prior_PD")
})

test_that("training weights do not enter test scores, and weighted fits can be reported", {
  skip_if_no_stan()
  d <- review_data()
  fit <- quick_fit(d, y ~ x, weights = w)
  perf <- evaluate_model_performance(fit, d)
  post <- as.matrix(fit)
  dens <- sapply(seq_len(nrow(d)), function(i) {
    log(mean(dnorm(d$y[i], post[, 1] + post[, 2] * d$x[i], post[, "sigma"])))
  })
  expect_equal(unname(attr(perf, "elpd_pointwise")), dens)
  expect_equal(attr(evaluate_model_performance(fit, d[1:50, ]), "n"), 50)
  rep <- suppressWarnings(workflow_report(fit))
  expect_equal(rep$items$status[rep$items$item == "Cross-validation (PSIS-LOO)"], "missing")
  expect_null(rep$loo)
  # Equal weights other than one scale the likelihood; log_lik() ignores them.
  d$two <- 2
  fit2 <- quick_fit(d, y ~ x, weights = two)
  expect_equal(bmbeR:::posterior_log_lik(fit2), 2 * rstanarm::log_lik(fit2))
})

test_that("proportions with trials as weights are checked and scored as counts", {
  skip_if_no_stan()
  d <- review_data()
  fit <- quick_fit(d, prop ~ x, family = binomial(), weights = trials)
  perf <- evaluate_model_performance(fit, d[1:40, ])
  p <- plogis(as.matrix(fit) %*% rbind(1, d$x[1:40]))
  dens <- sapply(1:40, function(i) log(mean(dbinom(round(d$prop[i] * 8), 8, p[, i]))))
  expect_equal(unname(attr(perf, "elpd_pointwise")), dens)
  expect_error(evaluate_model_performance(fit, d[1:40, c("x", "prop")]), "number of trials")
  pc <- suppressWarnings(prior_predictive_check(d, prop ~ x, family = binomial(),
                                                weights = trials, refresh = 0))
  expect_equal(unname(pc$y), d$prop * 8)
  expect_true(all(pc$summary$proportion_quantiles <= 1))
})

test_that("test responses use the training transformation and factor levels", {
  skip_if_no_stan()
  d <- review_data()
  test <- d[d$x > 5.5, ]
  fit <- quick_fit(d, scale(y) ~ x)
  d$z <- as.numeric(scale(d$y))
  same <- quick_fit(d, z ~ x)
  expect_equal(unlist(evaluate_model_performance(fit, test)),
               unlist(evaluate_model_performance(same, d[d$x > 5.5, ])), tolerance = 1e-6)
  d$f <- factor(d$b, labels = c("no", "yes"))
  fit <- quick_fit(d, f ~ x, family = binomial())
  yes <- d[d$f == "yes", ]
  expect_equal(evaluate_model_performance(fit, droplevels(yes))$Brier,
               evaluate_model_performance(fit, yes)$Brier)
  yes$f <- "maybe"
  expect_error(evaluate_model_performance(fit, yes), "not in the training data: maybe")
})

test_that("multilevel models can be scored", {
  skip_if_no_stan()
  d <- review_data()
  fit <- suppressWarnings(rstanarm::stan_glmer(y ~ x + (1 | h), data = d, chains = 2,
                                               iter = 600, refresh = 0))
  perf <- evaluate_model_performance(fit, d[1:40, ])
  mu <- colMeans(rstanarm::posterior_epred(fit, newdata = d[1:40, ]))
  expect_equal(perf$RMSE, sqrt(mean((d$y[1:40] - mu)^2)))
  sc <- suppressWarnings(rstanarm::stan_glmer(scale(y) ~ x + (1 | h), data = d, chains = 2,
                                              iter = 600, refresh = 0))
  expect_error(evaluate_model_performance(sc, d[1:40, ]), "transform it before fitting")
})

test_that("a correct count model is not marked as misfitting", {
  skip_if_no_stan()
  d <- review_data()
  fit <- quick_fit(d, count ~ x, family = poisson())
  perf <- evaluate_model_performance(fit, d)
  expect_true(attr(perf, "discrete"))
  perf$Coverage <- 0.99
  rep <- suppressWarnings(workflow_report(fit, performance = perf))
  st <- setNames(rep$items$status, rep$items$item)
  expect_equal(rep$ppc$p_value[rep$ppc$statistic == "min"], 0.5, tolerance = 0.05)
  expect_equal(st[["Held-out predictive performance"]], "ok")
  perf$Coverage <- 0.5
  rep <- suppressWarnings(workflow_report(fit, performance = perf))
  expect_equal(rep$items$status[rep$items$item == "Held-out predictive performance"], "check")
})

test_that("results depend on `seed`, not on the session's random number state", {
  skip_if_no_stan()
  d <- review_data()
  fit <- quick_fit(d, b ~ x, family = binomial())
  twice <- function(f) {
    set.seed(1)
    a <- suppressWarnings(suppressMessages(f()))
    set.seed(2)
    identical(a, suppressWarnings(suppressMessages(f())))
  }
  expect_true(twice(function() evaluate_model_performance(fit, d, ndraws = 50)$Brier))
  expect_true(twice(function() bmbeR:::ppc_pvalues(fit, ndraws = 100)))
  expect_true(twice(function() {
    prior_predictive_check(d, b ~ x, family = binomial(), refresh = 0)$summary$share_extreme
  }))
  # K-fold: identical configurations share folds and therefore tie exactly.
  kf <- suppressWarnings(suppressMessages(sensitivity_analysis(
    d, y ~ x, list(a = NULL, b = NULL), cv = "kfold", K = 2, chains = 2, iter = 300,
    refresh = 0, on_nonconvergence = "ignore")))
  expect_equal(kf$metric[["a"]], kf$metric[["b"]])
  expect_error(sensitivity_analysis(d, y ~ x, list(a = NULL), reference = 1:2), "`reference` must")
  expect_error(sensitivity_analysis(d, y ~ x, list(a = NULL), cv = "kfold", K = 1), "at least 2")
})

test_that("the report says which priors were set, however they were set", {
  skip_if_no_stan()
  d <- review_data()
  fit <- suppressWarnings(rstanarm::stan_glm(y ~ x, data = d, chains = 2, iter = 600, refresh = 0,
                                             prior_intercept = rstanarm::normal(50, 2.5)))
  rep <- suppressWarnings(workflow_report(fit))
  expect_match(rep$items$detail[2], "^user-specified for intercept")
  fit <- quick_fit(d, y ~ x, prior_aux = rstanarm::exponential(3))
  rep <- suppressWarnings(workflow_report(fit))
  expect_match(rep$items$detail[2], "^user-specified for aux")
})

test_that("fits with empty interaction cells and stan_glm.nb() fits are supported", {
  skip_if_no_stan()
  d <- review_data()
  d$g <- gl(2, 60)
  d$k <- factor(ifelse(d$g == 2, 1, rep(1:2, 60)))
  fit <- quick_fit(d, y ~ g * k, prior_config = prior_config(slope = prior_spec("normal", 0, c(1, 2))))
  expect_equal(prior_table(fit)$variable, c("(Intercept)", "g2", "k2", "sigma"))
  expect_s3_class(prior_sensitivity(fit), "bmb_prior_sensitivity")
  # stan_glm.nb() calls stan_glm() by name, so rstanarm must be attached.
  nb <- suppressWarnings(withr::with_package("rstanarm", {
    rstanarm::stan_glm.nb(count ~ x, data = d, chains = 2, iter = 600, refresh = 0)
  }))
  expect_equal(prior_table(nb)$variable[3], "reciprocal_dispersion")
  expect_false(prior_sensitivity(nb)$group_level)
})
