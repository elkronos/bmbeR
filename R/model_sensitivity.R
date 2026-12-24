# Two complementary approaches to prior sensitivity:
#  * prior_sensitivity(): local and importance-sampled power-scaling of the
#    prior and likelihood of a single fit (no refitting).
#  * sensitivity_analysis(): refit the model under alternative priors and
#    compare posteriors and predictive performance.

# =============================================================================
# Power-scaling sensitivity (no refit)
# =============================================================================

#' Prior and likelihood sensitivity by power-scaling
#'
#' Diagnoses how strongly the posterior depends on the prior, and whether
#' prior and data conflict, without refitting the model. The prior (or the
#' likelihood) is "power-scaled", i.e. raised to a power `alpha`, and the
#' resulting change in the posterior is measured (Kallioinen et al., 2023).
#'
#' @details
#' **Local sensitivity.** The derivative of a posterior expectation with
#' respect to `log(alpha)` at `alpha = 1` equals a posterior covariance
#' (Giordano et al., 2018). For each parameter \eqn{\theta} with posterior
#' mean \eqn{\mu} and standard deviation \eqn{\sigma}, bmbeR reports
#' * `prior_mean_sens` = \eqn{Cov(\theta, \log p(\theta)) / \sigma}: how many
#'   posterior SDs the mean moves per unit change in `log(alpha)`;
#' * `prior_sd_sens` = \eqn{Cov((\theta-\mu)^2, \log p(\theta)) / (2\sigma^2)}:
#'   the relative change in the posterior SD;
#' * `lik_mean_sens`, `lik_sd_sens`: the same with the log-likelihood.
#'
#' In a conjugate normal model with prior \eqn{N(m_0, s_0^2)} and likelihood
#' \eqn{N(\bar y, s^2)}, `-2 * prior_sd_sens` is the share of posterior
#' precision contributed by the prior, `-2 * lik_sd_sens` the share
#' contributed by the data, and
#' `prior_mean_sens / (2 * sqrt(prior_sd_sens * lik_sd_sens))` equals
#' \eqn{(m_0 - \bar y)/\sqrt{s_0^2 + s^2}}, the classic prior predictive check
#' of prior-data conflict (Box, 1980). Outside that model these are
#' approximations. See the "Prior sensitivity" article on the package website
#' for the derivations.
#'
#' **Prior-data conflict.** `conflict_z` is the z-score of Box (1980). For
#' [rstanarm::stan_glm()] coefficients with a normal prior that is
#' power-scaled, it is computed directly: \eqn{\bar y} and \eqn{s} are the
#' maximum-likelihood estimate and its standard error, which do not involve the
#' prior. (When the dispersion is estimated, the standard error is widened by
#' the ratio of the 97.5% quantiles of the t and normal distributions.) In all
#' other cases it is the approximation above, computed from the
#' sensitivities: other prior types, auxiliary parameters, multilevel and
#' negative binomial models, intercepts with links that restrict the linear
#' predictor, and models without a usable maximum-likelihood fit (e.g.
#' separation in a logistic model). The approximation can miss a conflict in
#' small samples, where the residual SD can grow to absorb it. The element
#' `conflict_method` says which was used for each parameter.
#'
#' **Diagnosis** (per parameter). The prior's *influence* is
#' `max(|prior_mean_sens|, |prior_sd_sens|)`: a prior matters if it moves the
#' posterior mean or adds precision. The likelihood's *informativeness* is
#' `|lik_sd_sens|`. (`lik_mean_sens` is reported but not used: for a
#' symmetric posterior, tempering prior and likelihood together leaves the
#' mean unchanged, so `lik_mean_sens = -prior_mean_sens`.)
#' * `"-"`: the prior's influence is below `threshold`; the likelihood
#'   dominates.
#' * `"prior-data conflict"`: prior influential and
#'   `|conflict_z| >= z_threshold`; prior and data disagree. If `conflict_z` is
#'   the approximation, the likelihood must also be informative.
#' * `"weak likelihood"`: the prior is influential and the likelihood is
#'   not informative; the data say little about this parameter.
#' * `"informative prior"`: prior influential and likelihood informative, with
#'   no conflict detected; fine if the prior is justified.
#'
#' This refines the diagnosis of Kallioinen et al. (2023), which flags
#' potential conflict whenever both prior and likelihood sensitivity are
#' high, by separating informative-but-compatible priors from conflicting
#' ones.
#'
#' **Finite perturbations.** For each value in `alpha`, the posterior under
#' the power-scaled prior (and likelihood) is approximated by Pareto-smoothed
#' importance sampling (Vehtari et al., 2024). The Pareto \eqn{\hat{k}}
#' diagnostic indicates whether the approximation is reliable. Weakening
#' (`alpha < 1`) is the harder direction: for an approximately normal
#' posterior the importance weights have a Pareto tail with \eqn{k \approx
#' 1 - \alpha} or heavier, so values much below 0.8 are often unreliable.
#' Use [sensitivity_analysis()] to assess large perturbations by refitting.
#'
#' **Posterior contraction** is \eqn{1 - \sigma^2_{post}/\sigma^2_{prior}}
#' (Schad et al., 2021): values near 0 mean the data barely updated the
#' prior. It is `NA` when the prior variance is infinite (flat, Cauchy,
#' Student-t with `df <= 2`).
#'
#' The intercept is analysed at the predictor means, which is the parameter
#' rstanarm places its prior on. For links that restrict the linear predictor
#' (see [prior_config()]), the intercept row describes the smallest or largest
#' linear predictor instead, because the prior is placed there. Supported: models from
#' [rstanarm::stan_glm()] and [rstanarm::stan_glmer()] with normal,
#' Student-t, Cauchy, Laplace, flat or exponential priors, fitted without
#' `QR = TRUE`.
#'
#' **Derived quantities.** Conclusions often rest on a contrast, a sum of
#' coefficients or a prediction rather than on a single coefficient. A prior can
#' matter for each coefficient but not for the quantity, e.g. when predictors
#' are correlated. Use `quantities` to compute the same sensitivities for any
#' function of the parameters. These have no prior of their own, so
#' `contraction` and `conflict_z` are `NA` and conflict is not assessed; check
#' it on the parameters.
#'
#' **Multilevel models.** For [rstanarm::stan_glmer()] fits, the priors on
#' the intercept, the regression coefficients and the auxiliary parameter
#' are power-scaled and reported. The group-level covariance prior
#' (`decov`) is not power-scaled, so the result describes sensitivity to the
#' population-level priors with the group-level prior held fixed (selective
#' power-scaling; Kallioinen et al., 2023).
#'
#' @param fit A `stanreg` object from [rstanarm::stan_glm()],
#'   [rstanarm::stan_glmer()] or [fit_model_with_prior()].
#' @param alpha Power-scaling factors for the finite perturbations. Values
#'   below 1 weaken, above 1 strengthen the prior (or likelihood). The
#'   default, `c(0.8, 1.25)`, is a symmetric change on the log scale.
#' @param threshold Influence threshold used for the diagnosis. The default
#'   0.05 corresponds to a prior (or likelihood) contributing about 10% of
#'   the posterior precision in a normal model.
#' @param z_threshold Absolute `conflict_z` at or above which an influential
#'   prior is diagnosed as conflicting with the data.
#' @param pars Parameters to report (default: all, or none when `quantities`
#'   is given).
#' @param quantities Optional function that computes derived quantities from
#'   the posterior draws. It receives a data frame with one row per draw and one
#'   column per parameter, named as in `as.matrix(fit)` (so `(Intercept)` is the
#'   ordinary intercept, not the one at the predictor means), and must return a
#'   data frame or matrix with named columns and one row per draw, in the same
#'   order.
#' @param scale_priors Parameters whose priors are power-scaled (default:
#'   all). Use this to isolate one prior, e.g. `scale_priors = "sigma"`.
#'
#' @return An object of class `bmb_prior_sensitivity` with elements
#'   `summary` (one row per parameter), `perturbation` (one row per
#'   component, alpha and parameter, with Pareto \eqn{\hat{k}}), `priors`
#'   (the priors used, after autoscaling), `conflict_method` (for each
#'   parameter, `"direct"` or `"approximate"`, and `"none"` for derived
#'   quantities; see Details), and settings. Has `print()` and
#'   `plot()` methods.
#' @references
#' Kallioinen, N., Paananen, T., Bürkner, P.-C., & Vehtari, A. (2023).
#' Detecting and diagnosing prior and likelihood sensitivity with
#' power-scaling. *Statistics and Computing*, 34, 57.
#' \doi{10.1007/s11222-023-10366-5}
#'
#' Giordano, R., Broderick, T., & Jordan, M. I. (2018). Covariances,
#' robustness, and variational Bayes. *Journal of Machine Learning Research*,
#' 19(51), 1–49.
#' \url{https://jmlr.org/papers/v19/17-670.html}
#'
#' Vehtari, A., Simpson, D., Gelman, A., Yao, Y., & Gabry, J. (2024).
#' Pareto smoothed importance sampling. *Journal of Machine Learning
#' Research*, 25(72), 1–58.
#' \url{https://jmlr.org/papers/v25/19-556.html}
#'
#' Box, G. E. P. (1980). Sampling and Bayes' inference in scientific
#' modelling and robustness. *JRSS A*, 143(4), 383–430.
#' \doi{10.2307/2982063}
#'
#' Schad, D. J., Betancourt, M., & Vasishth, S. (2021). Toward a principled
#' Bayesian workflow in cognitive science. *Psychological Methods*, 26(1),
#' 103–126. \doi{10.1037/met0000275}
#' @examples
#' \donttest{
#' data(kidiq, package = "rstanarm")
#' fit <- rstanarm::stan_glm(kid_score ~ mom_iq, data = kidiq,
#'                           prior = rstanarm::normal(2, 0.05),
#'                           chains = 2, iter = 1000, refresh = 0)
#' ps <- prior_sensitivity(fit)
#' ps
#' plot(ps)
#'
#' # Sensitivity of quantities of interest: the effect of 10 IQ points and the
#' # expected score at an IQ of 120
#' prior_sensitivity(fit, quantities = function(d) data.frame(
#'   effect_10 = 10 * d$mom_iq,
#'   score_120 = d$`(Intercept)` + 120 * d$mom_iq
#' ))
#' }
#' @export
prior_sensitivity <- function(fit, alpha = c(0.8, 1.25), threshold = 0.05,
                              z_threshold = 2, pars = NULL, scale_priors = NULL,
                              quantities = NULL) {
  check_stanreg(fit, glm_only = TRUE)
  check_has_posterior(fit)
  validate_numeric(alpha, "alpha", positive = TRUE, allow_vector = TRUE)
  validate_numeric(threshold, "threshold", positive = TRUE)
  validate_numeric(z_threshold, "z_threshold", positive = TRUE)
  priors <- resolve_priors(fit)
  theta <- prior_scale_draws(fit, priors)
  ld <- prior_log_density(theta, priors)
  scale_priors <- scale_priors %||% priors$variable
  unknown <- setdiff(c(scale_priors, pars), priors$variable)
  if (length(unknown) > 0L) {
    stop(sprintf("Unknown parameter(s): %s. Available: %s",
                 paste(unknown, collapse = ", "), paste(priors$variable, collapse = ", ")),
         call. = FALSE)
  }
  log_prior <- rowSums(ld[, scale_priors, drop = FALSE])
  log_lik <- rowSums(posterior_log_lik(fit))
  derived <- if (!is.null(quantities)) derived_quantities(fit, quantities)
  pars <- pars %||% (if (is.null(derived)) priors$variable else character())
  clash <- intersect(colnames(derived), pars)
  if (length(clash) > 0L) {
    stop(sprintf("Give these quantities names that differ from the parameters in `pars`: %s.",
                 paste(clash, collapse = ", ")), call. = FALSE)
  }

  res <- power_scaling_core(cbind(theta[, pars, drop = FALSE], derived), log_prior, log_lik,
                            alpha = alpha, threshold = threshold,
                            z_threshold = z_threshold)
  # Where possible, replace the approximate conflict_z by the direct one.
  shown <- c(pars, colnames(derived))
  z <- direct_conflict_z(fit, priors)[shown]
  z[shown %in% colnames(derived)] <- NA
  direct <- !is.na(z) & shown %in% scale_priors
  # The approximation is unstable for derived quantities.
  res$summary$conflict_z[shown %in% colnames(derived)] <- NA_real_
  res$summary$conflict_z[direct] <- z[direct]
  res$summary$diagnosis <- diagnose_sensitivity(res$summary, threshold, z_threshold, direct)
  res$conflict_method <- setNames(ifelse(direct, "direct", "approximate"), shown)
  res$conflict_method[colnames(derived)] <- "none"
  psd <- prior_sd(priors)[match(shown, priors$variable)]
  psd[shown %in% colnames(derived)] <- NA_real_
  res$summary$contraction <- ifelse(is.finite(psd), 1 - res$summary$sd^2 / psd^2, NA_real_)
  res$summary <- res$summary[, c("variable", "mean", "sd", "contraction",
                                 "prior_mean_sens", "prior_sd_sens",
                                 "lik_mean_sens", "lik_sd_sens", "conflict_z",
                                 "diagnosis")]
  flat_scaled <- priors$variable[priors$dist == "flat" & priors$variable %in% scale_priors]
  structure(c(res, list(priors = priors, scale_priors = scale_priors,
                        flat = flat_scaled,
                        intercept_label = if ("(Intercept)" %in% pars) intercept_label(stats::family(fit)),
                        group_level = !fit$stan_function %in% c("stan_glm", "stan_glm.nb"))),
            class = "bmb_prior_sensitivity")
}

# Evaluates the user's `quantities` function on the posterior draws and returns
# a draws x quantities matrix.
derived_quantities <- function(fit, quantities) {
  if (!is.function(quantities)) {
    stop("`quantities` must be a function of the posterior draws, e.g. ",
         "function(d) data.frame(total = d$x1 + d$x2).", call. = FALSE)
  }
  draws <- as.matrix(fit)
  out <- quantities(as.data.frame(draws, optional = TRUE))
  if (!is.data.frame(out) && !is.matrix(out)) {
    stop("`quantities` must return a data frame or a matrix with named columns.", call. = FALSE)
  }
  out <- as.matrix(out)
  nms <- colnames(out)
  if (ncol(out) == 0L || is.null(nms) || anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms)) {
    stop("The columns returned by `quantities` must have unique names.", call. = FALSE)
  }
  if (nrow(out) != nrow(draws)) {
    stop(sprintf("`quantities` must return one row per posterior draw (%d), not %d.",
                 nrow(draws), nrow(out)), call. = FALSE)
  }
  if (is.logical(out)) out <- out + 0
  if (!is.numeric(out) || any(!is.finite(out))) {
    stop("`quantities` must return finite numbers.", call. = FALSE)
  }
  rownames(out) <- NULL
  out
}

# Core computation on draws, separated from Stan objects for testing.
# theta: draws x parameters; log_prior, log_lik: per-draw totals.
power_scaling_core <- function(theta, log_prior, log_lik, alpha = c(0.8, 1.25),
                               threshold = 0.05, z_threshold = 2) {
  theta <- as.matrix(theta)
  S <- nrow(theta)
  mu <- colMeans(theta)
  sdv <- apply(theta, 2L, sd)
  # Sensitivities are relative to the posterior SD, so they are undefined
  # for parameters with constant draws.
  sdv_div <- ifelse(sdv > 0, sdv, NA_real_)
  local <- function(lw) {
    if (sd(lw) == 0) {
      zero <- ifelse(sdv > 0, 0, NA_real_)
      return(list(mean = zero, sd = zero))
    }
    centred <- sweep(theta, 2L, mu)
    list(
      mean = as.numeric(cov(theta, lw)) / sdv_div,
      sd = as.numeric(cov(centred^2, lw)) / (2 * sdv_div^2)
    )
  }
  lp <- local(log_prior)
  ll <- local(log_lik)
  summ <- data.frame(
    variable = colnames(theta), mean = unname(mu), sd = unname(sdv),
    prior_mean_sens = lp$mean, prior_sd_sens = lp$sd,
    lik_mean_sens = ll$mean, lik_sd_sens = ll$sd,
    stringsAsFactors = FALSE
  )
  summ$conflict_z <- conflict_z(summ)
  summ$diagnosis <- diagnose_sensitivity(summ, threshold, z_threshold)

  kmax <- pareto_k_threshold(S)
  pert <- list()
  for (comp in c("prior", "likelihood")) {
    base <- if (comp == "prior") log_prior else log_lik
    for (a in alpha) {
      if (sd(base) == 0 || a == 1) {
        # Nothing to reweight: the perturbed posterior is the posterior.
        m_w <- mu
        sd_w <- sdv
        k <- -Inf
      } else {
        ps <- suppressWarnings(loo::psis((a - 1) * base, r_eff = NA))
        w <- as.numeric(stats::weights(ps, log = FALSE, normalize = TRUE))
        k <- as.numeric(loo::pareto_k_values(ps))
        m_w <- colSums(theta * w)
        sd_w <- sqrt(colSums(sweep(theta, 2L, m_w)^2 * w))
      }
      pert[[length(pert) + 1L]] <- data.frame(
        component = comp, alpha = a, variable = colnames(theta),
        mean = unname(m_w), sd = unname(sd_w),
        shift_sd = unname((m_w - mu) / sdv_div), sd_ratio = unname(sd_w / sdv_div),
        pareto_k = k, reliable = k <= kmax, stringsAsFactors = FALSE
      )
    }
  }
  pert <- do.call(rbind, pert)
  rownames(pert) <- NULL
  list(summary = summ, perturbation = pert, threshold = threshold,
       alpha = alpha, n_draws = S)
}

# Prior-data conflict statistic. In a conjugate normal model with prior
# N(m0, s0^2) and likelihood N(ybar, s^2) this equals the prior predictive
# z-score (m0 - ybar) / sqrt(s0^2 + s^2) (Box, 1980), because
# prior_sd_sens = -w/2, lik_sd_sens = -(1 - w)/2 and
# prior_mean_sens = w (1 - w) (m0 - ybar) / sigma, with w the prior's share of
# posterior precision.
conflict_z <- function(s) {
  denom <- 2 * sqrt(abs(s$prior_sd_sens * s$lik_sd_sens))
  ifelse(denom > 0, s$prior_mean_sens / denom, NA_real_)
}

# Box's (1980) z-score (m0 - b) / sqrt(s0^2 + se^2) for coefficients with a
# normal prior, with b and se from maximum likelihood. Unlike conflict_z(), it
# does not depend on the shape of the posterior, in which a conflict can hide
# as a larger residual SD. Returns NA for parameters it does not cover.
direct_conflict_z <- function(fit, priors) {
  out <- setNames(rep(NA_real_, nrow(priors)), priors$variable)
  mle <- if (identical(fit$stan_function, "stan_glm")) mle_prior_scale(fit)
  if (is.null(mle)) return(out)
  use <- priors$dist == "normal" & priors$role != "aux" &
    priors$lower == -Inf & priors$upper == Inf
  v <- priors$variable[use]
  out[v] <- (priors$location[use] - mle$est[v]) / sqrt(priors$scale[use]^2 + mle$se[v]^2)
  out
}

# Maximum-likelihood estimates and standard errors of the coefficients for the
# data of a stan_glm() fit, with the intercept at the predictor means. NULL
# when there is no usable maximum-likelihood fit. Weights multiply the
# log-likelihood in rstanarm, so they count as numbers of observations.
mle_prior_scale <- function(fit) {
  family <- stats::family(fit)
  if (family$family == "neg_binomial_2") return(NULL)
  X <- rstanarm::get_x(fit)
  X <- X[, setdiff(colnames(X), fit$dropped_cols), drop = FALSE]
  if ("(Intercept)" %in% colnames(X)) {
    slopes <- colnames(X) != "(Intercept)"
    X[, slopes] <- sweep(X[, slopes, drop = FALSE], 2L, colMeans(X[, slopes, drop = FALSE]))
  }
  y <- rstanarm::get_y(fit)
  w <- if (length(fit$weights) > 0L) fit$weights else rep(1, nrow(X))
  if (is.matrix(y)) {
    trials <- rowSums(y)
    w <- w * trials
    y <- ifelse(trials > 0, y[, 1L] / trials, 0)
  } else {
    y <- if (family$family == "binomial") binary_to_01(y) else as.numeric(y)
  }
  offset <- if (length(fit$offset) > 0L) fit$offset
  m <- tryCatch(suppressWarnings(stats::glm.fit(X, y, weights = w, offset = offset,
                                                family = family)),
                error = function(e) NULL)
  if (is.null(m) || !m$converged || m$boundary || m$rank < ncol(X)) return(NULL)
  widen <- 1
  dispersion <- 1
  if (family$family == "binomial") {
    # Fitted probabilities of 0 or 1 indicate separation.
    if (any(m$fitted.values < 1e-8 | m$fitted.values > 1 - 1e-8)) return(NULL)
  } else if (family$family != "poisson") {
    df <- sum(w) - ncol(X)
    if (df <= 0) return(NULL)
    dispersion <- sum(m$weights * m$residuals^2) / df
    widen <- stats::qt(0.975, df) / stats::qnorm(0.975)
  }
  # Full rank, so the columns have not been pivoted.
  se <- sqrt(dispersion * diag(chol2inv(m$qr$qr[seq_len(ncol(X)), , drop = FALSE])))
  list(est = m$coefficients, se = setNames(se * widen, colnames(X)))
}

# The likelihood's informativeness is measured by |lik_sd_sens| (half the
# data's share of posterior precision in a normal model). Its mean
# sensitivity is not used: jointly tempering prior and likelihood leaves the
# mean of a symmetric posterior unchanged, so lik_mean_sens = -prior_mean_sens
# there and carries no separate information.
# `direct`: is conflict_z the direct z-score? It is valid however little the
# likelihood contributes, so it is checked first; the approximation is not
# trusted when the likelihood is weak.
diagnose_sensitivity <- function(s, threshold, z_threshold = 2, direct = FALSE) {
  influence <- pmax(abs(s$prior_mean_sens), abs(s$prior_sd_sens))
  lik <- abs(s$lik_sd_sens)
  z <- abs(s$conflict_z)
  conflict <- !is.na(z) & z >= z_threshold & (direct | lik >= threshold)
  ifelse(is.na(influence) | influence < threshold, "-",
         ifelse(conflict, "prior-data conflict",
                ifelse(lik < threshold, "weak likelihood", "informative prior")))
}

#' @export
as.data.frame.bmb_prior_sensitivity <- function(x, ...) x$summary

#' @export
print.bmb_prior_sensitivity <- function(x, digits = 3, ...) {
  cat(sprintf("<bmb_prior_sensitivity> power-scaling diagnostics (%d draws, threshold %s)\n",
              x$n_draws, x$threshold))
  s <- x$summary
  num <- vapply(s, is.numeric, logical(1))
  s[num] <- lapply(s[num], function(v) round(v, digits))
  print(s, row.names = FALSE)
  flagged <- x$summary$diagnosis != "-"
  if (any(flagged)) {
    cat("\nFlagged parameters:\n")
    for (i in which(flagged)) {
      cat(sprintf("  %-20s %s\n", x$summary$variable[i], x$summary$diagnosis[i]))
    }
    unsure <- x$summary$variable[x$summary$diagnosis == "informative prior" &
                                   x$conflict_method == "approximate"]
    if (length(unsure) > 0L) {
      cat(sprintf(paste0("conflict_z is approximate for %s and can miss a conflict in small samples;\n",
                         "compare prior and posterior with plot_prior_posterior().\n"),
                  paste(unsure, collapse = ", ")))
    }
    if (any(x$conflict_method == "none")) {
      cat("Prior-data conflict is not assessed for derived quantities; check the parameters.\n")
    }
  } else {
    cat(sprintf("\nNo %s is sensitive to the prior at this threshold.\n", sensitivity_noun(x)))
  }
  p <- x$perturbation
  cat("\nFinite perturbations: posterior mean shift, in posterior SDs, when the prior or\nlikelihood is raised to the power alpha (* = unreliable importance sampling;\nrefit with sensitivity_analysis() instead):\n")
  p$label <- sprintf("%s%s", sprintf("%+.2f", p$shift_sd), ifelse(p$reliable, "", "*"))
  print_perturbation_table(p)
  if (length(x$flat) > 0L) {
    cat(sprintf("\nNote: flat priors on %s do not change under power-scaling.\n",
                paste(x$flat, collapse = ", ")))
  }
  if (!is.null(x$intercept_label)) {
    cat(sprintf("(Intercept) row: %s, the parameter its prior is placed on.\n",
                sub("(Intercept) at", "intercept at the", x$intercept_label, fixed = TRUE)))
  }
  if (isTRUE(x$group_level)) {
    cat("Group-level (decov) priors are held fixed; only population-level priors are power-scaled.\n")
  }
  invisible(x)
}

# What the rows of a prior_sensitivity() result are.
sensitivity_noun <- function(x) {
  derived <- x$conflict_method == "none"
  if (all(derived)) "derived quantity" else if (any(derived)) "parameter or derived quantity" else "parameter"
}

print_perturbation_table <- function(p) {
  p$col <- sprintf("%s a=%s", ifelse(p$component == "prior", "prior", "lik"), p$alpha)
  vars <- unique(p$variable)
  cols <- unique(p$col)
  m <- matrix("", length(vars), length(cols), dimnames = list(vars, cols))
  for (i in seq_len(nrow(p))) m[p$variable[i], p$col[i]] <- p$label[i]
  print(noquote(m))
}

#' Plot power-scaling sensitivity
#'
#' Shows how far each posterior mean moves (in posterior SDs) when the prior
#' or the likelihood is power-scaled by each `alpha`. Hollow points mark
#' importance-sampling estimates flagged as unreliable by Pareto
#' \eqn{\hat{k}}.
#'
#' @param x A `bmb_prior_sensitivity` object.
#' @param ... Unused.
#' @return A ggplot object.
#' @export
plot.bmb_prior_sensitivity <- function(x, ...) {
  p <- x$perturbation
  base <- unique(p[, c("component", "variable")])
  base$alpha <- 1
  base$shift_sd <- 0
  base$reliable <- TRUE
  d <- rbind(p[, names(base)], base)
  d$reliability <- ifelse(d$reliable, "reliable", "unreliable (Pareto k)")
  ggplot2::ggplot(d, ggplot2::aes(x = .data$alpha, y = .data$shift_sd,
                                  colour = .data$variable, group = .data$variable)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
    ggplot2::geom_line() +
    ggplot2::geom_point(ggplot2::aes(shape = .data$reliability), size = 2.5) +
    ggplot2::scale_shape_manual(values = c(reliable = 16, `unreliable (Pareto k)` = 1)) +
    ggplot2::scale_x_log10(breaks = sort(unique(d$alpha))) +
    ggplot2::facet_wrap(~component, labeller = ggplot2::as_labeller(
      c(prior = "Prior power-scaled", likelihood = "Likelihood power-scaled"))) +
    ggplot2::labs(x = "Power-scaling factor alpha (log scale)",
                  y = "Shift of posterior mean (posterior SDs)",
                  colour = "Parameter", shape = NULL,
                  title = "Power-scaling sensitivity") +
    ggplot2::theme_bw()
}

# =============================================================================
# Multi-prior refit
# =============================================================================

#' Sensitivity analysis across alternative priors
#'
#' Refits the model under each of several prior configurations and compares
#' (1) the posterior of every parameter with a reference configuration and
#' (2) out-of-sample predictive performance by PSIS-LOO or K-fold
#' cross-validation (Vehtari et al., 2017), with the standard error of each
#' difference. This is the global complement to [prior_sensitivity()], which
#' is local and needs no refitting.
#'
#' A shift of `shift_sd` means the posterior mean under a configuration
#' differs from the reference by that many reference posterior SDs;
#' `sd_ratio` compares posterior SDs. Shifts at or above `shift_threshold`
#' are flagged (a heuristic; choose it for your context).
#'
#' LOO compares predictive performance, not prior plausibility: a prior can
#' change the estimate of a parameter substantially while barely changing
#' predictions, so read both parts of the output.
#'
#' PSIS-LOO is unreliable when observations have high Pareto \eqn{\hat{k}};
#' the number of such observations is reported for each configuration. Use
#' `k_threshold` to refit those observations, or `cv = "kfold"` for K-fold
#' cross-validation (Vehtari et al., 2017).
#'
#' All configurations are validated before any model is fitted. If fitting
#' one configuration fails, the error is recorded in `errors` and the others
#' are still compared; the reference configuration must succeed.
#'
#' @inheritParams fit_model_with_prior
#' @param prior_configurations A *named* list of prior configurations (each
#'   anything accepted by `prior_config` in [fit_model_with_prior()], with
#'   `NULL` meaning rstanarm's defaults), or the bmbeR 1.x format: an
#'   unnamed list of `list(label = , prior_config = )`.
#' @param reference Name or index of the reference configuration.
#' @param metric Estimate reported per configuration: `"elpd_loo"`,
#'   `"p_loo"` or `"looic"` (with `cv = "kfold"`, the K-fold equivalents).
#' @param shift_threshold Posterior-mean shift (in reference SDs) that is
#'   flagged.
#' @param k_threshold Passed to [loo::loo()]: if not `NULL`, observations
#'   with Pareto \eqn{\hat{k}} above it are refitted exactly (slow).
#' @param cv Cross-validation method: `"loo"` (PSIS-LOO, default),
#'   `"kfold"` (refits each model `K` times; slower but does not depend on
#'   Pareto \eqn{\hat{k}}) or `"none"` (compare posteriors only). rstanarm
#'   supports neither LOO nor K-fold for models fitted with `weights`, so
#'   weighted models need `cv = "none"`.
#' @param K Number of folds when `cv = "kfold"`. `seed` determines the folds,
#'   which are the same for every configuration.
#' @param parallel Fit the configurations in parallel with
#'   [future.apply::future_lapply()]? Choose the backend with
#'   `future::plan()`, e.g. `future::plan("multisession", workers = 4)`.
#'   Each worker runs its chains according to `cores` (or
#'   `options(mc.cores)` in the worker), so keep workers x cores within the
#'   number of CPU cores. Data-masked arguments such as `weights = w` must
#'   refer to columns of `data`.
#' @param keep_fits Keep the fitted models in the result?
#' @param ... Further arguments passed to [fit_model_with_prior()]
#'   (including `on_nonconvergence` and `convergence_args`) and from there to
#'   [rstanarm::stan_glm()].
#'
#' @return An object of class `bmb_sensitivity` with elements `summary`
#'   (posterior summaries by configuration and parameter), `comparison` (a
#'   data frame of paired ELPD differences, as in [loo::loo_compare()], with
#'   one row per configuration and the column `n_high_k`; `NULL` when
#'   `cv = "none"`), `metric`
#'   (named vector of the chosen estimate), `converged` (named logical), `loo`
#'   (list of loo or kfold objects), `cv`, `errors` (named character vector of
#'   failed configurations) and, if `keep_fits = TRUE`, `fits`. Use
#'   `as.data.frame()` for the posterior summaries.
#' @references
#' Vehtari, A., Gelman, A., & Gabry, J. (2017). Practical Bayesian model
#' evaluation using leave-one-out cross-validation and WAIC. *Statistics and
#' Computing*, 27(5), 1413–1432. \doi{10.1007/s11222-016-9696-4}
#' @examples
#' \donttest{
#' data(kidiq, package = "rstanarm")
#' sens <- sensitivity_analysis(
#'   kidiq, kid_score ~ mom_iq,
#'   prior_configurations = list(
#'     default = NULL,
#'     tight   = prior_config(slope = prior_spec("normal", 0, 0.1))
#'   ),
#'   chains = 2, iter = 1000, refresh = 0
#' )
#' sens
#' plot(sens)
#' }
#' @export
sensitivity_analysis <- function(data, formula, prior_configurations,
                                 family = gaussian(),
                                 chains = 4, iter = 2000, seed = 1234,
                                 reference = 1L,
                                 metric = c("elpd_loo", "p_loo", "looic"),
                                 shift_threshold = 0.5, k_threshold = NULL,
                                 cv = c("loo", "kfold", "none"), K = 10L,
                                 parallel = FALSE, keep_fits = TRUE, ...) {
  metric <- match.arg(metric)
  cv <- match.arg(cv)
  env <- parent.frame()
  data_expr <- substitute(data)
  dots <- capture_dots(...)
  own <- intersect(names(dots), c("on_nonconvergence", "convergence_args"))
  fit_opts <- dots[own]
  dots <- dots[setdiff(names(dots), own)]
  on_nonconvergence <- match.arg(fit_opts$on_nonconvergence %||% "warn",
                                 c("warn", "error", "ignore"))
  convergence_args <- fit_opts$convergence_args %||% list()
  if (!is.logical(parallel) || length(parallel) != 1L || is.na(parallel)) {
    stop("`parallel` must be TRUE or FALSE.", call. = FALSE)
  }
  if (parallel && !requireNamespace("future.apply", quietly = TRUE)) {
    stop("`parallel = TRUE` needs the future.apply package.", call. = FALSE)
  }
  if (cv == "kfold") {
    validate_positive_integer(K, "K")
    if (K < 2L) stop("`K` must be at least 2.", call. = FALSE)
  }
  validate_numeric(shift_threshold, "shift_threshold", positive = TRUE)
  validate_seed(seed)
  if (cv != "none" && !is.null(dots$weights)) {
    stop("rstanarm supports neither LOO nor K-fold cross-validation for models fitted ",
         "with `weights`; use cv = \"none\" to compare the posteriors only.", call. = FALSE)
  }

  validate_data_formula(data, formula)
  family <- normalize_family(family, env)
  configs <- normalize_configurations(prior_configurations)
  labels <- names(configs)
  ref <- if (is.character(reference)) match(reference, labels) else
    if (is.numeric(reference) && length(reference) == 1L && !is.na(reference) &&
        reference == round(reference)) as.integer(reference) else NA_integer_
  if (length(ref) != 1L || is.na(ref) || ref < 1L || ref > length(configs)) {
    stop("`reference` must name or index one of the prior configurations.", call. = FALSE)
  }
  # Validate every configuration before spending time on any fit.
  design <- model_design(formula, data, dots, env)
  for (i in seq_along(configs)) {
    tryCatch(prepare_prior_config(configs[[i]], formula, data, design), error = function(e) {
      stop(sprintf("Prior configuration '%s': %s", labels[i], conditionMessage(e)), call. = FALSE)
    })
  }

  # In parallel workers the user's environment is not available, so the data
  # are passed by value there and the stored call is pointed back to the
  # user's data name afterwards.
  call_data <- data_call_arg(data, data_expr, env)
  fit_one <- function(i) {
    message(sprintf("Fitting configuration %d/%d: '%s'", i, length(configs), labels[i]))
    tryCatch({
      fit <- fit_glm_with_priors(data, formula, family, configs[[i]], chains = chains,
                                 iter = iter, seed = seed, dots = dots,
                                 data_expr = if (parallel) NULL else data_expr, env = env,
                                 on_nonconvergence = on_nonconvergence,
                                 convergence_args = convergence_args)
      cv_obj <- if (cv == "none") {
        NULL
      } else if (cv == "kfold") {
        # The same folds for every configuration, so that differences are paired.
        withr::with_seed(seed, suppressMessages(loo::kfold(fit, K = K)))
      } else if (is.null(k_threshold)) {
        suppressWarnings(loo::loo(fit))
      } else {
        loo::loo(fit, k_threshold = k_threshold)
      }
      if (parallel && is.name(call_data)) fit$call$data <- call_data
      list(fit = fit, cv = cv_obj)
    }, error = function(e) e)
  }
  results <- if (parallel) {
    future.apply::future_lapply(seq_along(configs), fit_one, future.seed = TRUE)
  } else {
    lapply(seq_along(configs), fit_one)
  }

  fits <- vector("list", length(configs))
  names(fits) <- labels
  loos <- fits
  errors <- character()
  converged <- setNames(rep(NA, length(configs)), labels)
  for (i in seq_along(configs)) {
    res <- results[[i]]
    if (inherits(res, "error")) {
      if (i == ref) {
        stop(sprintf("The reference configuration '%s' failed: %s", labels[i],
                     conditionMessage(res)), call. = FALSE)
      }
      errors[labels[i]] <- conditionMessage(res)
      warning(sprintf("Configuration '%s' failed and is left out: %s", labels[i],
                      conditionMessage(res)), call. = FALSE)
      next
    }
    fits[[i]] <- res$fit
    loos[i] <- list(res$cv)
    converged[i] <- attr(res$fit, "bmb_convergence")$converged
  }
  ok <- !vapply(fits, is.null, logical(1))
  fits <- fits[ok]
  loos <- loos[ok]
  converged <- converged[ok]
  ok_labels <- labels[ok]

  summ <- do.call(rbind, lapply(seq_along(fits), function(i) {
    d <- as.matrix(fits[[i]])
    data.frame(config = ok_labels[i], variable = colnames(d),
               mean = colMeans(d), sd = apply(d, 2L, sd),
               q2.5 = apply(d, 2L, stats::quantile, 0.025),
               q97.5 = apply(d, 2L, stats::quantile, 0.975),
               stringsAsFactors = FALSE)
  }))
  ref_s <- summ[summ$config == labels[ref], ]
  idx <- match(summ$variable, ref_s$variable)
  summ$shift_sd <- (summ$mean - ref_s$mean[idx]) / ref_s$sd[idx]
  summ$sd_ratio <- summ$sd / ref_s$sd[idx]
  summ$flag <- !is.na(summ$shift_sd) & abs(summ$shift_sd) >= shift_threshold
  rownames(summ) <- NULL

  est_row <- if (cv == "none") NA_character_ else cv_estimate_name(metric, cv)
  metric_vals <- vapply(loos, function(l) {
    if (is.null(l)) NA_real_ else l$estimates[est_row, "Estimate"]
  }, numeric(1))
  comparison <- if (cv != "none" && length(loos) > 1L) compare_loos(loos, cv) else NULL

  structure(list(
    summary = summ, comparison = comparison, metric = metric_vals,
    metric_name = est_row, converged = converged, loo = loos, cv = cv,
    errors = errors, fits = if (keep_fits) fits else NULL, reference = labels[ref],
    shift_threshold = shift_threshold
  ), class = "bmb_sensitivity")
}

# Row of a loo or kfold `estimates` matrix that corresponds to `metric`.
cv_estimate_name <- function(metric, cv) {
  if (cv == "loo") return(metric)
  c(elpd_loo = "elpd_kfold", p_loo = "p_kfold", looic = "kfoldic")[[metric]]
}

# Number of observations whose Pareto k exceeds the sample-size dependent
# threshold (NA for K-fold, which does not use importance sampling).
n_high_pareto_k <- function(l) {
  if (is.null(l$diagnostics$pareto_k)) return(NA_integer_)
  k <- l$diagnostics$pareto_k
  S <- attr(l, "dims")[1L] %||% 4000
  sum(k > pareto_k_threshold(S))
}

# Paired comparison with the same definitions as loo::loo_compare(),
# computed directly so the result does not depend on that function's output
# format (a matrix before loo 2.10, a data frame afterwards).
compare_loos <- function(loos, cv = "loo") {
  col <- if (cv == "kfold") "elpd_kfold" else "elpd_loo"
  pw <- lapply(loos, function(l) l$pointwise[, col])
  elpd <- vapply(pw, sum, numeric(1))
  best <- which.max(elpd)
  diffs <- lapply(pw, function(x) x - pw[[best]])
  p_row <- if (cv == "kfold") "p_kfold" else "p_loo"
  out <- data.frame(
    elpd_diff = vapply(diffs, sum, numeric(1)),
    se_diff = vapply(diffs, function(d) sqrt(length(d)) * sd(d), numeric(1)),
    elpd = elpd,
    se_elpd = vapply(loos, function(l) l$estimates[col, "SE"], numeric(1)),
    p_eff = vapply(loos, function(l) {
      if (p_row %in% rownames(l$estimates)) l$estimates[p_row, "Estimate"] else NA_real_
    }, numeric(1)),
    n_high_k = vapply(loos, n_high_pareto_k, integer(1)),
    row.names = names(loos)
  )
  names(out)[names(out) == "elpd"] <- col
  names(out)[names(out) == "se_elpd"] <- paste0("se_", col)
  names(out)[names(out) == "p_eff"] <- p_row
  out[order(-out[[col]]), , drop = FALSE]
}

normalize_configurations <- function(x) {
  if (inherits(x, c("bmb_prior_config", "bmb_prior"))) {
    stop("`prior_configurations` must be a named list of configurations, e.g. ",
         "list(default = NULL, mine = prior_config(...)), not a single configuration.",
         call. = FALSE)
  }
  if (!is.list(x) || length(x) == 0L) {
    stop("`prior_configurations` must be a non-empty list.", call. = FALSE)
  }
  legacy <- vapply(x, function(el) is.list(el) && all(c("label", "prior_config") %in% names(el)),
                   logical(1))
  if (all(legacy)) {
    labels <- vapply(x, function(el) as.character(el$label), character(1))
    configs <- lapply(x, function(el) el$prior_config)
  } else if (any(legacy)) {
    stop("Mixing the bmbeR 1.x list(label, prior_config) format with named ",
         "configurations is not supported.", call. = FALSE)
  } else {
    labels <- names(x)
    if (is.null(labels) || any(!nzchar(labels))) {
      stop("`prior_configurations` must be a named list, e.g. ",
           "list(default = NULL, tight = prior_config(...)).", call. = FALSE)
    }
    configs <- x
  }
  if (anyDuplicated(labels)) stop("Configuration names must be unique.", call. = FALSE)
  configs <- lapply(configs, as_prior_config)
  names(configs) <- labels
  configs
}

#' @export
as.data.frame.bmb_sensitivity <- function(x, ...) x$summary

#' @export
print.bmb_sensitivity <- function(x, digits = 3, ...) {
  cat(sprintf("<bmb_sensitivity> %d prior configurations (reference: '%s')\n",
              length(x$metric), x$reference))
  if (length(x$errors) > 0L) {
    cat("  ! Failed and left out:", paste(names(x$errors), collapse = ", "), "\n")
  }
  if (any(!x$converged, na.rm = TRUE)) {
    cat("  ! Convergence failed for:", paste(names(x$converged)[which(!x$converged)], collapse = ", "), "\n")
  }
  s <- x$summary
  cat("\nPosterior means by configuration (shift in reference posterior SDs):\n")
  vars <- unique(s$variable)
  cfgs <- unique(s$config)
  m <- matrix("", length(vars), length(cfgs), dimnames = list(vars, cfgs))
  for (i in seq_len(nrow(s))) {
    lab <- sprintf("%s", signif(s$mean[i], digits))
    if (s$config[i] != x$reference) {
      lab <- sprintf("%s (%+.2f%s)", lab, s$shift_sd[i], if (s$flag[i]) "!" else "")
    }
    m[s$variable[i], s$config[i]] <- lab
  }
  print(noquote(m))
  if (any(s$flag)) {
    cat(sprintf("  ! = shift of at least %s posterior SDs\n", x$shift_threshold))
  }
  if (!is.null(x$comparison)) {
    cv <- x$cv %||% "loo"
    label <- if (cv == "kfold") "K-fold cross-validation" else "PSIS-LOO"
    cat(sprintf("\nPredictive comparison (%s; differences relative to the best):\n", label))
    cmp <- x$comparison
    num <- vapply(cmp, is.numeric, logical(1)) & names(cmp) != "n_high_k"
    cmp[num] <- lapply(cmp[num], round, 1)
    if (all(is.na(cmp$n_high_k))) cmp$n_high_k <- NULL
    print(cmp)
    cat("  |elpd_diff| smaller than ~2 se_diff is not a meaningful difference.\n")
    if (any(cmp$n_high_k > 0L, na.rm = TRUE)) {
      cat("  ! Some observations have high Pareto k (n_high_k), so PSIS-LOO is unreliable for\n",
          "   those configurations. Use k_threshold = 0.7 or cv = \"kfold\".\n")
    }
  } else if (identical(x$cv, "none")) {
    cat("\nNo predictive comparison (cv = \"none\").\n")
  }
  invisible(x)
}

#' Plot posterior intervals across prior configurations
#'
#' @param x A `bmb_sensitivity` object.
#' @param pars Parameters to show (default: all).
#' @param ... Unused.
#' @return A ggplot object.
#' @export
plot.bmb_sensitivity <- function(x, pars = NULL, ...) {
  s <- x$summary
  if (!is.null(pars)) s <- s[s$variable %in% pars, ]
  s$config <- factor(s$config, levels = rev(unique(x$summary$config)))
  ggplot2::ggplot(s, ggplot2::aes(y = .data$config, x = .data$mean,
                                  xmin = .data$q2.5, xmax = .data$q97.5,
                                  colour = .data$config)) +
    ggplot2::geom_pointrange() +
    ggplot2::facet_wrap(~variable, scales = "free_x") +
    ggplot2::labs(x = "Posterior mean and 95% interval", y = NULL,
                  title = "Posterior sensitivity to the prior") +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "none")
}
