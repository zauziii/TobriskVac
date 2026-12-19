model_plan <- function(d, exploratory = FALSE) {
  specs <- list()
  for (exposure in exposures) {
    for (outcome in outcomes) {
      age_sex <- c(exposure, "sex", age_terms(d))
      adjusted <- c(age_sex, adjusters)
      rhs <- list(M1 = exposure, M2 = age_sex, M3 = adjusted)
      if (exploratory) {
        if (!all(d$timing_ok)) rhs$M3_timing <- adjusted
        rhs$M4 <- c(adjusted, "pre")
        if (outcome == "event_2doses") {
          rhs$M5 <- c(adjusted, "gap")
          rhs$M6 <- c(adjusted, "pre", "gap")
        }
      }
      for (model in names(rhs)) {
        terms <- rhs[[model]]
        stopifnot(!any(terms %in% c(outcomes, "event_3doses")))
        key <- paste(exposure, outcome, model, sep = "/")
        specs[[key]] <- list(exposure = exposure, outcome = outcome, model = model,
                             timing = !model %in% c("M1", "M2", "M3"),
                             formula = stats::reformulate(terms, response = outcome))
      }
    }
  }
  specs
}

# The age/sex diagnostic uses only fully observed variables on the analysis domain.
age_check <- function(des) {
  linear <- survey::svyglm(event_2doses ~ sex + age_cont, design = des,
                           family = stats::quasipoisson(link = "log"))
  curved <- survey::svyglm(stats::reformulate(c("sex", age_terms(des$variables)), "event_2doses"),
                           design = des, family = stats::quasipoisson(link = "log"))
  test <- stats::anova(linear, curved, method = "Wald", test = "F", force = TRUE)
  data.frame(outcome = "event_2doses", n = nrow(des$variables), statistic = as.numeric(test$Ftest),
             df1 = test$df, df2 = test$ddf, p_value = as.numeric(test$p))
}

fit_one <- function(des, spec) {
  d <- des$variables
  exposure <- spec$exposure
  outcome <- spec$outcome
  label <- paste(exposure, outcome, spec$model)
  if (length(unique(d[[outcome]])) != 2L) stop(label, " has no outcome variation.")
  if (any(table(d[[exposure]], d[[outcome]])[, "1"] == 0L)) {
    stop(label, " has an exposure group with no events. Inspect sparse cells.")
  }
  fit <- survey::svyglm(spec$formula, design = des, family = stats::quasipoisson(link = "log"),
                        na.action = stats::na.fail)
  beta <- stats::coef(fit)
  if (!fit$converged || any(!is.finite(beta)) || fit$rank != length(beta) ||
      fit$df.residual <= 0 || stats::nobs(fit) != nrow(d)) {
    stop("Check convergence, rank, degrees of freedom or sample loss in ", label)
  }
  # Keep the survey covariance of each exposure contrast, not the full fitted data.
  groups <- levels(d[[exposure]])
  terms <- paste0(exposure, groups[-1L])
  if (!all(terms %in% names(beta))) stop("Unexpected reference or contrast coding in ", label)
  V <- stats::vcov(fit)[terms, terms, drop = FALSE]
  if (any(!is.finite(V)) || any(diag(V) <= 0)) stop("Invalid survey covariance in ", label)
  list(beta = beta[terms], V = V, df = fit$df.residual, groups = groups,
       n = nrow(d), events = sum(d[[outcome]]), above_one = sum(stats::fitted(fit) > 1))
}

fit_models <- function(des, specs) {
  if (any(vapply(specs, function(s) s$timing, logical(1)))) {
    timing <- des[des$variables$timing_ok, ]
  }
  lapply(specs, function(s) fit_one(if (s$timing) timing else des, s))
}

pool_model <- function(fits, spec) {
  first <- fits[[1]]
  same <- vapply(fits, function(f) {
    identical(names(f$beta), names(first$beta)) && identical(f$n, first$n) &&
      identical(f$events, first$events) && identical(f$df, first$df)
  }, logical(1))
  if (!all(same)) stop("Sample, model rank or coefficient names changed across imputations.")
  if (length(fits) > 1L) {
    pooled <- mitools::MIcombine(lapply(fits, function(f) f$beta),
                                lapply(fits, function(f) f$V), df.complete = first$df)
    beta <- pooled$coefficients
    se <- sqrt(diag(pooled$variance))
    df <- pooled$df
  } else {
    beta <- first$beta
    se <- sqrt(diag(first$V))
    df <- first$df
  }
  margin <- stats::qt(0.975, df = df) * se
  if (any(!is.finite(margin))) stop("Invalid inference. Check model and imputation diagnostics.")
  data.frame(
    exposure = spec$exposure, group = first$groups[-1L], reference = first$groups[1L],
    outcome = spec$outcome, model = spec$model, exploratory = spec$timing,
    n = first$n, events = first$events, datasets = length(fits),
    PR = exp(beta), lower_95 = exp(beta - margin), upper_95 = exp(beta + margin),
    log_PR = beta, SE_log = se, df = df,
    p_value = 2 * stats::pt(-abs(beta / se), df = df),
    max_fitted_above_1 = max(vapply(fits, function(f) f$above_one, numeric(1))),
    row.names = NULL
  )
}

pool_models <- function(results, specs) {
  rows <- lapply(names(specs), function(key) {
    pool_model(lapply(results, function(x) x[[key]]), specs[[key]])
  })
  do.call(rbind, rows)
}
