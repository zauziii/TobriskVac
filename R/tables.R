# Descriptive point estimates only. Every row specifies its own denominator.
describe_one <- function(d, exposure) {
  groups <- split(seq_len(nrow(d)), list(d$wave, d[[exposure]]), drop = TRUE)
  factors <- c("sex", "maritalstatus_bin", "educ_tertiles", "mother_tongue", "involvement_attend_j")
  binary <- c(outcomes, "event_3doses", "any_case", "before_first", "between_doses")
  parts <- lapply(groups, function(idx) {
    z <- d[idx, , drop = FALSE]
    measure <- function(v, level, values, percent) {
      ok <- !is.na(values)
      value <- if (any(ok)) stats::weighted.mean(values[ok], z$weight[ok]) else NA_real_
      data.frame(variable = v, level = level, statistic = if (percent) "percent" else "mean",
                 denominator = sum(ok), estimate = if (percent) 100 * value else value)
    }
    continuous <- lapply(c("age_cont", "educ_years"), function(v) measure(v, "", z[[v]], FALSE))
    flags <- lapply(binary, function(v) measure(v, "yes", z[[v]], TRUE))
    categories <- lapply(factors, function(v) {
      do.call(rbind, lapply(levels(z[[v]]), function(k) measure(v, k, z[[v]] == k, TRUE)))
    })
    data.frame(exposure = exposure, group = as.character(z[[exposure]][1]),
               wave = as.character(z$wave[1]), do.call(rbind, c(continuous, categories, flags)))
  })
  do.call(rbind, parts)
}

pool_descriptions <- function(tables) {
  combined <- dplyr::bind_rows(tables)
  by_group <- dplyr::group_by(combined, exposure, wave, group, variable, level, statistic)
  dplyr::summarise(by_group,
    n_min = min(denominator), n_max = max(denominator),
    sets_used = sum(!is.na(estimate)),
    weighted_estimate = if (all(is.na(estimate))) NA_real_ else mean(estimate, na.rm = TRUE),
    .groups = "drop"
  )
}

run_models <- function(des, imp, cfg) {
  old <- options(contrasts = c("contr.treatment", "contr.poly"))
  on.exit(options(old), add = TRUE)
  plan <- model_plan(des$variables, cfg$exploratory)
  m <- if (is.null(imp)) 1L else imp$m
  fits <- summaries <- vector("list", m)
  for (i in seq_len(m)) {
    message("Survey models on dataset ", i, " of ", m)
    completed <- complete_design(des, imp, i)
    fits[[i]] <- fit_models(completed, plan)
    summaries[[i]] <- dplyr::bind_rows(lapply(exposures, function(v) describe_one(completed$variables, v)))
  }
  list(estimates = pool_models(fits, plan), table = pool_descriptions(summaries))
}
