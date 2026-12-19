make_design <- function(cohort, cfg) {
  x <- cohort$data
  if (any(cohort$flow$matched_doses == 0L) || any(cohort$flow$analysis_n == 0L)) {
    stop("A wave has no matched vaccination records or no eligible observations. Review cohort_flow.csv.")
  }
  if (any(cohort$flow$matched_cases == 0L)) {
    if (cfg$exploratory) stop("Check TTR coverage in both waves before fitting timing models.")
    warning("A wave has no linked TTR cases. Check TTR coverage before interpreting case summaries.")
  }
  # Establish the design before restricting to the complete-covariate domain.
  full <- survey::svydesign(ids = ~1, strata = ~stratum, weights = ~weight,
                            fpc = ~fpc, data = x)
  des <- full[x$eligible, ]
  d <- droplevels(des$variables)
  for (v in outcomes) {
    if (length(unique(d[[v]])) < 2L) stop("No outcome variation in ", v)
  }
  for (v in c("sex", adjusters, tobacco_vars)) {
    if (nlevels(d[[v]]) < 2L) stop("Insufficient observed categories for ", v)
  }
  if (levels(d$smoking_status)[1] != "never smoker" || levels(d$snus_status)[1] != "never user") {
    stop("A reference group is absent. Check the coding and analytic sample.")
  }
  if (any(!is.finite(d$age_cont)) || length(unique(d$age_cont)) <= cfg$age_df) {
    stop("Check age values and spline degrees of freedom.")
  }
  # Age is fully observed on this domain. Use the same basis for every fit.
  age <- splines::ns(d$age_cont, df = cfg$age_df)
  age_names <- paste0("age_ns", seq_len(ncol(age)))
  d[age_names] <- as.data.frame(unclass(age))
  des$variables <- d
  des
}

age_terms <- function(x) grep("^age_ns[0-9]+$", names(x), value = TRUE)

impute_tobacco <- function(d, cfg) {
  targets <- tobacco_vars[vapply(d[tobacco_vars], anyNA, logical(1))]
  if (!length(targets)) return(NULL)
  # Wave is encoded in the joint wave-by-stratum factor. Both dose thresholds
  # predict missing tobacco status but are never imputed or used to predict each other.
  vars <- c(tobacco_vars, "sex", age_terms(d), adjusters, "stratum", outcomes)
  a <- d[vars]
  a$log_weight <- log(d$weight)
  if (cfg$exploratory) {
    # A shared missingness indicator avoids identical "unknown" dummy columns.
    for (v in c("pre", "gap")) a[[v]] <- as.integer(d$timing_ok & d[[v]] == 1L)
    if (!all(d$timing_ok)) a$timing_unknown <- as.integer(!d$timing_ok)
  }
  method <- setNames(rep("", ncol(a)), names(a))
  method[targets] <- vapply(a[targets], function(x) {
    if (nlevels(x) == 2L) "logreg" else "polyreg"
  }, character(1))
  pred <- matrix(0L, ncol(a), ncol(a), dimnames = list(names(a), names(a)))
  pred[targets, ] <- 1L
  diag(pred) <- 0L
  imp <- mice::mice(a, method = method, predictorMatrix = pred,
                    m = cfg$m, maxit = cfg$maxit, seed = cfg$seed,
                    nnet.MaxNWts = 10000, printFlag = FALSE)
  if (any(imp$method[targets] == "")) stop("MICE removed a target. Review missingness and collinearity.")
  if (NROW(imp$loggedEvents) > 0L) warning("Review imputation_events.csv before using the estimates.")
  imp
}

complete_design <- function(design, imp, index) {
  if (!is.null(imp)) {
    completed <- mice::complete(imp, action = index)
    design$variables[tobacco_vars] <- completed[tobacco_vars]
  }
  if (anyNA(design$variables[tobacco_vars])) stop("Unresolved tobacco data after imputation.")
  design
}
