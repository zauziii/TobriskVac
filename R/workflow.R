save_csv <- function(x, out, file) {
  utils::write.csv(x, file.path(out, file), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

save_plot <- function(plot, out, name, width, height) {
  ggplot2::ggsave(file.path(out, name), plot = plot, width = width, height = height,
                  units = "in", dpi = 300, bg = "white")
}

save_traces <- function(imp, out) {
  grDevices::pdf(file.path(out, "imputation_traces.pdf"), width = 10, height = 8)
  on.exit(grDevices::dev.off(), add = TRUE)
  print(graphics::plot(imp))
}

export_imputation <- function(imp, out, demo) {
  if (is.null(imp)) return(invisible(NULL))
  pred <- data.frame(variable = names(imp$method), method = unname(imp$method), imp$predictorMatrix)
  save_csv(pred, out, "imputation_predictors.csv")
  if (NROW(imp$loggedEvents)) save_csv(imp$loggedEvents, out, "imputation_events.csv")
  save_plot(propplot(imp, demo = demo), out, "imputation_proportions.png", 10, 7)
  if (imp$iteration >= 2L) save_traces(imp, out)
}

run_analysis <- function(cfg = settings(), demo = FALSE, audit_only = FALSE) {
  check_settings(cfg)
  packages <- check_packages(real_data = !demo, audit_only = audit_only)
  type <- if (demo) "synthetic" else "registry"
  if (demo) {
    source("tests/synthetic.R", local = TRUE)
    inputs <- synthetic_inputs()
  } else {
    inputs <- read_inputs(cfg)
  }
  message("Cleaning and linking ", type, " data")
  cohort <- prepare_cohort(inputs, cfg)
  rm(inputs)
  prefix <- paste(type, if (audit_only) "audit" else "analysis", format(Sys.time(), "%Y%m%d-%H%M%S"), sep = "-")
  out <- file.path(path.expand(cfg$output_dir), prefix)
  if (dir.exists(out)) out <- tempfile(pattern = paste0(prefix, "-"), tmpdir = dirname(out))
  if (!dir.create(out, recursive = TRUE)) stop("Unable to create the output folder.")
  message("Output folder: ", out)
  save_csv(cohort$flow, out, "cohort_flow.csv")
  save_csv(cohort$registry, out, "registry_audit.csv")
  save_csv(cohort$missingness, out, "missingness.csv")
  save_csv(cohort$intervals, out, "dose_intervals.csv")
  save_csv(cohort$products, out, "vaccine_products.csv")
  save_csv(cohort$dose_counts, out, "dose_counts.csv")
  metadata <- c(
    paste("Source", type), paste("Audit only", audit_only),
    if (!demo) paste(names(cfg$files), basename(cfg$files)),
    paste("Dose endpoint", if (is.null(cfg$dose_end)) "end of extract" else format(cfg$dose_end)),
    paste("TTR after", cfg$infection_start, "through", min(c(cfg$infection_end, cfg$dose_end))),
    paste("COVID code if present", cfg$covid_code),
    paste("Deduplicate nonempty batches", cfg$deduplicate_batches),
    paste("Batch table checksum", unname(tools::md5sum(cfg$batches))),
    paste("Exploratory models", cfg$exploratory), paste("Age spline df", cfg$age_df),
    paste("Requested m", cfg$m, "iterations", cfg$maxit, "seed", cfg$seed),
    paste(packages, vapply(packages, function(p) as.character(utils::packageVersion(p)), character(1))),
    paste("R", getRversion())
  )
  writeLines(metadata, file.path(out, "run_settings.txt"))
  if (!audit_only) {
    des <- make_design(cohort, cfg)
    save_csv(age_check(des), out, "age_wald_test.csv")
    save_plot(age_plot(des$variables, demo), out, "age_distribution.png", 8.5, 3.8)
    message("Checking missing tobacco responses")
    imp <- impute_tobacco(des$variables, cfg)
    export_imputation(imp, out, demo)
    results <- run_models(des, imp, cfg)
    estimates <- results$estimates
    save_csv(estimates[!estimates$exploratory, ], out, "prevalence_ratios.csv")
    if (cfg$exploratory) save_csv(estimates[estimates$exploratory, ], out, "exploratory_timing.csv")
    save_csv(results$table, out, "weighted_characteristics.csv")
    save_plot(forest_plot(estimates, demo), out, "adjusted_prevalence_ratios.png", 11, 5.1)
  }
  writeLines(paste("Completed", type, if (audit_only) "audit" else "analysis"), file.path(out, "COMPLETE.txt"))
  message("Completed ", type, " run. Results in ", out)
  invisible(out)
}
