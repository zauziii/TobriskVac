# Run from the project root. Use --demo for synthetic inputs, --audit for counts only.
source("R/load.R", local = TRUE)
main <- function(args) {
  allowed <- c("--demo", "--audit", "--exploratory")
  if (!all(args %in% allowed)) stop("Supported flags: ", paste(allowed, collapse = ", "))
  cfg <- settings()
  demo <- "--demo" %in% args
  if (demo) {
    cfg$m <- 3L
    cfg$maxit <- 3L
  }
  if ("--exploratory" %in% args) cfg$exploratory <- TRUE
  run_analysis(cfg, demo = demo, audit_only = "--audit" %in% args)
}
main(if (interactive()) character() else commandArgs(trailingOnly = TRUE))
