figure_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "#E4EAEE", linewidth = 0.35),
      panel.spacing = grid::unit(1.4, "lines"),
      strip.text = ggplot2::element_text(face = "bold", colour = "#233A50", hjust = 0),
      strip.background = ggplot2::element_rect(fill = "#F0F5F7", colour = NA),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(face = "bold", size = 16, colour = "#163149"),
      plot.subtitle = ggplot2::element_text(colour = "#475F72", margin = ggplot2::margin(b = 14)),
      plot.caption = ggplot2::element_text(hjust = 0, colour = "#475F72"),
      plot.margin = ggplot2::margin(16, 20, 14, 16),
      axis.text = ggplot2::element_text(colour = "#213548"),
      legend.position = "bottom"
    )
}

forest_plot <- function(estimates, demo = FALSE) {
  z <- estimates[estimates$model == "M3", ]
  label <- c("daily smoker" = "Daily smoker", "occasional" = "Occasional smoker",
             "former smoker" = "Former smoker", "current user" = "Current snus user",
             "former user" = "Former snus user")
  z$comparison <- factor(label[z$group], levels = rev(unname(label)))
  z$threshold <- factor(z$outcome, outcomes, c("At least one dose", "At least two doses"))
  z$value <- sprintf("%.2f  (%.2f to %.2f)", z$PR, z$lower_95, z$upper_95)
  limits <- range(log(c(z$lower_95, z$upper_95, 1)))
  span <- max(diff(limits), 0.15)
  ticks <- sort(unique(c(1, pretty(exp(limits), n = 4))))
  ticks <- ticks[ticks >= exp(limits[1] - span * 0.08) & ticks <= exp(limits[2] + span * 0.08)]
  z$text_x <- exp(limits[2] + 0.10 * span)
  note <- if (demo) "Synthetic example only" else "FinSote 2018 and 2020"
  ggplot2::ggplot(z, ggplot2::aes(x = PR, y = comparison)) +
    ggplot2::facet_wrap(~threshold, nrow = 1) +
    ggplot2::geom_vline(xintercept = 1, colour = "#758592", linetype = "dashed") +
    ggplot2::geom_hline(yintercept = 2.5, colour = "#DFE7EC") +
    ggplot2::geom_segment(ggplot2::aes(x = lower_95, xend = upper_95, yend = comparison),
                          linewidth = 0.9, colour = "#167672", lineend = "round") +
    ggplot2::geom_point(shape = 21, size = 3.4, fill = "#167672", colour = "white", stroke = 0.7) +
    ggplot2::geom_text(ggplot2::aes(x = text_x, label = value), hjust = 0, size = 3.3,
                       colour = "#1A3448") +
    ggplot2::scale_x_log10(breaks = ticks, limits = exp(limits + c(-0.08, 0.96) * span),
                           expand = c(0, 0)) +
    ggplot2::labs(
      title = "Vaccination uptake by smoking and snus use",
      subtitle = sprintf("%s    |    Adjusted prevalence ratios and 95%% confidence intervals    |    N = %s",
                         note, format(unique(z$n), big.mark = ",")),
      x = "Prevalence ratio (log scale)", y = NULL,
      caption = paste("Model 3 compares smokers with never smokers and snus users with never users.",
                      "The dashed line marks equal prevalence.", sep = "\n")
    ) +
    figure_theme()
}

age_plot <- function(x, demo) {
  ggplot2::ggplot(x, ggplot2::aes(x = age_cont)) +
    ggplot2::geom_histogram(binwidth = 5, boundary = 0, colour = "white", fill = "#216E78") +
    ggplot2::facet_wrap(~wave, nrow = 1) +
    ggplot2::labs(title = "Age in the analysis sample", x = "Age in years", y = "Participants",
                  subtitle = if (demo) "Synthetic example only" else "Unweighted counts by survey wave") +
    figure_theme()
}

# Compare the observed entries with only the originally missing cells in each chain.
# The standard MICE setup used here imputes all and only the missing cells.
propplot <- function(x, formula, facet = c("wrap", "grid"), ..., demo = FALSE) {
  facet <- match.arg(facet)
  eligible <- names(x$method)[x$method != "" & vapply(x$data, is.factor, logical(1))]
  vars <- eligible
  by <- character()
  if (!missing(formula)) {
    if (!inherits(formula, "formula") || length(formula) != 3L) stop("Use variable ~ group.")
    vars <- all.vars(formula[[2]])
    by <- setdiff(all.vars(formula[[3]]), ".imp")
  }
  if (!length(vars) || !all(vars %in% eligible)) stop("Select imputed categorical variables.")
  if (!all(by %in% names(x$data)) || anyNA(x$data[by])) stop("Groups must be fully observed columns.")
  group <- if (length(by)) interaction(x$data[by], drop = TRUE, sep = " / ") else factor(rep("All", nrow(x$data)))
  rows <- lapply(vars, function(v) {
    original <- x$data[[v]]
    missing <- is.na(original)
    imputed <- x$imp[[v]]
    if (!identical(as.logical(x$where[, v]), missing)) stop("Custom imputation masks are unsupported.")
    lev <- levels(original)
    props <- function(values) {
      if (!length(values)) return(rep(NA_real_, length(lev)))
      as.numeric(table(factor(values, levels = lev))) / length(values)
    }
    by_group <- lapply(levels(group), function(g) {
      idx <- group == g
      if (!any(idx & missing)) return(NULL)
      simulated <- vapply(imputed, function(column) props(column[idx[missing]]), numeric(length(lev)))
      data.frame(variable = v, group = g, category = lev, observed = props(original[idx & !missing]),
                 mean = rowMeans(simulated), lo = apply(simulated, 1, min), hi = apply(simulated, 1, max))
    })
    dplyr::bind_rows(by_group)
  })
  z <- dplyr::bind_rows(rows)
  z$category <- factor(z$category, levels = rev(unique(z$category)))
  titles <- c(smoking_status = "Smoking", snus_status = "Snus", ecig_nic_status = "E-cigarettes with nicotine",
              ecig_nonic_status = "E-cigarettes without nicotine", nrt_status = "Nicotine replacement")
  use <- z$variable %in% names(titles)
  z$variable[use] <- titles[z$variable[use]]
  z$panel <- if (length(by)) paste(z$variable, z$group, sep = " / ") else z$variable
  panels <- if (facet == "grid") ggplot2::facet_grid(variable ~ group, scales = "free_y", space = "free_y") else
    ggplot2::facet_wrap(~panel, scales = "free_y", ncol = 2)
  ggplot2::ggplot(z, ggplot2::aes(y = category)) +
    panels +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, yend = category),
                          colour = "#69BFB6", linewidth = 2.5, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = mean, shape = "Imputed mean"), colour = "#08736A", size = 2.5) +
    ggplot2::geom_point(ggplot2::aes(x = observed, shape = "Observed"), colour = "#152D43",
                        size = 2.8, stroke = 1, na.rm = TRUE) +
    ggplot2::scale_shape_manual(values = c("Observed" = 4, "Imputed mean" = 16), name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, 1), breaks = (0:4) / 4, labels = paste0((0:4) * 25, "%")) +
    ggplot2::labs(title = "Observed and imputed tobacco use", x = NULL, y = NULL,
                  subtitle = paste0(if (demo) "Synthetic example only. " else "",
                    "Bars show the range across imputations for originally missing responses.")) +
    figure_theme() + ggplot2::theme(...)
}
