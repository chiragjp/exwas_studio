# Figures for the mortality vibration-of-effects outputs (studio_voe_survival.R).
suppressPackageStartupMessages({ library(ggplot2); library(dplyr) })

voe_save <- function(p, out_dir, name, w, h) {
  dir.create(file.path(out_dir, "figures"), showWarnings = FALSE)
  ggsave(file.path(out_dir, "figures", paste0(name, ".png")), p, width = w, height = h, dpi = 200)
  ggsave(file.path(out_dir, "figures", paste0(name, ".pdf")), p, width = w, height = h)
}

# Classic specification curve: sorted HRs on top, the choices underneath.
voe_plot_curve <- function(curve, blocks, title) {
  ok <- curve[!is.na(curve$estimate), ] |> arrange(estimate) |> mutate(rank = row_number(),
        lo = exp(estimate - 1.96 * std.error), hi = exp(estimate + 1.96 * std.error),
        sig = ifelse(p.value < 0.05, "p < 0.05", "p >= 0.05"))
  top <- ggplot(ok, aes(rank, hr)) +
    geom_linerange(aes(ymin = lo, ymax = hi), colour = "grey80", linewidth = 0.2) +
    geom_point(aes(colour = sig), size = 0.4) +
    geom_hline(yintercept = 1, linetype = 2) +
    scale_y_log10() + scale_colour_manual(values = c("p < 0.05" = "#b2182b", "p >= 0.05" = "grey40"), name = NULL) +
    labs(x = NULL, y = "HR per SD log10 exposure", title = title) + theme_minimal(base_size = 9) +
    theme(axis.text.x = element_blank(), legend.position = "top")
  choice_cols <- c(names(blocks), "lag2", "age_timescale")
  ok$lag2 <- as.integer(ok$lag > 0); ok$age_timescale <- as.integer(ok$timescale == "age")
  long <- do.call(rbind, lapply(choice_cols, function(b) data.frame(rank = ok$rank, choice = b, on = ok[[b]])))
  long$choice <- factor(long$choice, levels = rev(choice_cols))
  bottom <- ggplot(long[long$on == 1, ], aes(rank, choice)) + geom_tile(fill = "black", height = 0.7) +
    labs(x = "specification (sorted by HR)", y = NULL) + theme_minimal(base_size = 9) +
    theme(axis.text.x = element_blank(), panel.grid = element_blank())
  list(top = top, bottom = bottom)
}

voe_figures <- function(out_dir, blocks = NULL) {
  if (is.null(blocks)) blocks <- VOE_BLOCKS
  files <- list.files(out_dir, "^curve_.*\\.csv$", full.names = TRUE)
  files <- files[!grepl("curve_summary", files)]
  have_patchwork <- requireNamespace("patchwork", quietly = TRUE)
  for (f in files) {
    cv <- read.csv(f, stringsAsFactors = FALSE)
    e <- cv$exposure[1]
    pp <- voe_plot_curve(cv, blocks, sprintf("%s: %d specifications", e, nrow(cv)))
    if (have_patchwork) {
      voe_save(patchwork::wrap_plots(pp$top, pp$bottom, ncol = 1, heights = c(2, 1.4)), out_dir, paste0("curve_", e), 8, 6)
    } else {
      voe_save(pp$top, out_dir, paste0("curve_", e), 8, 3.5)
      voe_save(pp$bottom, out_dir, paste0("curve_choices_", e), 8, 2.8)
    }
  }
  # histogram of HRs across specs, all exposures
  all <- do.call(rbind, lapply(files, function(f) read.csv(f, stringsAsFactors = FALSE)[, c("exposure", "hr", "p.value")]))
  p <- ggplot(all, aes(hr)) + geom_histogram(bins = 60) + geom_vline(xintercept = 1, linetype = 2) +
    facet_wrap(~exposure, scales = "free_y") + scale_x_log10() + theme_minimal(base_size = 9) +
    labs(x = "HR across specifications", y = "specifications")
  voe_save(p, out_dir, "hr_distribution", 9, 6)

  be <- read.csv(file.path(out_dir, "block_effects.csv"), stringsAsFactors = FALSE)
  be$block <- factor(be$block, levels = names(blocks))
  p <- ggplot(be, aes(block, exposure, fill = hr_ratio)) + geom_tile() +
    geom_text(aes(label = sprintf("%.3f", hr_ratio)), size = 2.6) +
    scale_fill_gradient2(midpoint = 1, low = "#2166ac", high = "#b2182b", name = "HR ratio\nwhen added") +
    theme_minimal(base_size = 9) + theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    labs(x = "adjustment block", y = NULL, title = "Average change in HR when each block is added (>1 = toward/over the null)")
  voe_save(p, out_dir, "block_effects", 9, 4)

  st <- read.csv(file.path(out_dir, "strata.csv"), stringsAsFactors = FALSE)
  s1 <- st[st$cause == "all" & st$lag == 0 & st$model %in% c("age_cycle", "demographic", "full"), ]
  s1$stratum <- factor(s1$stratum, levels = rev(unique(st$stratum)))
  p <- ggplot(s1, aes(hr, stratum, colour = model)) +
    geom_vline(xintercept = 1, linetype = 2) +
    geom_pointrange(aes(xmin = hr_lo, xmax = hr_hi), position = position_dodge(width = 0.6), size = 0.2) +
    facet_wrap(~exposure) + scale_x_log10() + theme_minimal(base_size = 9) +
    labs(x = "HR per SD log10 exposure (all-cause)", y = NULL)
  voe_save(p, out_dir, "strata_forest", 11, 8)

  s2 <- st[st$stratum == "all" & st$model %in% c("age_cycle", "demographic", "full"), ]
  s2$what <- ifelse(s2$cause == "all", paste0("all-cause, lag ", s2$lag, "y"), s2$cause)
  p <- ggplot(s2, aes(hr, what, colour = model)) + geom_vline(xintercept = 1, linetype = 2) +
    geom_pointrange(aes(xmin = hr_lo, xmax = hr_hi), position = position_dodge(width = 0.6), size = 0.2) +
    facet_wrap(~exposure) + scale_x_log10() + theme_minimal(base_size = 9) + labs(x = "HR per SD log10 exposure", y = NULL)
  voe_save(p, out_dir, "cause_lag_forest", 10, 6)
  invisible(TRUE)
}
