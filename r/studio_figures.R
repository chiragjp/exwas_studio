# exwas-studio figures. Each figure is written with the script call that made
# it (figures/<name>.R), so figures are as reproducible as the numbers.
# Usage: Rscript studio_figures.R <spec.json>
suppressPackageStartupMessages({ library(dplyr); library(ggplot2); library(jsonlite) })

spec <- jsonlite::read_json(commandArgs(trailingOnly = TRUE)[1], simplifyVector = TRUE)
read_meta <- function(dir) {
  m <- jsonlite::read_json(file.path(dir, "meta.json"), simplifyVector = TRUE)
  if (length(m) == 0) stop("no results in ", dir)
  tibble::as_tibble(m)
}
shorten <- function(x, n = 45) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "…"), x)
label_of <- function(d) {
  code <- if (spec$anchor_type == "phenotype") d$exposure else d$phenotype
  desc <- if (spec$anchor_type == "phenotype") d$exposure_desc else d$phenotype_desc
  lab <- ifelse(is.na(desc) | desc == "", code, paste0(shorten(desc), " (", code, ")"))
  ifelse(d$term == "expo", lab, paste0(lab, " [", d$term, "]"))
}
theme_studio <- theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(), plot.title.position = "plot")
fdr_cols <- c("FDR < 0.05" = "#C0392B", "p < 0.05" = "#E59866", "n.s." = "grey70")

meta <- read_meta(spec$output_dir) |> filter(model_number == spec$model)
if (!is.null(spec$stratum)) meta <- meta |> filter(stratum == spec$stratum)
meta <- meta |> mutate(sig = case_when(p_fdr < 0.05 ~ "FDR < 0.05", p_value < 0.05 ~ "p < 0.05", TRUE ~ "n.s."), label = label_of(meta))

# Mortality estimates are log hazard ratios: say so, and print hazard ratios on the axis.
death <- if ("effect" %in% colnames(meta)) meta$effect %in% "log_hr" else rep(FALSE, nrow(meta))
hr <- all(death)
x_name <- if (hr) "Hazard ratio per SD of exposure (or vs the lowest level)" else if (any(death)) "Association (SD of phenotype, or log hazard ratio for deaths, per SD of exposure)" else "Association (SD of phenotype per SD of exposure)"
x_scale <- function(...) if (hr) scale_x_continuous(labels = function(x) signif(exp(x), 3), ...) else scale_x_continuous(...)

if (spec$kind == "volcano") {
  top <- meta |> arrange(p_value) |> head(spec$label_n)
  p <- ggplot(meta, aes(estimate, -log10(p_value), colour = sig)) +
    geom_point(size = 1.4, alpha = .8) +
    geom_hline(yintercept = -log10(0.05), linetype = 3, colour = "grey50") +
    (if (requireNamespace("ggrepel", quietly = TRUE))
       ggrepel::geom_text_repel(data = top, aes(label = label), size = 2.3, max.overlaps = Inf, min.segment.length = 0, show.legend = FALSE,
                                box.padding = 0.45, point.padding = 0.3, force = 2, force_pull = 0.5, segment.size = 0.25, segment.colour = "grey55", seed = 1)
     else geom_text(data = top, aes(label = label), size = 2.3, vjust = -0.6, check_overlap = TRUE, show.legend = FALSE)) +
    x_scale(expand = expansion(mult = 0.25)) +
    scale_colour_manual(values = fdr_cols, name = NULL) +
    labs(x = x_name, y = expression(-log[10](p)), title = spec$title) + theme_studio
} else if (spec$kind == "forest") {
  d <- meta |> arrange(p_value) |> head(spec$top_n) |>
    mutate(lo = estimate - 1.96 * std_error, hi = estimate + 1.96 * std_error, label = factor(label, levels = rev(unique(label))))
  p <- ggplot(d, aes(estimate, label, colour = sig)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0) + geom_point(size = 2) +
    scale_colour_manual(values = fdr_cols, name = NULL) +
    x_scale() + labs(x = if (hr) "Hazard ratio (95% CI)" else "Association (95% CI)", y = NULL, title = spec$title,
         caption = if (hr) "Survey-weighted Cox model, all cycles pooled" else "UWLS meta-analysis across survey cycles") + theme_studio
  if (!is.null(spec$stratum_compare) && "stratum" %in% colnames(read_meta(spec$output_dir))) {
    all <- read_meta(spec$output_dir) |> filter(model_number == spec$model) |> mutate(label = label_of(cur_data()))
    keep <- unique(as.character(d$label))
    all <- all |> filter(label %in% keep) |> mutate(lo = estimate - 1.96 * std_error, hi = estimate + 1.96 * std_error, label = factor(label, levels = levels(d$label)))
    p <- ggplot(all, aes(estimate, label, colour = stratum)) + geom_vline(xintercept = 0, colour = "grey60") +
      geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, position = position_dodge(width = .6)) +
      geom_point(size = 2, position = position_dodge(width = .6)) + x_scale() + labs(x = if (hr) "Hazard ratio (95% CI)" else "Association (95% CI)", y = NULL, title = spec$title) + theme_studio
  }
} else if (spec$kind == "concordance") {
  other <- read_meta(spec$compare_dir) |> filter(model_number == spec$model)
  key <- if (spec$anchor_type == "phenotype") "exposure" else "phenotype"
  j <- inner_join(meta, other, by = c(key, "term"), suffix = c("", "_ref"))
  r <- if (nrow(j) > 2) cor(j$estimate, j$estimate_ref) else NA
  p <- ggplot(j, aes(estimate_ref, estimate, colour = sig)) + geom_abline(linetype = 2, colour = "grey50") +
    geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
    geom_point(size = 1.4, alpha = .8) + scale_colour_manual(values = fdr_cols, name = NULL) +
    labs(x = paste0(spec$compare_label, if (hr) " (log HR)"), y = paste0(spec$self_label, if (hr) " (log HR)"), title = spec$title, subtitle = sprintf("r = %.3f, %d shared associations", r, nrow(j))) + theme_studio
} else stop("unknown figure kind ", spec$kind)

h <- if (spec$kind == "forest") max(3, 0.22 * min(spec$top_n, nrow(meta)) + 1.2) else 4.5
ggsave(paste0(spec$out_base, ".png"), p, width = 7, height = h, dpi = 300, bg = "white")
ggsave(paste0(spec$out_base, ".pdf"), p, width = 7, height = h)
message("wrote ", spec$out_base, ".png/.pdf")
