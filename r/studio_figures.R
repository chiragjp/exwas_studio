# exwas-studio figures. Each figure is written with the script call that made
# it (figures/<name>.R), so figures are as reproducible as the numbers.
# Usage: Rscript studio_figures.R <spec.json>
suppressPackageStartupMessages({ library(dplyr); library(ggplot2); library(jsonlite); library(DBI); library(RSQLite) })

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

# --------------------------------------------------------------------------
# Manhattan helpers
# --------------------------------------------------------------------------
# The x axis of an exposome Manhattan plot has no genome to order it by, so the
# order is either (a) how strongly each exposure correlates with the top
# finding — the neighbourhood of the hit, which shows whether it stands alone
# or sits in a correlated block — or (b) the atlas exposure category.

# The largest p still inside the BH-FDR cut, for the threshold line.
fdr_line <- function(d, q = 0.05) {
  hit <- d$p_value[!is.na(d$p_fdr) & d$p_fdr < q]
  if (!length(hit)) NA_real_ else max(hit)
}

# The run environment wins over the path recorded in the spec, so a spec copied
# to another machine still finds that machine's data.
db_path <- function(env_var, from_spec) {
  e <- Sys.getenv(env_var)
  if (nzchar(e) && file.exists(e)) return(e)
  if (!is.null(from_spec)) from_spec else ""
}

open_db <- function(path) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) return(NULL)
  tryCatch(DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO), error = function(e) NULL)
}

# Atlas category/subcategory for a set of variable codes.
variable_categories <- function(atlas_db, codes) {
  con <- open_db(atlas_db)
  if (is.null(con)) return(tibble::tibble(code = codes, category = NA_character_, subcategory = NA_character_))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  d <- tryCatch(DBI::dbGetQuery(con, sprintf(
    "SELECT DISTINCT varname AS code, category, subcategory FROM variable_domain WHERE varname IN (%s)",
    paste(sprintf("'%s'", gsub("'", "", codes)), collapse = ","))), error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(tibble::tibble(code = codes, category = NA_character_, subcategory = NA_character_))
  tibble::as_tibble(d) |> dplyr::distinct(code, .keep_all = TRUE)
}

# Spearman correlation of every exposure with `anchor_code`, computed on the
# individual-level NHANES data, pooled over the cycles in which the anchor was
# measured. Exposures never measured on the same participants return NA.
correlation_with <- function(nhanes_db, codes, anchor_code, min_n = 200) {
  none <- tibble::tibble(code = codes, r = NA_real_, n_pairs = NA_integer_)
  con <- open_db(nhanes_db)
  if (is.null(con)) return(none)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  have <- DBI::dbListTables(con)
  vn <- tryCatch(DBI::dbGetQuery(con, sprintf(
    'SELECT DISTINCT "Variable.Name" AS code, "Data.File.Name" AS tab FROM variable_names_epcf WHERE "Variable.Name" IN (%s)',
    paste(sprintf("'%s'", gsub("'", "", unique(c(codes, anchor_code)))), collapse = ","))), error = function(e) NULL)
  if (is.null(vn) || !nrow(vn)) return(none)
  ts <- tryCatch(DBI::dbGetQuery(con, 'SELECT DISTINCT "Data.File.Name" AS tab, series FROM table_names_epcf'), error = function(e) NULL)
  vn <- vn[vn$tab %in% have & !grepl("^P_", vn$tab), , drop = FALSE]
  if (!is.null(ts)) vn <- merge(vn, ts, by = "tab", all.x = TRUE)
  values <- function(code, series = NULL) {
    tabs <- vn$tab[vn$code == code]
    if (!is.null(series) && "series" %in% colnames(vn)) {
      keep <- vn$tab[vn$code == code & !is.na(vn$series) & vn$series %in% series]
      if (length(keep)) tabs <- keep
    }
    out <- NULL
    for (tb in unique(tabs)) {
      d <- tryCatch(DBI::dbGetQuery(con, sprintf('SELECT SEQN, "%s" AS x FROM "%s" WHERE "%s" IS NOT NULL', code, tb, code)),
                    error = function(e) NULL)
      if (!is.null(d) && nrow(d)) out <- rbind(out, d)
    }
    if (is.null(out)) return(NULL)
    out <- out[!duplicated(out$SEQN) & is.finite(suppressWarnings(as.numeric(out$x))), , drop = FALSE]
    out$x <- as.numeric(out$x)
    out
  }
  a <- values(anchor_code)
  if (is.null(a) || nrow(a) < min_n) return(none)
  anchor_series <- if ("series" %in% colnames(vn)) unique(stats::na.omit(vn$series[vn$code == anchor_code])) else NULL
  rs <- vapply(codes, function(cd) {
    if (identical(cd, anchor_code)) return(c(1, nrow(a)))
    b <- values(cd, anchor_series)
    if (is.null(b)) return(c(NA_real_, NA_real_))
    j <- merge(a, b, by = "SEQN")
    if (nrow(j) < min_n || length(unique(j$x.y)) < 3) return(c(NA_real_, nrow(j)))
    r <- suppressWarnings(stats::cor(j$x.x, j$x.y, method = "spearman"))
    c(if (is.finite(r)) r else NA_real_, nrow(j))
  }, numeric(2))
  tibble::tibble(code = codes, r = rs[1, ], n_pairs = as.integer(rs[2, ]))
}

meta <- read_meta(spec$output_dir) |> filter(model_number == spec$model)
if (!is.null(spec$stratum)) meta <- meta |> filter(stratum == spec$stratum)
meta <- meta |> mutate(sig = case_when(p_fdr < 0.05 ~ "FDR < 0.05", p_value < 0.05 ~ "p < 0.05", TRUE ~ "n.s."), label = label_of(meta))

if (spec$kind == "volcano") {
  top <- meta |> arrange(p_value) |> head(spec$label_n)
  p <- ggplot(meta, aes(estimate, -log10(p_value), colour = sig)) +
    geom_point(size = 1.4, alpha = .8) +
    geom_hline(yintercept = -log10(0.05), linetype = 3, colour = "grey50") +
    (if (requireNamespace("ggrepel", quietly = TRUE))
       ggrepel::geom_text_repel(data = top, aes(label = label), size = 2.3, max.overlaps = Inf, min.segment.length = 0, show.legend = FALSE,
                                box.padding = 0.45, point.padding = 0.3, force = 2, force_pull = 0.5, segment.size = 0.25, segment.colour = "grey55", seed = 1)
     else geom_text(data = top, aes(label = label), size = 2.3, vjust = -0.6, check_overlap = TRUE, show.legend = FALSE)) +
    scale_x_continuous(expand = expansion(mult = 0.25)) +
    scale_colour_manual(values = fdr_cols, name = NULL) +
    labs(x = "Association (SD of phenotype per SD of exposure)", y = expression(-log[10](p)), title = spec$title) + theme_studio
} else if (spec$kind == "forest") {
  d <- meta |> arrange(p_value) |> head(spec$top_n) |>
    mutate(lo = estimate - 1.96 * std_error, hi = estimate + 1.96 * std_error, label = factor(label, levels = rev(unique(label))))
  p <- ggplot(d, aes(estimate, label, colour = sig)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0) + geom_point(size = 2) +
    scale_colour_manual(values = fdr_cols, name = NULL) +
    labs(x = "Association (95% CI)", y = NULL, title = spec$title,
         caption = "UWLS meta-analysis across survey cycles") + theme_studio
  if (!is.null(spec$stratum_compare) && "stratum" %in% colnames(read_meta(spec$output_dir))) {
    all <- read_meta(spec$output_dir) |> filter(model_number == spec$model) |> mutate(label = label_of(cur_data()))
    keep <- unique(as.character(d$label))
    all <- all |> filter(label %in% keep) |> mutate(lo = estimate - 1.96 * std_error, hi = estimate + 1.96 * std_error, label = factor(label, levels = levels(d$label)))
    p <- ggplot(all, aes(estimate, label, colour = stratum)) + geom_vline(xintercept = 0, colour = "grey60") +
      geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, position = position_dodge(width = .6)) +
      geom_point(size = 2, position = position_dodge(width = .6)) + labs(x = "Association (95% CI)", y = NULL, title = spec$title) + theme_studio
  }
} else if (spec$kind == "manhattan") {
  code_col <- if (spec$anchor_type == "phenotype") "exposure" else "phenotype"
  d <- meta |> mutate(code = .data[[code_col]])
  # One point per variable: the strongest term, so a categorical exposure with
  # several levels does not spread across the axis.
  d <- d |> arrange(p_value) |> distinct(code, .keep_all = TRUE)
  y_is_beta <- !is.null(spec$y) && spec$y == "beta2"
  rotate_x <- FALSE
  d <- d |> mutate(yval = if (y_is_beta) estimate^2 else -log10(pmax(p_value, 1e-300)))
  thr <- fdr_line(d)
  anchor <- d$code[which.min(d$p_value)]
  sub <- NULL

  if (is.null(spec$order) || spec$order == "correlation") {
    cr <- correlation_with(db_path("EXWAS_STUDIO_NHANES_DB", spec$nhanes_db), d$code, anchor,
                           min_n = if (is.null(spec$min_pairs)) 200 else spec$min_pairs)
    d <- d |> left_join(cr, by = "code") |>
      mutate(absr = abs(r),
             band = case_when(code == anchor ~ "top finding",
                              is.na(r) ~ "not measured together",
                              TRUE ~ "measured together")) |>
      # the co-measured exposures are ordered by |r|; the rest cannot be ordered
      # that way, so they go after them by name, not by p (a p-sorted tail draws
      # a smooth arc that looks like a trend along the axis and is not one)
      arrange(is.na(absr), desc(absr), ifelse(is.na(absr), code, "")) |>
      mutate(x = row_number())
    n_corr <- sum(!is.na(d$r) & d$code != anchor)
    rmax <- max(d$absr[d$code != anchor], na.rm = TRUE)
    sub <- sprintf("Ordered by Spearman correlation with %s, the top finding; %d of %d exposures were measured on the same participants, and the strongest correlation with any of them is |r| = %.2f",
                   anchor, n_corr, nrow(d) - 1, rmax)
    # a full -1..1 scale would wash out a weakly correlated exposome, so the
    # colour spans the correlations actually seen (symmetric about 0)
    lim <- max(0.2, ceiling(rmax * 10) / 10)
    p <- ggplot(d, aes(x, yval)) +
      { if (is.finite(thr) && !y_is_beta) geom_hline(yintercept = -log10(thr), linetype = 2, colour = "grey55") } +
      geom_point(aes(colour = r, shape = band), size = 1.6, alpha = .85) +
      scale_colour_gradient2(low = "#2C7BB6", mid = "grey88", high = "#C0392B", midpoint = 0,
                             limits = c(-lim, lim), oob = scales::squish, na.value = "grey80",
                             name = sprintf("r with\n%s", anchor)) +
      scale_shape_manual(values = c("top finding" = 17, "measured together" = 16, "not measured together" = 1), name = NULL) +
      labs(x = sprintf("Exposures, ordered by |correlation| with %s  \u2192  uncorrelated / not co-measured", anchor), y = NULL)
  } else {
    cats <- variable_categories(db_path("EXWAS_STUDIO_ATLAS_DB", spec$atlas_db), d$code)
    d <- d |> left_join(cats, by = "code") |>
      mutate(category = ifelse(is.na(category) | category == "", "unclassified", category))
    # Categories too small to carry a readable axis label are pooled, so the
    # axis stays legible; the subtitle says which ones they are.
    small_n <- max(5, round(0.01 * nrow(d)))
    counts <- d |> count(category, name = "n")
    small <- sort(counts$category[counts$n < small_n])
    d <- d |> mutate(category = ifelse(category %in% small, "other", category)) |>
      # within a category the order is alphabetical, not by p: sorting by p
      # draws a descending curve per category that reads as a trend
      arrange(category == "other", category, code) |> mutate(x = row_number())
    mids <- d |> group_by(category) |> summarise(mid = mean(x), n = dplyr::n(), .groups = "drop") |> arrange(mid)
    d <- d |> mutate(band = ifelse(match(category, mids$category) %% 2 == 0, "b", "a"))
    sub <- sprintf("Ordered by atlas exposure category (%d shown); the dashed line is the FDR < 0.05 cut%s",
                   nrow(mids),
                   if (length(small)) sprintf(". \"other\" pools categories with fewer than %d exposures: %s", small_n, paste(small, collapse = ", ")) else "")
    p <- ggplot(d, aes(x, yval)) +
      { if (is.finite(thr) && !y_is_beta) geom_hline(yintercept = -log10(thr), linetype = 2, colour = "grey55") } +
      geom_point(aes(colour = band), size = 1.6, alpha = .85, show.legend = FALSE) +
      scale_colour_manual(values = c(a = "#2C7BB6", b = "#7B5AA6")) +
      # staggered over two rows so narrow categories keep a readable label
      scale_x_continuous(breaks = mids$mid, labels = sprintf("%s (%d)", mids$category, mids$n),
                         guide = ggplot2::guide_axis(n.dodge = 2)) +
      labs(x = NULL, y = NULL)
    rotate_x <- TRUE
  }
  # long descriptions collide on a wide axis, so labels here are shorter
  top <- d |> arrange(p_value) |> head(spec$label_n) |>
    mutate(label = ifelse(is.na(.data[[paste0(code_col, "_desc")]]) | .data[[paste0(code_col, "_desc")]] == "", code,
                          paste0(shorten(.data[[paste0(code_col, "_desc")]], 30), " (", code, ")")),
           label = ifelse(term == "expo", label, paste0(label, " [", term, "]")))
  p <- p +
    (if (requireNamespace("ggrepel", quietly = TRUE))
       ggrepel::geom_text_repel(data = top, aes(label = label), size = 2.3, max.overlaps = Inf, min.segment.length = 0,
                                box.padding = 0.6, point.padding = 0.4, force = 5, force_pull = 0.3,
                                segment.size = 0.25, segment.colour = "grey55", seed = 1, show.legend = FALSE)
     else geom_text(data = top, aes(label = label), size = 2.3, vjust = -0.6, check_overlap = TRUE, show.legend = FALSE)) +
    labs(y = if (y_is_beta) expression(beta^2~"(approximate variance explained)") else expression(-log[10](p)),
         title = spec$title, subtitle = sub) +
    theme_studio + theme(plot.subtitle = element_text(size = 7.5, colour = "grey30"))
  # applied last: theme_studio would otherwise reset the rotated category labels
  if (rotate_x) p <- p + theme(axis.text.x = element_text(size = 7.5))
} else if (spec$kind == "concordance") {
  other <- read_meta(spec$compare_dir) |> filter(model_number == spec$model)
  key <- if (spec$anchor_type == "phenotype") "exposure" else "phenotype"
  j <- inner_join(meta, other, by = c(key, "term"), suffix = c("", "_ref"))
  r <- if (nrow(j) > 2) cor(j$estimate, j$estimate_ref) else NA
  p <- ggplot(j, aes(estimate_ref, estimate, colour = sig)) + geom_abline(linetype = 2, colour = "grey50") +
    geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
    geom_point(size = 1.4, alpha = .8) + scale_colour_manual(values = fdr_cols, name = NULL) +
    labs(x = spec$compare_label, y = spec$self_label, title = spec$title, subtitle = sprintf("r = %.3f, %d shared associations", r, nrow(j))) + theme_studio
} else stop("unknown figure kind ", spec$kind)

h <- if (spec$kind == "forest") max(3, 0.22 * min(spec$top_n, nrow(meta)) + 1.2) else if (spec$kind == "manhattan") 5 else 4.5
w <- if (spec$kind == "manhattan") 9 else 7
ggsave(paste0(spec$out_base, ".png"), p, width = w, height = h, dpi = 300, bg = "white")
ggsave(paste0(spec$out_base, ".pdf"), p, width = w, height = h)
message("wrote ", spec$out_base, ".png/.pdf")
