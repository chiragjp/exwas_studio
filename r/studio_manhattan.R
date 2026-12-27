# exwas-studio Manhattan-style plot of a scan.
#
# One point per association. The x axis is ordered either
#   correlation: the top finding is leftmost, and the other variables follow by
#                decreasing |Spearman r| with it, so findings that may be the
#                same signal sit together; or
#   category:    grouped by the nhanespewas exposure groups, as in the atlas
#                paper's figure (nhanespewas rmd/0.Rmd and rmd/man.Rmd).
# The y axis is -log10(p) or an approximate partial R2.
#
# Usage: Rscript studio_manhattan.R <spec.json>
# Writes <data_file> (every plotted number) and, if out_base is set, PNG + PDF.
local({
  self <- gsub("~+~", " ", sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]), fixed = TRUE)  # Rscript writes spaces as ~+~
  source(file.path(dirname(self), "studio_engine.R"))
})

# This file is refreshed in studies whose pinned engine predates mortality outcomes.
if (!exists("is_mortality")) is_mortality <- function(code) rep(FALSE, length(code))

`%or%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
MIN_PAIRS <- 100  # people with both variables, over all cycles, needed to report r

read_rows <- function(f) if (file.exists(f)) tibble::as_tibble(jsonlite::fromJSON(f)) else tibble()

# nhanespewas exposure groups: infection as one group, otherwise the subcategory.
exposure_group <- function(category, subcategory) {
  g <- ifelse(category %in% "infection", "infection", subcategory)
  g <- ifelse(is.na(g) | g == "", category, g)
  g <- dplyr::case_when(g == "pyrethoid" ~ "pyrethroid", g %in% c("amine", "amide", "deet") ~ "amine/amide",
                        g == "hydrocarbons" ~ "hydrocarbon", TRUE ~ g)
  ifelse(is.na(g) | g == "", "uncategorised", g)
}

variable_groups <- function(atlas_db, epcf_code) {
  if (!nzchar(atlas_db) || !file.exists(atlas_db)) return(tibble(target = character(), group = character()))
  con <- DBI::dbConnect(RSQLite::SQLite(), atlas_db, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  if (!"variable_domain" %in% DBI::dbListTables(con)) return(tibble(target = character(), group = character()))
  tibble::as_tibble(DBI::dbGetQuery(con, "SELECT varname, category, subcategory FROM variable_domain WHERE epcf = ?", params = list(epcf_code))) |>
    dplyr::distinct(varname, .keep_all = TRUE) |>
    dplyr::transmute(target = varname, group = exposure_group(category, subcategory))
}

# Partial R2 of a 1-df term from its t statistic, t^2 / (t^2 + n), averaged over
# cycles by n. Approximate: a survey-weighted t also carries the design effect.
partial_r2 <- function(per_unit, target_col) {
  if (!nrow(per_unit) || !all(c("statistic", "n") %in% names(per_unit))) return(tibble(target = character(), term = character(), r2 = numeric()))
  per_unit |> dplyr::filter(is.finite(statistic), is.finite(n), n > 0) |>
    dplyr::group_by(target = .data[[target_col]], term) |>
    dplyr::summarise(r2 = sum(n * statistic^2 / (statistic^2 + n)) / sum(n), .groups = "drop")
}

# Which table held each target in each cycle the step estimated it in. Taken from the
# step's own outputs, not from the sample-size file: that is a setting that may have
# changed since the step ran, and a target missing from it would lose its correlations.
target_tables <- function(con, per_unit, samples, target_col, table_col) {
  if (!nrow(per_unit)) return(tibble(target = character(), series = character(), table = character()))
  used <- per_unit |> dplyr::distinct(target = .data[[target_col]], series = unit)
  names <- DBI::dbGetQuery(con, 'SELECT DISTINCT "Variable.Name" AS target, "Data.File.Name" AS "table", "Begin.Year" AS year FROM variable_names_epcf') |>
    tibble::as_tibble() |> dplyr::filter(target %in% used$target, table %in% DBI::dbListTables(con))
  recorded <- if (nrow(samples)) samples |> dplyr::distinct(series = unit, table = .data[[table_col]]) else tibble()
  if (nrow(recorded)) {
    used |> dplyr::inner_join(names |> dplyr::distinct(target, table), by = "target", relationship = "many-to-many") |>
      dplyr::semi_join(recorded, by = c("series", "table"))
  } else {
    # the atlas seed does not record tables; never the pre-pandemic P_ files (different people)
    used |> dplyr::mutate(year = SERIES_YEARS[series]) |> dplyr::inner_join(names, by = c("target", "year"), relationship = "many-to-many") |>
      dplyr::filter(!grepl("^P_", table)) |> dplyr::select(-year)
  }
}

read_columns <- function(con, table, vars) {
  vars <- intersect(vars, DBI::dbListFields(con, table))
  if (!length(vars)) return(NULL)
  d <- DBI::dbGetQuery(con, sprintf("SELECT %s FROM %s", paste(DBI::dbQuoteIdentifier(con, c("SEQN", vars)), collapse = ", "), DBI::dbQuoteIdentifier(con, table)))
  d <- d[!duplicated(d$SEQN), , drop = FALSE]
  d[, c(TRUE, vapply(d[-1], is.numeric, logical(1))), drop = FALSE]
}

# Spearman r of every target with the lead: within each cycle, among people in the
# step's population with both measured, then pooled over cycles on Fisher's z scale.
correlation_with_lead <- function(con, tables, lead, criteria) {
  none <- tibble(target = character(), r = numeric(), n_pairs = integer(), r_cycles = integer())
  one_cycle <- function(unit) {
    here <- tables[tables$series == unit, , drop = FALSE]
    # a variable can sit in two tables of one cycle: use the fuller one, as the scan does
    bases <- lapply(here$table[here$target == lead], function(t) {
      b <- read_columns(con, t, lead)
      if (is.null(b) || !lead %in% names(b)) NULL else b[!is.na(b[[lead]]), , drop = FALSE]
    }) |> purrr::compact()
    if (!length(bases)) return(NULL)
    base <- bases[[which.max(vapply(bases, nrow, 1L))]]
    need <- setdiff(criteria_variables(criteria), lead)
    if (length(need)) {
      at <- attach_variables(con, base, unit, need)
      if (is.null(at$tab)) return(NULL)
      base <- at$tab
    }
    base <- apply_criteria(base, criteria)
    purrr::map_dfr(split(here, here$table), function(g) {
      d <- read_columns(con, g$table[1], unique(g$target))
      if (is.null(d)) return(NULL)
      idx <- match(base$SEQN, d$SEQN)
      purrr::map_dfr(setdiff(names(d), "SEQN"), function(v) {
        y <- d[[v]][idx]; ok <- !is.na(y); n <- sum(ok)
        if (n < 10 || length(unique(y[ok])) < 2 || length(unique(base[[lead]][ok])) < 2) return(NULL)
        tibble(target = v, r = stats::cor(base[[lead]][ok], y[ok], method = "spearman"), n = n)
      })
    }) |> (\(x) if (nrow(x)) x |> dplyr::group_by(target) |> dplyr::slice_max(n, n = 1, with_ties = FALSE) |> dplyr::ungroup() else x)()
  }
  by_cycle <- purrr::map_dfr(unique(tables$series[tables$target == lead]), one_cycle)
  if (!nrow(by_cycle)) return(none)
  by_cycle |> dplyr::mutate(z = atanh(pmin(pmax(r, -0.9999), 0.9999))) |>
    dplyr::group_by(target) |>
    dplyr::summarise(r = tanh(sum(z * (n - 3)) / sum(n - 3)), n_pairs = sum(n), r_cycles = dplyr::n(), .groups = "drop") |>
    dplyr::filter(n_pairs >= MIN_PAIRS | target == lead)
}

manhattan_data <- function(spec) {
  params <- jsonlite::read_json(file.path(spec$step_dir, "params.json"))
  pheno <- params$anchor_type == "phenotype"
  target_col <- if (pheno) "exposure" else "phenotype"
  out <- file.path(spec$step_dir, "output")
  pick <- function(d) {
    if (!nrow(d)) return(d)
    d <- d[d$model_number == spec$model, , drop = FALSE]
    if (!is.null(spec$stratum)) d <- d[d$stratum == spec$stratum, , drop = FALSE]
    d
  }
  meta <- pick(read_rows(file.path(out, "meta.json")))
  if (!nrow(meta)) stop("no results for model ", spec$model)
  per_unit <- pick(read_rows(file.path(out, "per_unit.json")))
  samples <- read_rows(file.path(out, "samples.json"))
  atlas_db <- Sys.getenv("EXWAS_STUDIO_ATLAS_DB")
  deaths <- pheno && is_mortality(params$anchor)
  d <- tibble(target = meta[[target_col]], term = meta$term, description = meta[[paste0(target_col, "_desc")]] %or% NA_character_,
              estimate = meta$estimate, std_error = meta$std_error, p = meta$p_value, p_fdr = meta$p_fdr, p_bonferroni = meta$p_bonferroni,
              k = meta$k) |>
    dplyr::filter(is.finite(p)) |>
    dplyr::mutate(logp = -log10(pmax(p, 1e-300))) |>
    dplyr::left_join(partial_r2(if (deaths) tibble() else per_unit, target_col), by = c("target", "term")) |>
    dplyr::left_join(variable_groups(atlas_db, if (pheno) "e" else "p"), by = "target") |>
    dplyr::mutate(group = ifelse(is.na(group), "uncategorised", group))

  d$group[is_mortality(d$target)] <- "mortality"
  d$effect <- if ("effect" %in% names(meta)) meta$effect[match(paste(d$target, d$term), paste(meta[[target_col]], meta$term))] else NA_character_
  d$n_events <- if ("n_events" %in% names(meta)) meta$n_events[match(paste(d$target, d$term), paste(meta[[target_col]], meta$term))] else NA_integer_
  # Cox models: share of the outcome's variation explained, 1 - exp(-t^2 / deaths). Not comparable
  # with the R2 of a measured phenotype, so a PheWAS leaves it out for deaths.
  if (deaths) d$r2 <- 1 - exp(-(d$estimate / d$std_error)^2 / d$n_events)
  d$r2[is_mortality(d$target)] <- NA_real_

  d$y <- if (spec$rank_by == "r2") d$r2 else d$logp
  if (all(is.na(d$y))) stop("R2 is not available for this step: its cycle-level results have no sample sizes")
  d <- d |> dplyr::arrange(dplyr::desc(y), dplyr::desc(abs(estimate / std_error)))
  top <- d
  rule <- "top finding"
  if (spec$rank_by == "r2") {
    # One small cycle can have a large R2 by chance, so the top finding by R2 must be a
    # finding: FDR < 0.05, estimated in at least 3 cycles if any such variable exists.
    hits <- d[which(d$p_fdr < 0.05), ]
    many <- any((if (nrow(hits)) hits else d)$k >= 3, na.rm = TRUE)
    if (nrow(hits)) top <- hits
    if (many) top <- top[which(top$k >= 3), ]
    rule <- paste0("largest R-squared", if (nrow(hits)) " at FDR < 0.05", if (many) " in 3+ cycles")
  }
  top <- top$target[1]
  lead <- spec$lead %or% top
  if (!lead %in% d$target) stop(lead, " is not in this step's results")

  # correlation with the lead
  criteria <- params$criteria %or% ""
  if (!is.null(spec$stratum)) {
    s <- Filter(function(s) s$label == spec$stratum, params$strata)[[1]]
    criteria <- paste(Filter(nzchar, c(if (nzchar(criteria)) sprintf("(%s)", criteria), sprintf("(%s)", s$criteria))), collapse = " & ")
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), Sys.getenv("EXWAS_STUDIO_NHANES_DB"), flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  tables <- target_tables(con, per_unit, samples, target_col, if (pheno) "e_table" else "p_table")
  r <- correlation_with_lead(con, tables, lead, criteria)
  d <- d |> dplyr::left_join(r, by = "target") |> dplyr::mutate(r = ifelse(target == lead, 1, r))

  # x positions: one per variable (terms of a categorical variable share it). Ties and
  # group members go by code, not by p: sorting by p draws a slope that reads as a trend.
  v <- d |> dplyr::group_by(target) |> dplyr::summarise(r = r[1], group = group[1], .groups = "drop")
  v <- v |> dplyr::arrange(target != lead, is.na(r), dplyr::desc(abs(r)), target) |> dplyr::mutate(x_correlation = dplyr::row_number())
  # groups too small for a readable axis label share one place at the end
  v <- v |> dplyr::add_count(group, name = "size") |>
    dplyr::mutate(axis_group = ifelse(size < ceiling(0.006 * dplyr::n()), "other", group)) |> dplyr::select(-size)
  d <- d |> dplyr::left_join(v |> dplyr::select(target, axis_group), by = "target")
  # groups as in the atlas paper: by mean R2 of their Bonferroni hits, then the rest
  grp <- d |> dplyr::group_by(axis_group) |>
    dplyr::summarise(hits = sum(p_bonferroni < 0.05, na.rm = TRUE),
                     m = if (hits > 0) mean((if (all(is.na(r2))) logp else r2)[p_bonferroni < 0.05], na.rm = TRUE) else -1, .groups = "drop") |>
    dplyr::arrange(axis_group == "uncategorised", axis_group == "other", dplyr::desc(m), axis_group) |> dplyr::mutate(group_order = dplyr::row_number())
  v <- v |> dplyr::left_join(grp, by = "axis_group") |> dplyr::arrange(group_order, group, target) |> dplyr::mutate(x_category = dplyr::row_number())
  d <- d |> dplyr::left_join(v |> dplyr::select(target, x_correlation, x_category), by = "target")
  groups <- v |> dplyr::group_by(group = axis_group, group_order) |> dplyr::summarise(from = min(x_category), to = max(x_category), .groups = "drop") |> dplyr::arrange(group_order)
  list(
    model = spec$model, rank_by = spec$rank_by, lead = lead, lead_is_top = lead == top, lead_rule = if (lead == top) rule else "chosen lead", anchor_type = params$anchor_type,
    n_variables = nrow(v), n_with_r = sum(!is.na(v$r)), criteria = criteria,
    fdr_line = if (any(d$p_fdr < 0.05, na.rm = TRUE)) -log10(max(d$p[which(d$p_fdr < 0.05)])) else NA,
    groups = groups, points = d |> dplyr::select(-y)
  )
}

# Move labels apart to at least `gap`, keeping their order and staying inside [lo, hi].
spread <- function(x, gap, lo, hi) {
  gap <- min(gap, (hi - lo) / max(1, length(x) - 1))
  for (i in seq_along(x)[-1]) x[i] <- max(x[i], x[i - 1] + gap)
  x[length(x)] <- min(x[length(x)], hi)
  for (i in rev(seq_along(x))[-1]) x[i] <- min(x[i], x[i + 1] - gap)
  x
}

manhattan_plot <- function(m, spec) {
  suppressPackageStartupMessages(library(ggplot2))
  noun <- if (m$anchor_type == "phenotype") "exposure" else "phenotype"
  by_cor <- spec$order == "correlation"
  dirs <- if (m$anchor_type == "phenotype" && all(m$points$effect %in% "log_hr")) c("higher risk", "lower risk") else c("positive", "negative")
  d <- m$points |> dplyr::mutate(
    x = if (by_cor) x_correlation else x_category,
    y = if (m$rank_by == "r2") r2 else logp,
    sig = factor(dplyr::case_when(p_fdr < 0.05 ~ "FDR < 0.05", p < 0.05 ~ "p < 0.05", TRUE ~ "n.s."), c("FDR < 0.05", "p < 0.05", "n.s.")),
    dir = ifelse(estimate >= 0, dirs[1], dirs[2]),
    label = ifelse(is.na(description) | description == "", target, paste0(ifelse(nchar(description) > 34, paste0(substr(description, 1, 32), "..."), description), " (", target, ")"))
  ) |> dplyr::filter(!is.na(y))
  top <- d |> dplyr::arrange(dplyr::desc(target == m$lead), dplyr::desc(y)) |> dplyr::distinct(target, .keep_all = TRUE) |> head(spec$label_n %or% 10)
  n <- m$n_variables
  xs <- scale_x_continuous(limits = c(0, n + 1), expand = expansion(mult = c(0.02, 0.02)))
  base <- theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), plot.title.position = "plot",
                                                legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0),
                                                plot.subtitle = element_text(colour = "grey35"))
  p <- ggplot(d, aes(x, y))
  if (!by_cor) {
    bands <- m$groups[m$groups$group_order %% 2 == 0, ]
    p <- p + geom_rect(data = bands, aes(xmin = from - .5, xmax = to + .5, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "grey95")
  } else if (m$n_with_r < n) {
    p <- p + ggplot2::annotate("rect", xmin = m$n_with_r + .5, xmax = n + .5, ymin = -Inf, ymax = Inf, fill = "grey95")
  }
  if (m$rank_by == "p" && is.finite(m$fdr_line %or% NA)) p <- p + geom_hline(yintercept = m$fdr_line, linetype = 3, colour = "grey45")
  p <- p + geom_point(aes(colour = sig, shape = dir), size = 1.6, alpha = .85) +
    ggrepel::geom_text_repel(data = top, aes(label = label), size = 2.3, max.overlaps = Inf, min.segment.length = 0, box.padding = 0.4, force = 2,
                             segment.size = 0.25, segment.colour = "grey55", colour = "grey20", seed = 1) +
    scale_colour_manual(values = c("FDR < 0.05" = "#C0392B", "p < 0.05" = "#E59866", "n.s." = "grey70"), name = NULL) +
    scale_shape_manual(values = stats::setNames(c(17, 6), dirs), name = NULL) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0.01, 0.12))) +
    labs(y = if (m$rank_by == "r2") expression("Approximate partial " * R^2) else expression(-log[10](p)), title = spec$title) + base
  if (!by_cor) {
    p <- p + scale_x_continuous(limits = c(0, n + 1), expand = expansion(mult = c(0.02, 0.02)), breaks = spread((m$groups$from + m$groups$to) / 2, 0.016 * n, 0, n + 1), labels = m$groups$group) +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
      labs(x = NULL, subtitle = paste0("Grouped by ", noun, " category; groups ordered by the mean R-squared of their Bonferroni hits", if ("other" %in% m$groups$group) "; the smallest are pooled as other"))
    return(ggplotGrob(p))
  }
  p <- p + xs + theme(axis.text.x = element_blank()) +
    labs(x = NULL, subtitle = sprintf("Left to right: %s (%s), then every other %s by |r| with it", m$lead, m$lead_rule, noun))
  # scale to the correlations present, or weak ones are invisible; the lead's own bar (r = 1) is cut off
  rmax <- min(1, max(0.2, ceiling(10 * max(0, abs(d$r[d$target != m$lead]), na.rm = TRUE)) / 10))
  b <- d |> dplyr::distinct(target, .keep_all = TRUE) |> dplyr::mutate(r = pmax(-rmax, pmin(rmax, r)))
  q <- ggplot(b, aes(x, r)) + geom_hline(yintercept = 0, colour = "grey60", linewidth = .3) +
    geom_segment(data = b[!is.na(b$r), ], aes(xend = x, yend = 0, colour = r), linewidth = max(.25, min(2, 250 / n))) +
    scale_colour_gradient2(low = "#257de0", mid = "grey80", high = "#ec4647", limits = c(-rmax, rmax), guide = "none") +
    scale_y_continuous(limits = c(-rmax, rmax), breaks = c(-rmax, 0, rmax)) + xs +
    labs(x = sprintf("%ss ordered by correlation with %s", tools::toTitleCase(noun), m$lead), y = "Spearman r") + base + theme(axis.text.x = element_blank())
  if (m$n_with_r < n) {
    # Spelled out: a third of NHANES labs are run in different subsamples
    q <- q + ggplot2::annotate("rect", xmin = m$n_with_r + .5, xmax = n + .5, ymin = -Inf, ymax = Inf, fill = "grey95") +
      labs(caption = sprintf("Shaded: %d %ss measured in fewer than %d of the same people as %s, so r is unknown", n - m$n_with_r, noun, MIN_PAIRS, m$lead))
  }
  g <- rbind(ggplotGrob(p), ggplotGrob(q), size = "max")
  panels <- g$layout$t[g$layout$name == "panel"]
  g$heights[panels] <- grid::unit(c(3.2, 1), "null")
  g
}

if (sys.nframe() == 0L) {
  spec <- jsonlite::read_json(commandArgs(trailingOnly = TRUE)[1])
  m <- manhattan_data(spec)
  if (length(spec$source_run)) m$source_run <- spec$source_run
  jsonlite::write_json(m, spec$data_file, dataframe = "rows", na = "null", null = "null", digits = NA, auto_unbox = TRUE)
  if (length(spec$out_base)) {
    g <- manhattan_plot(m, spec)
    for (ext in c("png", "pdf")) {
      args <- list(paste0(spec$out_base, ".", ext), g, width = 9, height = 5.6)
      if (ext == "png") args <- c(args, list(dpi = 300, bg = "white"))
      if (ext == "pdf" && capabilities("cairo")) args <- c(args, list(device = grDevices::cairo_pdf))
      do.call(ggplot2::ggsave, args)
    }
  }
  message("wrote ", spec$data_file)
}
