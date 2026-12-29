# exwas-studio R engine
# ---------------------------------------------------------------------------
# One engine for exposome-wide (ExWAS) and phenome-wide (PheWAS) scans.
#
# The statistical recipe mirrors the exposome-phenome atlas pipeline in
# chiragjp/nhanespewas (pipeline/pe_by_tables_adj.R + pipeline/pe_meta_uwls_adj.R):
#   1. every (phenotype, exposure) pair is estimated separately within each
#      analysis *unit* (an NHANES survey cycle) with a survey-weighted GLM
#      (nhanespewas::pe_by_table_flex_adjust): phenotype scaled (SD units),
#      continuous exposures log10-transformed and scaled, categorical exposures
#      as factors, "continuous-rank" exposures scaled;
#   2. unit-level estimates are combined with unrestricted weighted least
#      squares meta-analysis (Stanley & Doucouliagos 2013; Stanley et al. 2023);
#   3. multiple testing is controlled within the scan (BH-FDR and Bonferroni).
#
# Units are abstract on purpose. NHANES units are survey cycles; a future
# cohort adapter supplies cohorts as units and the meta-analysis is unchanged.
# Every function here is deterministic given (data, params), so a step's
# analysis.R + this file reproduce its outputs exactly.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(purrr)
  library(tibble)
  library(jsonlite)
})

STUDIO_ENGINE_VERSION <- "0.2.0"

# Statistics versions, one per step family. Bump a family's number only when a change
# can alter its numbers; the studio marks steps stale on these, not on any engine edit.
# (scan covers sensitivity, dose_response and vibration.)
STUDIO_STATS_VERSION <- list(atlas_seed = 1L, scan = 1L, stratified = 3L, replication = 1L, evidence = 3L, literature_check = 1L, ranges = 2L)

# Atlas model numbering: the index of the scenario in nhanespewas::adjustment_models.
ATLAS_SCENARIOS <- c(
  "base",                                 # 1
  "age_sex_ethnicity_income_education",   # 2
  "age_sex",                              # 3
  "age",                                  # 4
  "sex",                                  # 5
  "age_sex_ethnicity",                    # 6
  "age_sex_income_education",             # 7
  "income_education",                     # 8
  "ethnicity"                             # 9
)

SERIES_YEARS <- c(A = 1999, B = 2001, C = 2003, D = 2005, E = 2007, F = 2009,
                  G = 2011, H = 2013, I = 2015, J = 2017, K = 2019, L = 2021)

# Mortality outcomes (MORT_ALL, MORT_HEART, ...) live in their own file beside this one.
local({
  here <- unlist(lapply(sys.frames(), function(f) f$ofile))
  source(file.path(dirname(utils::tail(here, 1)), "studio_mortality.R"), local = globalenv())
  source(file.path(dirname(utils::tail(here, 1)), "studio_ctd.R"), local = globalenv())
  source(file.path(dirname(utils::tail(here, 1)), "studio_literature_check.R"), local = globalenv())
})

studio_log <- function(...) {
  message(sprintf("[exwas-studio %s] %s", format(Sys.time(), "%H:%M:%S"), paste0(...)))
}

load_nhanespewas <- function() {
  src <- Sys.getenv("NHANESPEWAS_PATH")
  if (nzchar(src) && file.exists(file.path(src, "DESCRIPTION")) && requireNamespace("devtools", quietly = TRUE)) {
    suppressPackageStartupMessages(devtools::load_all(src, quiet = TRUE))
  } else {
    suppressPackageStartupMessages(library(nhanespewas))
  }
  invisible(TRUE)
}

# ---------------------------------------------------------------------------
# Meta-analysis (identical to nhanespewas R/meta.R::stanley_meta)
# ---------------------------------------------------------------------------
stanley_meta <- function(dat) {
  dat <- dat |> select(estimate, statistic, std.error, p.value) |> mutate(variance = std.error^2)
  k <- nrow(dat)
  if (k == 1) {
    return(list(estimate = dat$estimate, std.error = dat$std.error, zval = dat$statistic,
                pval = dat$p.value, pval.stouffer = dat$p.value, k = k,
                h.squared = NA_real_, Q = NA_real_, I.squared = NA_real_))
  }
  mod <- lm(statistic ~ I(1 / std.error) - 1, dat)
  m <- k - 1
  mse <- 1 / (k - 1) * sum((fitted(mod) - dat$statistic)^2)
  sse <- sum((fitted(mod) - dat$statistic)^2)
  wt <- 1 / dat$variance
  estimate <- sum(dat$estimate * wt) / sum(wt)
  se <- sqrt(mse / sum(1 / dat$variance))
  zval <- estimate / se
  pval <- pt(abs(zval), df = m, lower.tail = FALSE) * 2
  pval.stouffer <- pnorm(abs(sum(dat$statistic) / sqrt(m + 1)), lower.tail = FALSE) * 2
  i2 <- max((mse - 1) / mse, 0)
  list(estimate = estimate, std.error = se, zval = zval, pval = pval, pval.stouffer = pval.stouffer,
       k = k, h.squared = mse, Q = sse, I.squared = i2)
}

# identical to nhanespewas:::log10_xform_variable
log10_xform_variable <- function(x) {
  if (any(x == 0, na.rm = TRUE)) x[x == 0 & !is.na(x)] <- sqrt(min(x[x > 0 & !is.na(x)]))
  log10(x)
}

# ---------------------------------------------------------------------------
# Inclusion criteria
# ---------------------------------------------------------------------------
# A criterion is an R expression over NHANES variable names, e.g.
#   "RIDEXPRG == 1"                     (pregnant at exam)
#   "DIQ010 == 1 & RIDAGEYR >= 20"      (adults with self-reported diabetes)
# The server validates the grammar before it gets here; we re-check.
CRITERIA_ALLOWED <- "^[A-Za-z0-9_ .()<>=!&|%,+*/-]*$"

criteria_variables <- function(criteria) {
  if (is.null(criteria) || !nzchar(criteria)) return(character())
  if (!grepl(CRITERIA_ALLOWED, criteria)) stop("criteria contains disallowed characters: ", criteria)
  setdiff(all.vars(parse(text = criteria)[[1]]), c("TRUE", "FALSE"))
}

# Add columns `vars` to a merged unit table by looking each one up in its own
# NHANES table for the same cycle (joined on SEQN).
#
# nhanespewas::get_table_names_for_varname() picks the largest table for a
# Begin.Year, which for 2017 returns the 2017-March 2020 "pre-pandemic" P_*
# files: different participant IDs and text-coded answers. Here the table is
# chosen by the cycle's own naming (no suffix for 1999, _B.._J otherwise),
# never P_*, and must share participants with the unit table.
# Returns list(tab = merged table, error = NULL) or list(tab = NULL, error = msg).
attach_variables <- function(con, merged_tab, series, vars) {
  missing <- setdiff(vars, colnames(merged_tab))
  year <- SERIES_YEARS[[series]]
  for (v in missing) {
    cands <- dplyr::tbl(con, "variable_names_epcf") |> dplyr::filter(Variable.Name == !!v, Begin.Year == !!year) |>
      dplyr::distinct(Data.File.Name) |> dplyr::collect() |> dplyr::pull(Data.File.Name)
    cands <- cands[!grepl("^P_", cands) & cands %in% DBI::dbListTables(con)]
    if (!length(cands)) return(list(tab = NULL, error = sprintf("%s not collected in cycle %s", v, series)))
    own <- if (series == "A") !grepl("_[A-Z]$", cands) else grepl(paste0("_", series, "$"), cands)
    cands <- c(cands[own], cands[!own])
    best <- NULL; best_overlap <- 0
    for (tab_name in cands) {
      vals <- dplyr::tbl(con, tab_name) |> dplyr::select(SEQN, dplyr::all_of(v)) |> dplyr::collect()
      vals <- vals[!duplicated(vals$SEQN) & !is.na(vals[[v]]), , drop = FALSE]
      overlap <- sum(merged_tab$SEQN %in% vals$SEQN)
      if (overlap > best_overlap) { best <- vals; best_overlap <- overlap }
      if (overlap > 0 && tab_name == cands[1]) break
    }
    if (is.null(best)) return(list(tab = NULL, error = sprintf("%s: no participants in common with the unit table in cycle %s (tables tried: %s)", v, series, paste(cands, collapse = ", "))))
    if (!is.numeric(best[[v]])) return(list(tab = NULL, error = sprintf("%s is not numeric in cycle %s", v, series)))
    merged_tab <- merged_tab |> dplyr::left_join(best, by = "SEQN")
  }
  list(tab = merged_tab, error = NULL)
}

apply_criteria <- function(merged_tab, criteria) {
  if (is.null(criteria) || !nzchar(criteria)) return(merged_tab)
  keep <- eval(parse(text = criteria)[[1]], envir = merged_tab, enclos = baseenv())
  keep[is.na(keep)] <- FALSE
  merged_tab[keep, , drop = FALSE]
}

# ---------------------------------------------------------------------------
# NHANES adapter: enumerate pairs and build unit tables
# ---------------------------------------------------------------------------
sample_size_file <- function() {
  f <- Sys.getenv("EXWAS_STUDIO_SAMPLE_SIZE_FILE")
  if (nzchar(f) && file.exists(f)) return(f)
  system.file("extdata", "sample_size_pe_category_0824.csv", package = "nhanespewas")
}

table_series <- function(con) {
  dplyr::tbl(con, "table_names_epcf") |> dplyr::select(Data.File.Name, series) |> dplyr::collect() |>
    dplyr::distinct(Data.File.Name, .keep_all = TRUE)
}

nhanes_pairs <- function(con, anchor_type, anchor, targets = NULL, series = NULL, min_n = 500, allow_duplicate_units = FALSE) {
  ss <- utils::read.csv(sample_size_file(), stringsAsFactors = FALSE)
  if (anchor_type == "phenotype") {
    ss <- ss[ss$pvarname == anchor, , drop = FALSE]
    if (length(targets)) ss <- ss[ss$evarname %in% targets, , drop = FALSE]
  } else {
    ss <- ss[ss$evarname == anchor, , drop = FALSE]
    if (length(targets)) ss <- ss[ss$pvarname %in% targets, , drop = FALSE]
  }
  if (nrow(ss) == 0) return(tibble())
  ts <- table_series(con)
  ss <- ss |> dplyr::left_join(ts, by = c("p_table_name" = "Data.File.Name"))
  if (length(series)) ss <- ss[ss$series %in% series, , drop = FALSE]
  # The atlas requires n >= 500 within the unit (pre-criteria). With inclusion
  # criteria the realised n is re-checked after filtering (see min_n_after).
  ss <- ss[ss$n >= min_n, , drop = FALSE]
  ss <- tibble::as_tibble(ss)
  if (!isTRUE(allow_duplicate_units)) {
    # Some exposures sit in two tables in the same cycle (e.g. URX1NP in 2013).
    # Treating both as separate units double-counts the cycle in the
    # meta-analysis (the atlas does this); keep the larger table.
    ss <- ss |> dplyr::group_by(pvarname, evarname, series) |> dplyr::slice_max(n, n = 1, with_ties = FALSE) |> dplyr::ungroup()
  }
  ss
}

# Exposure type for one table, exactly as pipeline/pe_by_tables_adj.R does it
# (levels looked up per table, not pooled across cycles).
e_type_for_table <- function(con, varname, e_table) {
  elvl <- dplyr::tbl(con, "e_variable_levels") |> dplyr::filter(Data.File.Name == !!e_table, Variable.Name == !!varname) |>
    dplyr::collect() |> dplyr::filter(!is.na(values)) |> dplyr::pull(values)
  if (grepl("CNT$", varname)) return(list(vartype = "continuous-rank", varlevels = elvl))
  if (grepl("^PAQ", varname)) return(list(vartype = "continuous", varlevels = NULL))
  if (length(elvl) == 1) return(list(vartype = "continuous", varlevels = NULL))
  if (any(elvl < 1 & elvl > 0) | any(round(elvl) != elvl)) return(list(vartype = "continuous-rank", varlevels = sort(elvl)))
  if (all(round(elvl) == elvl)) return(list(vartype = "categorical", varlevels = sort(elvl)))
  list(vartype = "continuous", varlevels = NULL)
}

adjustment_for <- function(evarname, pvarname, scenarios, extra_covariates, merged_tab) {
  adj <- nhanespewas::adjustment_scenario_for_variable(evarname, pvarname)
  adj <- adj[adj$scenario %in% scenarios, , drop = FALSE]
  if (length(extra_covariates)) {
    extra <- purrr::map_dfr(setdiff(unique(adj$scenario), character()), function(sc) {
      tibble(scenario = sc, variables = extra_covariates, domain = adj$domain[1])
    })
    adj <- dplyr::bind_rows(adj, extra)
    # a base scenario with NA plus extra covariates becomes an adjusted model
    adj <- adj |> dplyr::group_by(scenario) |>
      dplyr::filter(!(is.na(variables) & dplyr::n() > 1)) |> dplyr::ungroup()
  }
  # Drop adjusters that do not vary in this (possibly restricted) sample, e.g.
  # RIAGENDR within a female-only study; svyglm would otherwise return NA.
  adj_vars <- setdiff(unique(adj$variables), NA)
  constant <- adj_vars[vapply(adj_vars, function(v) {
    if (!v %in% colnames(merged_tab)) return(FALSE)
    length(unique(stats::na.omit(merged_tab[[v]]))) < 2
  }, logical(1))]
  if (length(constant)) {
    adj <- adj |> dplyr::filter(!(variables %in% constant))
    for (sc in setdiff(unique(adj_scen <- scenarios), unique(adj$scenario))) {
      adj <- dplyr::bind_rows(adj, tibble(scenario = sc, variables = NA_character_, domain = "default"))
    }
  }
  attr(adj, "dropped_constant") <- constant
  adj
}

extract_terms <- function(fit, row, unit, scenarios_run) {
  res <- fit$result
  if (is.null(res)) return(tibble())
  purrr::map_dfr(seq_along(res$models), function(i) {
    m <- res$models[[i]]
    td <- if (!is.null(m$result)) m$result$tidied else if (!is.null(m$tidied)) m$tidied else NULL
    if (is.null(td)) return(tibble())
    td <- td[grepl("^expo", td$term), , drop = FALSE]
    if (nrow(td) == 0) return(tibble())
    sc <- scenarios_run[i]
    tibble(
      phenotype = row$pvarname, exposure = row$evarname, unit = unit,
      model_number = match(sc, ATLAS_SCENARIOS), scenario = sc,
      term = td$term, estimate = td$estimate, std.error = td$std.error,
      statistic = td$statistic, p.value = td$p.value, n = res$unweighted_n
    )
  })
}

run_unit_group <- function(con, rows, p_table, e_table, unit, opts) {
  out <- list(results = tibble(), errors = tibble(), samples = tibble())
  m_table <- tryCatch(
    nhanespewas::get_expo_pheno_tables(con, p_table, e_table) |> nhanespewas::figure_out_weight(),
    error = function(e) { out$errors <<- tibble(unit = unit, phenotype = rows$pvarname, exposure = rows$evarname, stage = "tables", message = conditionMessage(e)); NULL })
  if (is.null(m_table)) return(out)

  need <- unique(c(criteria_variables(opts$criteria), opts$extra_covariates))
  if (length(need)) {
    mt <- attach_variables(con, m_table$merged_tab, unit, need)
    if (is.null(mt$tab)) {
      out$errors <- tibble(unit = unit, phenotype = rows$pvarname, exposure = rows$evarname, stage = "criteria", message = mt$error)
      return(out)
    }
    m_table$merged_tab <- mt$tab
  }
  n_before <- nrow(m_table$merged_tab)
  m_table$merged_tab <- apply_criteria(m_table$merged_tab, opts$criteria)
  out$samples <- tibble(unit = unit, p_table = p_table, e_table = e_table, n_merged = n_before, n_after_criteria = nrow(m_table$merged_tab))
  if (nrow(m_table$merged_tab) < opts$min_n_after) {
    out$errors <- tibble(unit = unit, phenotype = rows$pvarname, exposure = rows$evarname, stage = "sample_size",
                         message = sprintf("only %d participants after criteria (< %d)", nrow(m_table$merged_tab), opts$min_n_after))
    return(out)
  }

  pe_safely <- purrr::safely(nhanespewas::pe_by_table_flex_adjust)
  res <- vector("list", nrow(rows))
  errs <- vector("list", nrow(rows))
  for (ii in seq_len(nrow(rows))) {
    rw <- rows[ii, ]
    e_levels <- tryCatch(e_type_for_table(con, rw$evarname, e_table), error = function(e) list(vartype = "continuous", varlevels = NULL))
    adj <- adjustment_for(rw$evarname, rw$pvarname, opts$scenarios, opts$extra_covariates, m_table$merged_tab)
    scen_run <- unique(adj$scenario)
    m_row <- m_table
    pre_logged <- FALSE
    if (e_levels$vartype == "continuous" && !isTRUE(opts$quantile)) {
      # The atlas log-transforms (zeros -> sqrt of the smallest positive value)
      # on the merged table before any row is dropped; do the same so the
      # zero replacement does not depend on the covariate filter below.
      m_row$merged_tab[[rw$evarname]] <- log10_xform_variable(m_row$merged_tab[[rw$evarname]])
      pre_logged <- TRUE
    }
    if (identical(opts$sample_definition, "atlas")) {
      # The atlas fits all 9 models on one sample: complete cases for the
      # covariates of every scenario. Keep that sample whichever models are
      # requested, so estimates match the atlas.
      all_adj <- nhanespewas::adjustment_scenario_for_variable(rw$evarname, rw$pvarname)
      need_vars <- intersect(setdiff(unique(c(all_adj$variables, opts$extra_covariates)), NA), colnames(m_row$merged_tab))
      m_row$merged_tab <- m_row$merged_tab[stats::complete.cases(m_row$merged_tab[, need_vars, drop = FALSE]), , drop = FALSE]
    }
    args <- list(m_row, rw$pvarname, rw$evarname, adj, logxform_p = FALSE, scale_p = TRUE)
    if (e_levels$vartype == "continuous") {
      if (isTRUE(opts$quantile)) {
        args <- c(args, list(logxform_e = FALSE, scale_e = FALSE, quantile_expo = opts$quantile_breaks, exposure_levels = NULL))
      } else {
        args <- c(args, list(logxform_e = !pre_logged, scale_e = TRUE, quantile_expo = NULL, exposure_levels = NULL))
      }
    } else if (e_levels$vartype == "categorical") {
      args <- c(args, list(logxform_e = FALSE, scale_e = FALSE, quantile_expo = NULL, exposure_levels = e_levels$varlevels))
    } else {
      args <- c(args, list(logxform_e = FALSE, scale_e = TRUE, quantile_expo = NULL, exposure_levels = NULL))
    }
    fit <- suppressMessages(do.call(pe_safely, args))
    if (!is.null(fit$error)) {
      errs[[ii]] <- tibble(unit = unit, phenotype = rw$pvarname, exposure = rw$evarname, stage = "model", message = conditionMessage(fit$error))
    } else {
      r <- extract_terms(fit, rw, unit, scen_run)
      if (nrow(r)) r$exposure_type <- e_levels$vartype
      res[[ii]] <- r
      model_errs <- purrr::compact(lapply(seq_along(fit$result$models), function(i) {
        e <- fit$result$models[[i]]$error
        if (is.null(e)) NULL else sprintf("%s: %s", scen_run[i], conditionMessage(e))
      }))
      if (length(model_errs)) {
        errs[[ii]] <- tibble(unit = unit, phenotype = rw$pvarname, exposure = rw$evarname, stage = "model", message = paste(unlist(model_errs), collapse = " | "))
      }
    }
  }
  out$results <- dplyr::bind_rows(res)
  out$errors <- dplyr::bind_rows(out$errors, dplyr::bind_rows(errs))
  out
}

# ---------------------------------------------------------------------------
# Scan: per-unit estimates for every pair, then meta-analysis
# ---------------------------------------------------------------------------
scan_units <- function(con_factory, pairs, opts) {
  groups <- pairs |> dplyr::group_by(p_table_name, e_table_name, series) |> dplyr::group_split()
  studio_log(sprintf("%d pairs in %d unit-table groups; %d cores", nrow(pairs), length(groups), opts$cores))
  worker <- function(g) {
    con <- con_factory()
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    studio_log(sprintf("unit %s: %s x %s (%d pairs)", g$series[1], g$p_table_name[1], g$e_table_name[1], nrow(g)))
    run_unit_group(con, g, g$p_table_name[1], g$e_table_name[1], g$series[1], opts)
  }
  outs <- if (opts$cores > 1 && .Platform$OS.type == "unix") {
    parallel::mclapply(groups, worker, mc.cores = opts$cores, mc.preschedule = FALSE)
  } else lapply(groups, worker)
  bad <- vapply(outs, function(o) inherits(o, "try-error") || is.null(o$results), logical(1))
  errs <- dplyr::bind_rows(lapply(outs[!bad], `[[`, "errors"))
  if (any(bad)) errs <- dplyr::bind_rows(errs, tibble(unit = NA, phenotype = NA, exposure = NA, stage = "worker", message = vapply(outs[bad], function(o) paste(as.character(o), collapse = " "), "")))
  list(
    per_unit = dplyr::bind_rows(lapply(outs[!bad], `[[`, "results")),
    errors = errs,
    samples = dplyr::bind_rows(lapply(outs[!bad], `[[`, "samples"))
  )
}

meta_analyze <- function(per_unit, by = character()) {
  if (nrow(per_unit) == 0) return(tibble())
  keys <- c("phenotype", "exposure", "term", "model_number", "scenario", by)
  per_unit |>
    dplyr::filter(is.finite(estimate), is.finite(std.error), std.error > 0) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::group_modify(function(d, k) {
      m <- tryCatch(stanley_meta(d), error = function(e) NULL)
      if (is.null(m)) return(tibble())
      tibble(estimate = m$estimate, std_error = m$std.error, statistic = m$zval, p_value = m$pval,
             p_value_stouffer = m$pval.stouffer, i_squared = m$I.squared, q = m$Q, k = m$k,
             n_total = sum(d$n), units = paste(sort(unique(d$unit)), collapse = ";"))
    }) |> dplyr::ungroup()
}

add_multiple_testing <- function(meta, by = character()) {
  if (nrow(meta) == 0) return(meta)
  meta |> dplyr::group_by(dplyr::across(dplyr::all_of(c("model_number", by)))) |>
    dplyr::mutate(n_tests = dplyr::n(),
                  p_fdr = stats::p.adjust(p_value, "BH"),
                  p_bonferroni = pmin(p_value * dplyr::n(), 1)) |>
    dplyr::ungroup() |> dplyr::arrange(model_number, p_value)
}

describe_variables <- function(con, vars) {
  if (!length(vars)) return(tibble(variable = character(), description = character()))
  deaths <- vars[is_mortality(vars)]
  if (length(deaths)) {
    return(dplyr::bind_rows(tibble(variable = deaths, description = unname(vapply(MORTALITY_CAUSES[deaths], `[[`, "", "label"))),
                            describe_variables(con, setdiff(vars, deaths))))
  }
  d <- tryCatch(
    dplyr::tbl(con, "variable_names_epcf") |> dplyr::filter(Variable.Name %in% !!vars) |>
      dplyr::select(Variable.Name, Variable.Description) |> dplyr::collect(),
    error = function(e) tibble(Variable.Name = character(), Variable.Description = character()))
  d |> dplyr::group_by(Variable.Name) |> dplyr::summarise(description = dplyr::first(Variable.Description), .groups = "drop") |>
    dplyr::rename(variable = Variable.Name)
}

annotate <- function(con, tab) {
  if (nrow(tab) == 0) return(tab)
  d <- describe_variables(con, unique(c(tab$phenotype, tab$exposure)))
  tab |>
    dplyr::left_join(d |> dplyr::rename(phenotype = variable, phenotype_desc = description), by = "phenotype") |>
    dplyr::left_join(d |> dplyr::rename(exposure = variable, exposure_desc = description), by = "exposure")
}

# ---------------------------------------------------------------------------
# Output helpers
# ---------------------------------------------------------------------------
write_table <- function(tab, out_dir, name) {
  utils::write.csv(tab, file.path(out_dir, paste0(name, ".csv")), row.names = FALSE, na = "")
  jsonlite::write_json(tab, file.path(out_dir, paste0(name, ".json")), dataframe = "rows", na = "null", digits = NA, auto_unbox = TRUE)
}

stats_family <- function(type) {
  if (is.null(type) || !type %in% names(STUDIO_STATS_VERSION)) "scan" else type
}

write_run_info <- function(out_dir, params, extra = list()) {
  pkgs <- c("nhanespewas", "survey", "survival", "dplyr", "DBI", "RSQLite")
  versions <- vapply(pkgs, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), "")
  info <- c(list(
    engine_version = STUDIO_ENGINE_VERSION,
    stats_version = STUDIO_STATS_VERSION[[stats_family(params$type)]],
    r_version = R.version.string,
    platform = R.version$platform,
    packages = as.list(versions),
    finished_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    params = params
  ), extra)
  jsonlite::write_json(info, file.path(out_dir, "run_info.json"), auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
}

default_opts <- function(p) {
  list(
    scenarios = if (length(p$models)) ATLAS_SCENARIOS[unlist(p$models)] else ATLAS_SCENARIOS[c(1, 2, 6)],
    criteria = if (is.null(p$criteria)) "" else p$criteria,
    extra_covariates = if (is.null(p$extra_covariates)) character() else unlist(p$extra_covariates),
    quantile = isTRUE(p$quantile),
    quantile_breaks = if (length(p$quantile_breaks)) unlist(p$quantile_breaks) else c(0, .25, .5, .75, 1),
    min_n = if (is.null(p$min_n)) 500 else p$min_n,
    min_n_after = if (is.null(p$min_n_after)) 200 else p$min_n_after,
    sample_definition = if (is.null(p$sample_definition)) "atlas" else p$sample_definition,
    cores = if (is.null(p$cores)) max(1, min(4, parallel::detectCores() - 1)) else p$cores,
    min_variation = if (is.null(p$min_variation)) 10L else as.integer(p$min_variation),
    # mortality outcomes only
    min_events = if (is.null(p$min_events)) 50 else p$min_events,
    exclude_first_years = if (is.null(p$exclude_first_years)) 0 else p$exclude_first_years
  )
}

# ---------------------------------------------------------------------------
# Step entry points (called from each step's analysis.R)
# ---------------------------------------------------------------------------

# atlas_seed: read the pre-computed atlas results for the study anchor.
studio_atlas_seed <- function(params, out_dir, atlas_db, nhanes_db) {
  acon <- DBI::dbConnect(RSQLite::SQLite(), atlas_db, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(acon), add = TRUE)
  col <- if (params$anchor_type == "phenotype") "pvarname" else "evarname"
  models <- if (length(params$models)) unlist(params$models) else 1:9
  q <- sprintf('SELECT * FROM adjusted_meta_uwls WHERE %s = ?', col)
  meta <- DBI::dbGetQuery(acon, q, params = list(params$anchor))
  if (nrow(meta) == 0) stop("anchor ", params$anchor, " not found in atlas table adjusted_meta_uwls")
  meta <- tibble::as_tibble(meta)
  term_col <- intersect(c("term", "expo_name"), colnames(meta))[1]
  meta <- meta |> dplyr::transmute(
    phenotype = pvarname, exposure = evarname, term = .data[[term_col]],
    model_number = as.integer(model_number), scenario = ATLAS_SCENARIOS[as.integer(model_number)],
    estimate = estimate.uwls, std_error = std.error.uwls, statistic = statistic.uwls, p_value = p.value.uwls,
    p_value_stouffer = if ("p.value.stouffer" %in% colnames(meta)) p.value.stouffer else NA_real_,
    i_squared = i.squared.uwls, q = if ("Q.uwls" %in% colnames(meta)) Q.uwls else NA_real_, k = k.uwls,
    n_total = NA_real_, units = NA_character_
  ) |> dplyr::filter(model_number %in% models, grepl("^expo", term))

  per_unit <- tryCatch({
    col2 <- if (params$anchor_type == "phenotype") "phenotype" else "exposure"
    pu <- DBI::dbGetQuery(acon, sprintf("SELECT * FROM pe WHERE %s = ?", col2), params = list(params$anchor))
    tibble::as_tibble(pu) |> dplyr::filter(grepl("^expo", term), as.integer(model_number) %in% models) |>
      dplyr::transmute(phenotype, exposure, unit = series, model_number = as.integer(model_number),
                       scenario = ATLAS_SCENARIOS[as.integer(model_number)], term, estimate, std.error, statistic, p.value,
                       n = if ("nobs" %in% colnames(pu)) nobs else NA_real_)
  }, error = function(e) tibble())

  ncon <- DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(ncon), add = TRUE)
  meta <- add_multiple_testing(meta) |> annotate(con = ncon)
  write_table(meta, out_dir, "meta")
  write_table(per_unit, out_dir, "per_unit")
  write_run_info(out_dir, params, list(atlas_db = basename(atlas_db), source = "atlas"))
  invisible(meta)
}

# Pairs for a scan. Mortality outcomes come from the linked follow-up, not the sample-size
# file's phenotypes; a PheWAS includes all of them when `mortality` is set.
scan_pairs <- function(con, params, opts, targets, series) {
  if (params$anchor_type == "phenotype" && is_mortality(params$anchor)) return(mortality_pairs(con, params$anchor, targets, series, opts$min_n))
  pairs <- nhanes_pairs(con, params$anchor_type, params$anchor, setdiff(targets, names(MORTALITY_CAUSES)), series, opts$min_n, isTRUE(params$allow_duplicate_units))
  if (params$anchor_type != "exposure") return(pairs)
  deaths <- if (length(targets)) targets[is_mortality(targets)] else if (isTRUE(params$mortality)) names(MORTALITY_CAUSES)
  if (length(targets) && all(is_mortality(targets))) pairs <- tibble()
  dplyr::bind_rows(pairs, mortality_pairs(con, deaths, params$anchor, series, opts$min_n))
}

# Cycle-level estimates and their combination for one set of options.
scan_estimates <- function(con_factory, pairs, opts) {
  death <- is_mortality(pairs$pvarname)
  r <- if (any(!death)) scan_units(con_factory, pairs[!death, , drop = FALSE], opts) else list(per_unit = tibble(), errors = tibble(), samples = tibble())
  r$meta <- meta_analyze(r$per_unit)
  if (any(death)) {
    m <- mortality_scan(con_factory, pairs[death, , drop = FALSE], opts)
    for (part in names(m)) r[[part]] <- dplyr::bind_rows(r[[part]], m[[part]])
  }
  r
}

# scan: recompute the ExWAS / PheWAS from individual-level data.
studio_scan <- function(params, out_dir, nhanes_db) {
  load_nhanespewas()
  opts <- default_opts(params)
  con_factory <- function() DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO)
  con <- con_factory(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  targets <- if (length(params$targets)) unlist(params$targets) else NULL
  series <- if (length(params$series)) unlist(params$series) else NULL
  pairs <- scan_pairs(con, params, opts, targets, series)
  if (nrow(pairs) == 0) stop("no eligible (phenotype, exposure, series) pairs for this scan")
  target_col <- if (params$anchor_type == "phenotype") "evarname" else "pvarname"
  no_pairs <- setdiff(targets, pairs[[target_col]])
  if (length(no_pairs)) studio_log("targets with no eligible pair (n >= ", opts$min_n, " in a cycle): ", paste(no_pairs, collapse = ", "))

  strata <- params$strata
  if (length(strata)) {
    # stratified scan: one scan per stratum, then a heterogeneity test
    all <- purrr::map(strata, function(s) {
      o <- opts
      o$criteria <- paste(Filter(nzchar, c(if (nzchar(opts$criteria)) sprintf("(%s)", opts$criteria), sprintf("(%s)", s$criteria))), collapse = " & ")
      studio_log("stratum ", s$label, ": ", o$criteria)
      r <- scan_estimates(con_factory, pairs, o)
      if (nrow(r$per_unit)) r$per_unit$stratum <- s$label
      if (nrow(r$meta)) r$meta$stratum <- s$label
      if (nrow(r$errors)) r$errors$stratum <- s$label
      if (nrow(r$samples)) r$samples$stratum <- s$label
      r
    })
    per_unit <- dplyr::bind_rows(purrr::map(all, "per_unit"))
    errors <- dplyr::bind_rows(purrr::map(all, "errors"))
    samples <- dplyr::bind_rows(purrr::map(all, "samples"))
    meta <- dplyr::bind_rows(purrr::map(all, "meta")) |> add_multiple_testing(by = "stratum")
    method <- if (is.null(params$heterogeneity_method)) "interaction" else params$heterogeneity_method
    if (method == "interaction") {
      studio_log("between-stratum test: pooled survey-weighted interaction model")
      ih <- studio_interaction(con_factory, pairs, opts, strata)
      het <- ih$het
      if (nrow(ih$errors)) errors <- dplyr::bind_rows(errors, ih$errors |> dplyr::mutate(stratum = "between"))
      n_null <- if (is.null(params$null_splits)) 0L else as.integer(params$null_splits)
      if (n_null > 0 && length(ih$by_pair)) {
        primary <- if (is.null(params$null_model)) opts$scenarios[1] else ATLAS_SCENARIOS[as.integer(params$null_model)]
        studio_log(sprintf("null calibration: %d pseudo-splits, model %s", n_null, primary))
        nul <- interaction_null(ih$by_pair, opts, vapply(strata, `[[`, "", "label"), n_null, primary)
        write_table(nul, out_dir, "null_calibration")
        obs <- het[het$scenario == primary & !is.na(het$p_heterogeneity), , drop = FALSE]
        null_summary <- list(model = match(primary, ATLAS_SCENARIOS), n_splits = n_null,
          observed_fdr05 = sum(obs$p_heterogeneity_fdr < 0.05), observed_p05 = sum(obs$p_heterogeneity < 0.05), n_tested = nrow(obs),
          null_mean_fdr05 = mean(nul$n_fdr05), null_max_fdr05 = max(nul$n_fdr05),
          null_share_p05 = sum(nul$n_p05) / sum(nul$n_tested),
          empirical_p = (1 + sum(nul$n_fdr05 >= sum(obs$p_heterogeneity_fdr < 0.05))) / (1 + n_null))
        jsonlite::write_json(null_summary, file.path(out_dir, "null_summary.json"), auto_unbox = TRUE, digits = NA)
      }
      # keep Cochran's Q alongside for comparison
      cq <- studio_stratum_heterogeneity(meta)
      if (nrow(cq) && nrow(het)) het <- het |> dplyr::left_join(cq |> dplyr::select(phenotype, exposure, term, model_number, p_cochran = p_heterogeneity, min_k = min_k), by = c("phenotype", "exposure", "term", "model_number"))
    } else {
      het <- studio_stratum_heterogeneity(meta) |> dplyr::mutate(method = "cochran")
    }
    write_table(annotate(con, het), out_dir, "heterogeneity")
  } else {
    r <- scan_estimates(con_factory, pairs, opts)
    per_unit <- r$per_unit; errors <- r$errors; samples <- r$samples
    meta <- r$meta |> add_multiple_testing()
  }
  if (length(no_pairs)) {
    errors <- dplyr::bind_rows(errors, tibble(unit = NA_character_,
      phenotype = if (params$anchor_type == "phenotype") params$anchor else no_pairs,
      exposure = if (params$anchor_type == "phenotype") no_pairs else params$anchor,
      stage = "eligibility", message = sprintf("no cycle with n >= %d for this pair in the sample-size file", opts$min_n)))
  }
  write_table(per_unit, out_dir, "per_unit")
  write_table(errors, out_dir, "errors")
  write_table(samples, out_dir, "samples")
  if (nrow(meta) == 0) {
    msgs <- if (nrow(errors)) paste(utils::head(unique(errors$message), 3), collapse = "; ") else "no models converged"
    stop(sprintf("no estimates produced (%d errors). First errors: %s", nrow(errors), msgs))
  }
  write_table(annotate(con, meta), out_dir, "meta")
  missing_targets <- if (length(targets)) setdiff(targets, if (params$anchor_type == "phenotype") meta$exposure else meta$phenotype) else character()
  write_run_info(out_dir, params, list(n_pairs = nrow(pairs), targets_without_estimates = missing_targets, nhanes_db = basename(nhanes_db),
                                       sample_size_file = basename(sample_size_file()), opts = opts))
  invisible(meta)
}

studio_stratum_heterogeneity <- function(meta) {
  if (nrow(meta) == 0) return(tibble())
  meta |> dplyr::group_by(phenotype, exposure, term, model_number, scenario) |>
    dplyr::filter(dplyr::n() >= 2) |>
    dplyr::summarise(
      strata = paste(stratum, collapse = ";"),
      estimates = paste(signif(estimate, 4), collapse = ";"),
      q_between = { w <- 1 / std_error^2; b <- sum(w * estimate) / sum(w); sum(w * (estimate - b)^2) },
      df = dplyr::n() - 1,
      min_k = min(k),
      .groups = "drop") |>
    dplyr::mutate(p_heterogeneity = stats::pchisq(q_between, df, lower.tail = FALSE),
                  p_heterogeneity_fdr = stats::p.adjust(p_heterogeneity, "BH")) |>
    dplyr::arrange(p_heterogeneity)
}

# ---------------------------------------------------------------------------
# Between-stratum differences: pooled survey-weighted interaction model
# ---------------------------------------------------------------------------
# Cochran's Q on per-stratum UWLS estimates is badly anti-conservative when an
# association rests on few cycles (each UWLS SE then has k-1 df; with k = 2,
# one). It also compares betas in stratum-specific SD units. The default test
# instead stacks all cycles of a pair, standardises outcome and exposure on the
# combined sample, and fits
#   y ~ x * stratum + covariates + cycle
# with svyglm (weights / k, strata nested in cycle), testing the x:stratum
# terms with the design's residual df.

interaction_unit_data <- function(con, rows, p_table, e_table, unit, opts, strata) {
  out <- list(data = list(), errors = tibble())
  death <- p_table == MORTALITY_TABLE
  m_table <- tryCatch(if (death) mortality_unit(con, e_table) else nhanespewas::get_expo_pheno_tables(con, p_table, e_table) |> nhanespewas::figure_out_weight(),
                      error = function(e) NULL)
  if (is.null(m_table)) { out$errors <- tibble(unit = unit, phenotype = rows$pvarname, exposure = rows$evarname, stage = "tables", message = "could not load tables"); return(out) }
  mt <- m_table$merged_tab
  need <- unique(c(criteria_variables(opts$criteria), unlist(lapply(strata, function(s) criteria_variables(s$criteria))), opts$extra_covariates))
  if (length(setdiff(need, colnames(mt)))) {
    att <- attach_variables(con, mt, unit, setdiff(need, colnames(mt)))
    if (is.null(att$tab)) { out$errors <- tibble(unit = unit, phenotype = rows$pvarname, exposure = rows$evarname, stage = "criteria", message = att$error); return(out) }
    mt <- att$tab
  }
  mt <- apply_criteria(mt, opts$criteria)
  member <- vapply(strata, function(s) { k <- eval(parse(text = s$criteria)[[1]], envir = mt, enclos = baseenv()); k[is.na(k)] <- FALSE; k }, logical(nrow(mt)))
  if (is.null(dim(member))) member <- matrix(member, nrow = nrow(mt))
  one <- rowSums(member) == 1
  if (any(rowSums(member) > 1)) studio_log(sprintf("unit %s: %d participants match more than one stratum and are dropped", unit, sum(rowSums(member) > 1)))
  mt <- mt[one, , drop = FALSE]
  stratum <- vapply(strata, `[[`, "", "label")[max.col(member[one, , drop = FALSE])]
  for (ii in seq_len(nrow(rows))) {
    rw <- rows[ii, ]
    key <- paste(rw$pvarname, rw$evarname, sep = "|")
    ty <- tryCatch(e_type_for_table(con, rw$evarname, e_table)$vartype, error = function(e) "continuous")
    if (ty == "categorical") { out$errors <- dplyr::bind_rows(out$errors, tibble(unit = unit, phenotype = rw$pvarname, exposure = rw$evarname, stage = "interaction", message = "categorical exposure: between-stratum test not available")); next }
    x <- as.numeric(mt[[rw$evarname]])
    if (ty == "continuous") x <- log10_xform_variable(x)
    all_adj <- nhanespewas::adjustment_scenario_for_variable(rw$evarname, rw$pvarname)
    covs <- intersect(setdiff(unique(c(all_adj$variables, opts$extra_covariates)), NA), colnames(mt))
    d <- tibble(y = as.numeric(mt[[rw$pvarname]]), x = x, stratum = stratum, unit = unit,
                psu = mt$SDMVPSU, design_strata = paste(unit, mt$SDMVSTRA), wt = mt$wt)
    if (death) d$.years <- mt$.years
    for (v in covs) d[[v]] <- as.numeric(mt[[v]])
    d <- d[stats::complete.cases(d) & d$wt > 0 & is.finite(d$x), , drop = FALSE]  # atlas sample: complete on all 9 models' covariates
    if (death) d <- d[d$.years >= opts$exclude_first_years, , drop = FALSE]
    if (nrow(d)) out$data[[key]] <- d
  }
  out
}

interaction_fit <- function(d, scenarios, adj_all, extra_covariates, strata_labels, min_variation = 10) {
  k <- length(unique(d$unit))
  d$w <- d$wt / k
  death <- ".years" %in% names(d)   # follow-up time: y is 0/1 and the model is a Cox model
  if (!death) d$y <- as.numeric(scale(d$y))
  d$x <- as.numeric(scale(d$x))
  d$stratum <- factor(d$stratum, levels = strata_labels)
  d <- d[!is.na(d$stratum), , drop = FALSE]
  if (length(unique(d$stratum)) < 2) return(tibble(error = "only one stratum has data"))
  # Sparse-variation screen: an interaction rests on the few people whose exposure
  # differs from the modal value (often non-detects); with a handful in a stratum the
  # test is wildly anti-conservative (e.g. 5 detectable values, p = 1e-12 under the null).
  ux <- unique(d$x); modal <- ux[which.max(tabulate(match(d$x, ux)))]
  nonmodal <- tapply(d$x != modal, d$stratum, sum)
  if (any(nonmodal < min_variation)) return(tibble(error = sprintf("not tested: sparse variation (%s people per stratum with a non-modal exposure value; need %d)",
                                                                   paste(sprintf("%s %d", names(nonmodal), nonmodal), collapse = ", "), min_variation), sparse = TRUE))
  if (death) {
    options(survey.lonely.psu = "adjust")
    deaths <- tapply(d$y, d$stratum, sum)
    if (any(deaths < MIN_EVENTS_CYCLE)) return(tibble(error = sprintf("not tested: sparse deaths (%s; need %d per stratum)", paste(sprintf("%s %d", names(deaths), as.integer(deaths)), collapse = ", "), MIN_EVENTS_CYCLE), sparse = TRUE))
  }
  des <- survey::svydesign(ids = ~psu, strata = ~design_strata, weights = ~w, nest = TRUE, data = d)
  res <- list()
  for (sc in scenarios) {
    vars <- intersect(setdiff(unique(c(adj_all$variables[adj_all$scenario == sc], extra_covariates)), NA), colnames(d))
    # drop covariates that are constant overall or within every stratum (e.g. sex when stratifying by sex)
    vars <- vars[vapply(vars, function(v) length(unique(d[[v]])) > 1 && !all(tapply(d[[v]], d$stratum, function(z) length(unique(z)) == 1)), logical(1))]
    rhs <- c("x * stratum", vars, if (k > 1) if (death) "strata(unit)" else "factor(unit)")
    fml <- stats::as.formula(paste(if (death) "survival::Surv(.years, y) ~" else "y ~", paste(rhs, collapse = " + ")), env = if (death) asNamespace("survival") else environment())
    fit <- tryCatch(if (death) suppressWarnings(survey::svycoxph(fml, design = des)) else survey::svyglm(fml, design = des), error = function(e) e)
    if (inherits(fit, "error")) { res[[sc]] <- tibble(scenario = sc, error = conditionMessage(fit)); next }
    cf <- stats::coef(fit); V <- stats::vcov(fit)
    if (death) dimnames(V) <- list(names(cf), names(cf))
    iterm <- grep("^x:stratum", names(cf), value = TRUE)
    if (!length(iterm) || any(is.na(cf[iterm]))) { res[[sc]] <- tibble(scenario = sc, error = "interaction not estimable"); next }
    df_res <- if (death) survey::degf(des) else fit$df.residual
    if (length(iterm) == 1) {
      est <- cf[[iterm]]; se <- sqrt(V[iterm, iterm]); stat <- est / se
      p <- 2 * stats::pt(abs(stat), df_res, lower.tail = FALSE)
    } else {
      b <- cf[iterm]; W <- solve(V[iterm, iterm])
      stat <- as.numeric(t(b) %*% W %*% b) / length(iterm)
      p <- stats::pf(stat, length(iterm), df_res, lower.tail = FALSE); est <- NA_real_; se <- NA_real_
    }
    slopes <- c(cf[["x"]], cf[["x"]] + cf[iterm])
    slope_se <- c(sqrt(V["x", "x"]), vapply(iterm, function(t) sqrt(V["x", "x"] + V[t, t] + 2 * V["x", t]), numeric(1)))
    res[[sc]] <- tibble(scenario = sc, interaction_estimate = est, interaction_se = se, statistic = stat, df = df_res,
                        p_heterogeneity = p, stratum_slopes = paste(signif(slopes, 4), collapse = ";"),
                        stratum_slope_ses = paste(signif(slope_se, 4), collapse = ";"),
                        stratum_n = paste(as.integer(table(d$stratum)), collapse = ";"),
                        min_nonmodal = as.integer(min(nonmodal)), n = nrow(d), k = k, error = NA_character_)
  }
  dplyr::bind_rows(res)
}

studio_interaction <- function(con_factory, pairs, opts, strata) {
  labels <- vapply(strata, `[[`, "", "label")
  groups <- pairs |> dplyr::group_by(p_table_name, e_table_name, series) |> dplyr::group_split()
  worker <- function(g) { con <- con_factory(); on.exit(DBI::dbDisconnect(con)); interaction_unit_data(con, g, g$p_table_name[1], g$e_table_name[1], g$series[1], opts, strata) }
  outs <- if (opts$cores > 1 && .Platform$OS.type == "unix") parallel::mclapply(groups, worker, mc.cores = opts$cores, mc.preschedule = FALSE) else lapply(groups, worker)
  outs <- outs[!vapply(outs, inherits, logical(1), "try-error")]
  errors <- dplyr::bind_rows(lapply(outs, `[[`, "errors"))
  by_pair <- list()
  for (o in outs) for (key in names(o$data)) by_pair[[key]] <- dplyr::bind_rows(by_pair[[key]], o$data[[key]])
  # a pair's cycles must share covariate columns
  fit_one <- function(key) {
    parts <- strsplit(key, "|", fixed = TRUE)[[1]]
    d <- by_pair[[key]]
    d <- d[, colSums(is.na(d)) == 0, drop = FALSE]
    adj_all <- nhanespewas::adjustment_scenario_for_variable(parts[2], parts[1])
    r <- tryCatch(interaction_fit(d, opts$scenarios, adj_all, opts$extra_covariates, labels, opts$min_variation), error = function(e) tibble(error = conditionMessage(e)))
    r$phenotype <- parts[1]; r$exposure <- parts[2]
    r
  }
  het <- dplyr::bind_rows(if (opts$cores > 1 && .Platform$OS.type == "unix") parallel::mclapply(names(by_pair), fit_one, mc.cores = opts$cores) else lapply(names(by_pair), fit_one))
  if (!nrow(het)) return(list(het = tibble(), errors = errors, by_pair = by_pair))
  for (col in c("scenario", "error")) if (!col %in% colnames(het)) het[[col]] <- NA_character_
  if (!"p_heterogeneity" %in% colnames(het)) het$p_heterogeneity <- NA_real_
  het <- het |> dplyr::mutate(model_number = match(scenario, ATLAS_SCENARIOS), term = "expo", strata = paste(labels, collapse = ";"), method = "interaction") |>
    dplyr::group_by(model_number) |>
    dplyr::mutate(p_heterogeneity_fdr = ifelse(is.na(p_heterogeneity), NA_real_, stats::p.adjust(p_heterogeneity, "BH"))) |>
    dplyr::ungroup() |> dplyr::arrange(p_heterogeneity)
  list(het = het, errors = errors, by_pair = by_pair)
}

# Null calibration: shuffle stratum labels within each cycle (keeping each
# cycle's stratum sizes), refit the interaction test for every pair, and count
# how many "differences" a scan finds when there are none. Data are loaded once.
interaction_null <- function(by_pair, opts, labels, n_splits, scenario, seed = 1) {
  keys <- names(by_pair)
  one_split <- function(i) {
    set.seed(seed + i)
    ps <- vapply(keys, function(key) {
      d <- by_pair[[key]]
      d <- d[, colSums(is.na(d)) == 0, drop = FALSE]
      d$stratum <- stats::ave(d$stratum, d$unit, FUN = function(z) z[sample.int(length(z))])
      parts <- strsplit(key, "|", fixed = TRUE)[[1]]
      adj_all <- nhanespewas::adjustment_scenario_for_variable(parts[2], parts[1])
      r <- tryCatch(interaction_fit(d, scenario, adj_all, opts$extra_covariates, labels, opts$min_variation), error = function(e) tibble(p_heterogeneity = NA_real_))
      if ("p_heterogeneity" %in% colnames(r)) r$p_heterogeneity[1] else NA_real_
    }, numeric(1))
    ok <- !is.na(ps)
    tibble(split = i, n_tested = sum(ok), n_p05 = sum(ps[ok] < 0.05), n_fdr05 = sum(stats::p.adjust(ps[ok], "BH") < 0.05))
  }
  dplyr::bind_rows(if (opts$cores > 1 && .Platform$OS.type == "unix") parallel::mclapply(seq_len(n_splits), one_split, mc.cores = opts$cores, mc.preschedule = FALSE) else lapply(seq_len(n_splits), one_split))
}

# replication: split an earlier step's per-unit estimates into discovery and
# replication units (e.g. 1999-2006 vs 2007-2018) and meta-analyse each.
studio_replication <- function(params, out_dir, source_dir, nhanes_db) {
  pu <- tibble::as_tibble(utils::read.csv(file.path(source_dir, "output", "per_unit.csv"), stringsAsFactors = FALSE))
  disc <- pu |> dplyr::filter(unit %in% unlist(params$discovery))
  repl <- pu |> dplyr::filter(unit %in% unlist(params$replication))
  if (nrow(disc) == 0 || nrow(repl) == 0) stop("discovery or replication units have no estimates")
  # Mortality estimates pool cycles in one Cox model, so each half is fitted again from the data.
  src <- jsonlite::read_json(file.path(source_dir, "params.json"), simplifyVector = FALSE)
  death <- is_mortality(pu$phenotype)
  refit <- function(units) {
    if (!any(death)) return(tibble())
    opts <- default_opts(src); if (length(params$cores)) opts$cores <- params$cores
    con_factory <- function() DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO)
    con <- con_factory(); on.exit(DBI::dbDisconnect(con))
    mortality_scan(con_factory, mortality_pairs(con, unique(pu$phenotype[death]), unique(pu$exposure[death]), units, opts$min_n), opts)$meta
  }
  if (any(death)) load_nhanespewas()
  halves <- function(d) dplyr::bind_rows(meta_analyze(d[!is_mortality(d$phenotype), , drop = FALSE]), refit(unique(d$unit))) |> add_multiple_testing()
  md <- halves(disc)
  mr <- halves(repl)
  if (!nrow(md) || !nrow(mr)) stop("no estimates in the discovery or the replication cycles", if (any(death)) sprintf(" (a mortality estimate needs %d deaths in each half)", as.integer(default_opts(src)$min_events)))
  fdr <- if (is.null(params$fdr)) 0.05 else params$fdr
  alpha <- if (is.null(params$replication_alpha)) 0.05 else params$replication_alpha
  keys <- c("phenotype", "exposure", "term", "model_number", "scenario")
  j <- md |> dplyr::rename_with(~ paste0(.x, "_discovery"), -dplyr::all_of(keys)) |>
    dplyr::left_join(mr |> dplyr::rename_with(~ paste0(.x, "_replication"), -dplyr::all_of(keys)), by = keys) |>
    dplyr::mutate(
      discovered = p_fdr_discovery < fdr,
      replicated = discovered & !is.na(p_value_replication) & p_value_replication < alpha &
        sign(estimate_discovery) == sign(estimate_replication)
    ) |> dplyr::arrange(model_number, p_value_discovery)
  con <- DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  write_table(annotate(con, j), out_dir, "replication")
  # meta.json for downstream tools = discovery+replication pooled view of replicated hits
  write_table(annotate(con, md), out_dir, "meta")
  write_run_info(out_dir, params, list(source_step = basename(source_dir)))
  invisible(j)
}

# ---------------------------------------------------------------------------
# Evidence: triangulate hits against the literature layer of the Exposome
# Evidence Atlas (evidence.exposomeatlas.com; FAIR export, CC BY 4.0) as
# built by exposomeql's scripts/exposomeatlas-etl.ts into parquet files.
# ---------------------------------------------------------------------------
# NHANES codes map to atlas entities as ATX-<code> (exposures) and ATO-<code>
# (phenotypes); literature entities (EAX-/EAO-) are reached through the
# ontology CURIE they share, or through r/evidence_entity_map.csv.

evidence_query <- function(sql, out_csv) {
  if (requireNamespace("duckdb", quietly = TRUE)) {
    con <- DBI::dbConnect(duckdb::duckdb())
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    return(tibble::as_tibble(DBI::dbGetQuery(con, sql)))
  }
  sql_file <- tempfile(fileext = ".sql")
  writeLines(sprintf("COPY (%s) TO '%s' (HEADER, DELIMITER ',');", sql, out_csv), sql_file)
  cli <- Sys.getenv("EXWAS_STUDIO_DUCKDB", Sys.which("duckdb"))
  home_cli <- path.expand("~/.duckdb/cli/latest/duckdb")
  if (!nzchar(cli) && file.exists(home_cli)) cli <- home_cli
  if (nzchar(cli)) {
    status <- system2(cli, c(":memory:", "-f", sql_file), stdout = TRUE, stderr = TRUE)
  } else {
    py <- Sys.getenv("PYTHON_PATH", "python3")
    status <- system2(py, c("-c", shQuote(sprintf("import duckdb; duckdb.connect().execute(open(%s).read())", deparse(sql_file)))), stdout = TRUE, stderr = TRUE)
  }
  if (!file.exists(out_csv)) stop("evidence query failed (need the R duckdb package, the duckdb CLI, or python3 with duckdb): ", paste(status, collapse = " "))
  tibble::as_tibble(utils::read.csv(out_csv, stringsAsFactors = FALSE))
}

replication_label <- function(n_cohorts, n_papers, agreement) {
  dplyr::case_when(
    n_cohorts < 1 ~ "no identifiable cohort",
    n_cohorts < 2 ~ "single cohort",
    n_papers < 2 ~ "single study",
    agreement >= 0.8 ~ "strong",
    agreement >= 0.6 ~ "partial",
    TRUE ~ "mixed")
}

summarise_evidence <- function(rec) {
  rec |> dplyr::group_by(pair_id) |> dplyr::summarise(
    n_records = dplyr::n(),
    n_papers = dplyr::n_distinct(paper_id),
    n_cohorts = dplyr::n_distinct(cohort[cohort_kind == "cohort" & !is.na(cohort)]),
    n_positive = sum(direction == "positive", na.rm = TRUE),
    n_negative = sum(direction == "negative", na.rm = TRUE),
    n_null = sum(!direction %in% c("positive", "negative")),
    n_passed_fdr = sum(as.logical(passed_fdr), na.rm = TRUE),
    metrics = paste(sort(unique(metric)), collapse = ";"),
    .groups = "drop") |>
    dplyr::mutate(
      dominant = dplyr::case_when(n_positive >= n_negative & n_positive >= n_null ~ "positive",
                                  n_negative >= n_null ~ "negative", TRUE ~ "null"),
      agreement = pmax(n_positive, n_negative, n_null) / n_records,
      label = replication_label(n_cohorts, n_papers, agreement))
}

studio_evidence <- function(params, out_dir, source_dir, nhanes_db) {
  pq <- Sys.getenv("EXWAS_STUDIO_EVIDENCE_DIR")
  ent_file <- file.path(pq, "atlas_entities.parquet"); ass_file <- file.path(pq, "atlas_associations.parquet")
  have_atlas <- file.exists(ass_file)
  have_ctd <- !isFALSE(params$ctd) && nzchar(ctd_dir()) && file.exists(file.path(ctd_dir(), "ctd_chem_disease.parquet"))
  if (!have_atlas && !have_ctd) stop("Evidence atlas parquet not found in ", pq, ". Build it with exposomeql's `npm run atlas-etl` or set EXWAS_STUDIO_EVIDENCE_DIR; CTD alone would also do (EXWAS_STUDIO_CTD_DIR).")
  if (!have_atlas) studio_log("no evidence atlas in ", pq, ": looking the hits up in CTD only")
  meta <- tibble::as_tibble(jsonlite::read_json(file.path(source_dir, "output", "meta.json"), simplifyVector = TRUE))
  model <- if (is.null(params$model)) 6 else params$model
  thr <- if (is.null(params$filter)) "fdr" else params$filter
  hits <- meta |> dplyr::filter(model_number == model)
  hits <- switch(thr, fdr = dplyr::filter(hits, p_fdr < 0.05), bonferroni = dplyr::filter(hits, p_bonferroni < 0.05),
                 nominal = dplyr::filter(hits, p_value < 0.05), hits)
  if (length(params$targets)) hits <- hits |> dplyr::filter((if (params$anchor_type == "phenotype") exposure else phenotype) %in% unlist(params$targets))
  hits <- hits |> dplyr::arrange(p_value) |> dplyr::distinct(phenotype, exposure, .keep_all = TRUE) |> utils::head(if (is.null(params$max_targets)) 100 else params$max_targets)
  if (nrow(hits) == 0) stop("no associations from the source step pass the filter (", thr, ", model ", model, ")")

  pairs <- hits |> dplyr::transmute(pair_id = dplyr::row_number(), ex_code = exposure, ph_code = phenotype)
  if (have_atlas) {
  pairs_csv <- file.path(out_dir, "pairs.csv"); utils::write.csv(pairs, pairs_csv, row.names = FALSE)
  map_csv <- file.path(getOption("exwas_studio.engine_dir", "."), "evidence_entity_map.csv")
  if (!file.exists(map_csv)) { map_csv <- file.path(out_dir, "entity_map.csv"); utils::write.csv(tibble(nhanes_code = "", entity_id = "", relation = ""), map_csv, row.names = FALSE) }
  # Older maps have no relation column: every row is then an exact ("same") match.
  map_tab <- utils::read.csv(map_csv, stringsAsFactors = FALSE, colClasses = "character")
  if (!"relation" %in% names(map_tab)) map_tab$relation <- "same"
  map_tab$relation[is.na(map_tab$relation) | map_tab$relation == ""] <- "same"
  use_related <- !isFALSE(params$related_outcomes)
  if (!use_related) map_tab <- map_tab[map_tab$relation == "same", , drop = FALSE]
  map_used <- file.path(out_dir, "entity_map_used.csv"); utils::write.csv(map_tab, map_used, row.names = FALSE)
  q <- function(x) gsub("'", "''", normalizePath(x, mustWork = FALSE))
  ctes <- sprintf("
    WITH pairs AS (SELECT * FROM read_csv_auto('%1$s', all_varchar = true)),
         emap AS (SELECT * FROM read_csv_auto('%2$s', all_varchar = true)),
         ent AS (SELECT entity_id, ontology_curie FROM read_parquet('%3$s')),
         exids AS (
           SELECT p.pair_id, e.entity_id, e.ontology_curie AS curie, 'same' AS relation FROM pairs p JOIN ent e ON e.entity_id = 'ATX-' || p.ex_code
           UNION SELECT p.pair_id, m.entity_id, e.ontology_curie, m.relation FROM pairs p JOIN emap m ON m.nhanes_code = p.ex_code LEFT JOIN ent e ON e.entity_id = m.entity_id),
         phids AS (
           SELECT p.pair_id, e.entity_id, e.ontology_curie AS curie, 'same' AS relation FROM pairs p JOIN ent e ON e.entity_id = 'ATO-' || p.ph_code
           UNION SELECT p.pair_id, m.entity_id, e.ontology_curie, m.relation FROM pairs p JOIN emap m ON m.nhanes_code = p.ph_code LEFT JOIN ent e ON e.entity_id = m.entity_id),
         a AS (SELECT * FROM read_parquet('%4$s') WHERE evidence_source = 'literature')", q(pairs_csv), q(map_used), q(ent_file), q(ass_file))
  ex_match <- "(a.exposure_id = x.entity_id OR (x.curie IS NOT NULL AND a.exposure_curie = x.curie))"
  ph_match <- "(a.phenotype_id = y.entity_id OR (y.curie IS NOT NULL AND a.phenotype_curie = y.curie))"
  sql <- paste0(ctes, sprintf("
    SELECT CAST(x.pair_id AS INTEGER) AS pair_id, a.assoc_id, a.exposure_id, a.exposure, a.phenotype_id, a.phenotype,
           a.metric, a.estimate, a.ci_lower, a.ci_upper, a.direction, a.passed_fdr, a.paper_id, a.citation, a.doi, a.year,
           a.cohort, a.cohort_kind, a.nhanes_based,
           CASE WHEN bool_and(x.relation <> 'same' OR y.relation <> 'same') THEN 'related' ELSE 'same' END AS match_type
    FROM a
    JOIN exids x ON %s
    JOIN phids y ON y.pair_id = x.pair_id AND %s
    GROUP BY ALL ORDER BY pair_id, year", ex_match, ph_match))
  # Coverage: can the atlas answer this question at all? A pair is only "no studies"
  # when both its exposure and its phenotype are present in the literature layer.
  cov_sql <- paste0(ctes, sprintf("
    SELECT CAST(p.pair_id AS INTEGER) AS pair_id,
      EXISTS (SELECT 1 FROM exids x WHERE x.pair_id = p.pair_id) AS exposure_mapped,
      EXISTS (SELECT 1 FROM phids y WHERE y.pair_id = p.pair_id) AS phenotype_mapped,
      EXISTS (SELECT 1 FROM exids x JOIN a ON %s WHERE x.pair_id = p.pair_id) AS exposure_in_literature,
      EXISTS (SELECT 1 FROM phids y JOIN a ON %s WHERE y.pair_id = p.pair_id AND y.relation = 'same') AS phenotype_in_literature,
      EXISTS (SELECT 1 FROM phids y JOIN a ON %s WHERE y.pair_id = p.pair_id AND y.relation <> 'same') AS related_phenotype_in_literature
    FROM pairs p ORDER BY pair_id", ex_match, ph_match, ph_match))
  writeLines(c(sql, ";", cov_sql, ";"), file.path(out_dir, "evidence_query.sql"))
  rec <- evidence_query(sql, file.path(out_dir, "records_raw.csv"))
  cov <- evidence_query(cov_sql, file.path(out_dir, "coverage_raw.csv"))
  for (v in setdiff(names(cov), "pair_id")) cov[[v]] <- as.logical(cov[[v]])
  cov$pair_id <- as.integer(cov$pair_id)
  if (nrow(rec)) {
    rec$nhanes_based <- as.logical(rec$nhanes_based)
    rec$pair_id <- as.integer(rec$pair_id)
  } else {
    rec <- tibble::tibble(pair_id = integer(), paper_id = character(), cohort = character(), cohort_kind = character(),
                          direction = character(), passed_fdr = logical(), metric = character(), nhanes_based = logical(), match_type = character(),
                          phenotype = character())
  }
  same <- rec |> dplyr::filter(match_type == "same")
  related <- rec |> dplyr::filter(match_type == "related")

  all_ev <- summarise_evidence(same)
  ext_ev <- summarise_evidence(same |> dplyr::filter(!nhanes_based))
  names(ext_ev)[-1] <- paste0("external_", names(ext_ev)[-1])
  rel_ev <- related |> dplyr::group_by(pair_id) |> dplyr::summarise(
    n_related_records = dplyr::n(), n_related_papers = dplyr::n_distinct(paper_id),
    n_related_external_papers = dplyr::n_distinct(paper_id[!nhanes_based]),
    related_phenotypes = paste(sort(unique(phenotype)), collapse = ";"), .groups = "drop")
  out <- hits |>
    dplyr::mutate(pair_id = dplyr::row_number(), nhanes_direction = ifelse(estimate > 0, "positive", "negative")) |>
    dplyr::left_join(cov, by = "pair_id") |>
    dplyr::left_join(all_ev, by = "pair_id") |> dplyr::left_join(ext_ev, by = "pair_id") |> dplyr::left_join(rel_ev, by = "pair_id") |>
    dplyr::mutate(
      n_records = dplyr::coalesce(n_records, 0L),
      n_related_records = dplyr::coalesce(n_related_records, 0L),
      coverage = dplyr::case_when(
        n_records > 0 ~ "studies found",
        !exposure_mapped & !phenotype_mapped ~ "neither variable mapped to the atlas",
        !exposure_mapped ~ "exposure not mapped to the atlas",
        !phenotype_mapped ~ "phenotype not mapped to the atlas",
        !exposure_in_literature & !phenotype_in_literature ~ "neither variable studied in the atlas literature",
        !exposure_in_literature ~ "exposure not studied in the atlas literature",
        !phenotype_in_literature & n_related_records > 0 ~ "only related outcomes in the atlas literature",
        !phenotype_in_literature & related_phenotype_in_literature ~ "only related outcomes in the atlas literature",
        !phenotype_in_literature ~ "phenotype not studied in the atlas literature",
        TRUE ~ "no studies of this pair"),
      # Only "no studies of this pair" is an informative absence; the rest say the atlas cannot answer.
      atlas_can_answer = coverage %in% c("studies found", "no studies of this pair"),
      external_label = dplyr::coalesce(external_label, ifelse(atlas_can_answer, "no literature", "not covered")),
      label = dplyr::coalesce(label, ifelse(atlas_can_answer, "no literature", "not covered")),
      externally_supported = !is.na(external_dominant) & external_dominant == nhanes_direction & external_label %in% c("strong", "partial"),
      externally_contradicted = !is.na(external_dominant) & external_dominant != nhanes_direction & external_dominant != "null" & external_label %in% c("strong", "partial"))
  } else {
    rec <- tibble::tibble(pair_id = integer(), paper_id = character(), cohort = character(), cohort_kind = character(),
                          direction = character(), passed_fdr = logical(), metric = character(), nhanes_based = logical(),
                          match_type = character(), phenotype = character())
    out <- hits |> dplyr::mutate(pair_id = dplyr::row_number(), nhanes_direction = ifelse(estimate > 0, "positive", "negative"),
                                 n_records = 0L, n_related_records = 0L, coverage = "no evidence atlas on this machine",
                                 atlas_can_answer = FALSE, label = "not covered", external_label = "not covered",
                                 externally_supported = FALSE, externally_contradicted = FALSE)
  }
  write_table(out, out_dir, "evidence")
  write_table(rec, out_dir, "evidence_records")
  ctd <- if (isFALSE(params$ctd)) NULL else tryCatch(studio_ctd(pairs, out_dir),
                                                     error = function(e) { studio_log("CTD lookup failed: ", conditionMessage(e)); list(error = conditionMessage(e)) })
  write_table(hits, out_dir, "meta")
  coverage_counts <- as.list(table(factor(out$coverage)))
  write_run_info(out_dir, params, list(source_step = basename(source_dir), evidence_dir = basename(pq),
                                       n_targets = nrow(hits), n_with_literature = sum(out$n_records > 0),
                                       n_atlas_can_answer = sum(out$atlas_can_answer), n_with_related = sum(out$n_related_records > 0),
                                       coverage = coverage_counts, related_outcomes = use_related, ctd = ctd))
  invisible(out)
}

# ---------------------------------------------------------------------------
# Exposure ranges for a demographic profile ("people like me")
# ---------------------------------------------------------------------------
# For each continuous exposure, survey-weighted quantile regression of the
# log10 exposure on the profile's characteristics, fitted in the most recent
# cycles that measured it, predicted at the profile. Characteristics the
# profile leaves out are not conditioned on (the range is averaged over them).

RIDRETH1_CODES <- c(mexican_american = 1, other_hispanic = 2, non_hispanic_white = 3, non_hispanic_black = 4, other = 5)
RANGE_TAUS <- c(0.05, 0.25, 0.5, 0.75, 0.95)

profile_spec <- function(pr) {
  if (is.null(pr$age) || is.null(pr$sex)) stop("a profile needs at least age and sex")
  sex <- if (is.numeric(pr$sex)) as.integer(pr$sex) else c(male = 1L, female = 2L)[[tolower(pr$sex)]]
  eth <- if (is.null(pr$ethnicity) || identical(pr$ethnicity, "")) NA_integer_ else {
    if (is.numeric(pr$ethnicity)) as.integer(pr$ethnicity) else unname(RIDRETH1_CODES[tolower(pr$ethnicity)])
  }
  if (!is.null(pr$ethnicity) && is.na(eth) && !identical(pr$ethnicity, "")) stop("unknown ethnicity: ", pr$ethnicity, " (use one of ", paste(names(RIDRETH1_CODES), collapse = ", "), ")")
  list(age = as.numeric(pr$age), sex = sex, ethnicity = eth, pir = if (is.null(pr$pir)) NA_real_ else as.numeric(pr$pir))
}

# RIDRETH1 codes, from RIDRETH1 itself or from the atlas's ethnicity indicators.
range_ethnicity <- function(mt) {
  if ("RIDRETH1" %in% colnames(mt)) return(as.numeric(mt$RIDRETH1))
  ind <- c(ETHNICITY_MEXICAN = 1, ETHNICITY_OTHERHISPANIC = 2, ETHNICITY_NONHISPANICWHITE = 3, ETHNICITY_NONHISPANICBLACK = 4, ETHNICITY_OTHER = 5)
  have <- intersect(names(ind), colnames(mt))
  if (!length(have)) return(rep(NA_real_, nrow(mt)))
  out <- rep(NA_real_, nrow(mt))
  for (k in have) out[which(mt[[k]] == 1)] <- ind[[k]]
  out
}

range_tables <- function(con, targets = NULL, recent = 2, min_n = 500, series = NULL) {
  ss <- utils::read.csv(sample_size_file(), stringsAsFactors = FALSE)
  e <- ss |> dplyr::group_by(evarname, e_table_name) |> dplyr::summarise(n = max(n), .groups = "drop")
  if (length(targets)) e <- e |> dplyr::filter(evarname %in% targets)
  e <- e |> dplyr::filter(n >= min_n, !grepl("^P_", e_table_name)) |>
    dplyr::left_join(table_series(con), by = c("e_table_name" = "Data.File.Name")) |> dplyr::filter(!is.na(series))
  if (length(series)) e <- e[e$series %in% series, , drop = FALSE]
  e |> dplyr::group_by(evarname, series) |> dplyr::slice_max(n, n = 1, with_ties = FALSE) |> dplyr::ungroup() |>
    dplyr::group_by(evarname) |> dplyr::filter(series %in% utils::tail(sort(unique(series)), recent)) |> dplyr::ungroup()
}

range_load_table <- function(con, e_table, unit, evars, criteria) {
  tab <- tryCatch(nhanespewas::get_expo_pheno_tables(con, e_table, e_table) |> nhanespewas::figure_out_weight(), error = function(e) NULL)
  if (is.null(tab)) return(list(data = list(), errors = tibble(exposure = evars, unit = unit, message = "could not load table")))
  mt <- tab$merged_tab
  need <- criteria_variables(criteria)
  if (length(setdiff(need, colnames(mt)))) {
    att <- attach_variables(con, mt, unit, setdiff(need, colnames(mt)))
    if (is.null(att$tab)) return(list(data = list(), errors = tibble(exposure = evars, unit = unit, message = att$error)))
    mt <- att$tab
  }
  mt <- apply_criteria(mt, criteria)
  eth <- range_ethnicity(mt)
  out <- list(); errs <- tibble()
  for (v in evars) {
    if (!v %in% colnames(mt)) { errs <- dplyr::bind_rows(errs, tibble(exposure = v, unit = unit, message = "not in table")); next }
    ty <- tryCatch(e_type_for_table(con, v, e_table)$vartype, error = function(e) "continuous")
    if (!ty %in% c("continuous")) { errs <- dplyr::bind_rows(errs, tibble(exposure = v, unit = unit, message = paste("not continuous:", ty))); next }
    d <- tibble(x = as.numeric(mt[[v]]), age = mt$RIDAGEYR, sex = mt$RIAGENDR,
                eth = eth,
                pir = if ("INDFMPIR" %in% colnames(mt)) mt$INDFMPIR else NA_real_, wt = mt$wt, unit = unit)
    d <- d[!is.na(d$x) & !is.na(d$wt) & d$wt > 0 & d$x >= 0, , drop = FALSE]
    if (nrow(d) == 0) next
    d$pct_min <- mean(d$x == min(d$x))
    d$lx <- log10_xform_variable(d$x)   # zeros -> sqrt(min positive), as in the scans
    out[[v]] <- d
  }
  list(data = out, errors = errs)
}

range_fit <- function(d, prof, taus = RANGE_TAUS, min_fit_n = 100, newest_year = NA) {
  adult <- prof$age >= 18
  d <- d[if (adult) d$age >= 18 else d$age < 18, , drop = FALSE]
  terms <- c("age", "I(age^2)", "factor(sex)")
  if (!is.na(prof$ethnicity)) terms <- c(terms, "factor(eth)")
  if (!is.na(prof$pir)) terms <- c(terms, "pir")
  vars <- c("lx", "age", "sex", "wt", if (!is.na(prof$ethnicity)) "eth", if (!is.na(prof$pir)) "pir")
  d <- d[stats::complete.cases(d[, vars]), , drop = FALSE]
  n_cycles <- length(unique(d$unit))
  d$w <- d$wt / n_cycles
  similar <- abs(d$age - prof$age) <= 5 & d$sex == prof$sex & (is.na(prof$ethnicity) | d$eth == prof$ethnicity)
  units <- sort(unique(d$unit))
  last_year <- if (length(units)) max(SERIES_YEARS[units]) + 1 else NA
  base <- list(n = nrow(d), n_similar = sum(similar), cycles = paste(units, collapse = ""),
               years = if (length(units)) sprintf("%d-%d", min(SERIES_YEARS[units]), last_year) else NA_character_,
               # older than three cycles before the newest data in the database
               historical = isTRUE(max(SERIES_YEARS[units]) < newest_year - 6),
               pct_at_min = round(mean(d$lx == min(d$lx)), 3))
  if (nrow(d) < min_fit_n || base$n_similar < 10) return(c(base, list(error = sprintf("too few participants (n = %d, %d like the profile)", nrow(d), base$n_similar))))
  if (!is.na(prof$ethnicity) && !prof$ethnicity %in% d$eth) return(c(base, list(error = "no participants of this ethnicity")))
  if (!prof$sex %in% d$sex) return(c(base, list(error = "no participants of this sex in the reference population")))
  # A characteristic with one level in the reference population (e.g. sex among pregnant women) is not modelled.
  if (length(unique(d$sex)) < 2) terms <- setdiff(terms, "factor(sex)")
  if (!is.na(prof$ethnicity) && length(unique(d$eth)) < 2) terms <- setdiff(terms, "factor(eth)")
  fml <- stats::as.formula(paste("lx ~", paste(terms, collapse = " + ")))
  fit <- tryCatch(suppressWarnings(quantreg::rq(fml, tau = taus, data = d, weights = d$w, method = "br")), error = function(e) e)
  if (inherits(fit, "error")) return(c(base, list(error = conditionMessage(fit))))
  nd <- data.frame(age = prof$age, sex = prof$sex, eth = if (is.na(prof$ethnicity)) 0 else prof$ethnicity, pir = prof$pir)
  pred <- sort(as.numeric(stats::predict(fit, newdata = nd)))  # sorted: no quantile crossing
  wq <- function(x, w, p) { o <- order(x); cw <- cumsum(w[o]) / sum(w); x[o][which(cw >= p)[1]] }
  pop50 <- wq(d$lx, d$w, 0.5)
  sim50 <- if (base$n_similar >= 30) wq(d$lx[similar], d$w[similar], 0.5) else NA_real_
  c(base, stats::setNames(as.list(10^pred), sprintf("p%02d", round(taus * 100))),
    list(population_p50 = 10^pop50, similar_p50 = if (is.na(sim50)) NA_real_ else 10^sim50,
         log2_ratio = (pred[which.min(abs(taus - 0.5))] - pop50) * log2(10), error = NA_character_))
}

range_atlas_links <- function(atlas_db, nhanes_db, exposures, model = 6, top = 3) {
  if (!nzchar(atlas_db) || !file.exists(atlas_db) || !length(exposures)) return(tibble(exposure = character()))
  acon <- DBI::dbConnect(RSQLite::SQLite(), atlas_db, flags = RSQLite::SQLITE_RO); on.exit(DBI::dbDisconnect(acon), add = TRUE)
  q <- sprintf("SELECT * FROM adjusted_meta_uwls WHERE model_number = %d AND evarname IN (%s)",
               as.integer(model), paste(sprintf("'%s'", gsub("'", "", exposures)), collapse = ","))
  a <- tryCatch(tibble::as_tibble(DBI::dbGetQuery(acon, q)), error = function(e) tibble())
  if (nrow(a)) {
    term_col <- intersect(c("term", "expo_name"), colnames(a))[1]
    a <- a |> dplyr::filter(grepl("^expo", .data[[term_col]])) |>
      dplyr::transmute(evarname, pvarname, estimate_uwls = estimate.uwls, p_value = p.value.uwls)
  }
  if (!nrow(a)) return(tibble(exposure = character()))
  ncon <- DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO); on.exit(DBI::dbDisconnect(ncon), add = TRUE)
  desc <- describe_variables(ncon, unique(a$pvarname))
  a |> dplyr::group_by(evarname) |> dplyr::mutate(q = stats::p.adjust(p_value, "BH")) |>
    dplyr::filter(q < 0.05) |> dplyr::arrange(p_value, .by_group = TRUE) |>
    dplyr::summarise(atlas_n_phenotypes_fdr = dplyr::n(),
                     atlas_top_phenotypes = paste(utils::head(sprintf("%s (%s)", pvarname, ifelse(estimate_uwls > 0, "+", "-")), top), collapse = "; "),
                     .groups = "drop") |>
    dplyr::rename(exposure = evarname) |>
    dplyr::mutate(atlas_top_descriptions = vapply(strsplit(atlas_top_phenotypes, "; "), function(x) {
      codes <- sub(" .*", "", x); paste(dplyr::coalesce(desc$description[match(codes, desc$variable)], codes), collapse = "; ")
    }, ""))
}

studio_ranges <- function(params, out_dir, nhanes_db, atlas_db) {
  load_nhanespewas()
  if (!requireNamespace("quantreg", quietly = TRUE)) stop("the ranges step needs the R package quantreg (install.packages('quantreg'))")
  prof <- profile_spec(params$profile)
  opts <- default_opts(params)
  recent <- if (is.null(params$recent_cycles)) 2 else as.integer(params$recent_cycles)
  targets <- if (length(params$targets)) unlist(params$targets) else NULL
  series <- if (length(params$series)) unlist(params$series) else NULL
  con_factory <- function() DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO)
  con <- con_factory(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  tabs <- range_tables(con, targets, recent, opts$min_n, series)
  if (nrow(tabs) == 0) stop("no exposures with at least ", opts$min_n, " participants in the requested cycles")
  newest_year <- max(SERIES_YEARS[unique(tabs$series)])
  groups <- split(tabs, tabs$e_table_name)
  studio_log(sprintf("ranges: %d exposures in %d tables", length(unique(tabs$evarname)), length(groups)))
  loaded <- parallel::mclapply(groups, function(g) {
    c2 <- con_factory(); on.exit(DBI::dbDisconnect(c2))
    range_load_table(c2, g$e_table_name[1], g$series[1], unique(g$evarname), opts$criteria)
  }, mc.cores = opts$cores)
  data <- list(); errors <- tibble()
  for (l in loaded) {
    if (inherits(l, "try-error")) next
    errors <- dplyr::bind_rows(errors, l$errors)
    for (v in names(l$data)) data[[v]] <- dplyr::bind_rows(data[[v]], l$data[[v]])
  }
  min_fit_n <- if (is.null(params$min_fit_n)) 100 else as.integer(params$min_fit_n)
  fits <- parallel::mclapply(names(data), function(v) c(list(exposure = v), range_fit(data[[v]], prof, min_fit_n = min_fit_n, newest_year = newest_year)), mc.cores = opts$cores)
  ranges <- dplyr::bind_rows(lapply(fits, function(f) tibble::as_tibble(f[!vapply(f, is.null, TRUE)])))
  for (col in c("error", "log2_ratio", "p50")) if (!col %in% colnames(ranges)) ranges[[col]] <- if (col == "error") NA_character_ else NA_real_
  # exposures skipped at load (categorical, ordinal, too sparse) are rows too, so coverage is visible
  skipped <- setdiff(unique(errors$exposure), ranges$exposure)
  if (length(skipped)) ranges <- dplyr::bind_rows(ranges, errors |> dplyr::filter(exposure %in% skipped) |>
    dplyr::group_by(exposure) |> dplyr::summarise(error = dplyr::first(message), .groups = "drop"))
  ranges <- ranges |> dplyr::left_join(describe_variables(con, ranges$exposure), by = c("exposure" = "variable")) |>
    dplyr::mutate(kind = dplyr::case_when(grepl("^DS", exposure) ~ "supplement intake (among people reporting supplements)",
                                          grepl("^DR", exposure) ~ "dietary intake (24-hour recall)",
                                          grepl("^PA", exposure) ~ "physical activity",
                                          TRUE ~ "biomarker or other"))
  links <- range_atlas_links(atlas_db, nhanes_db, ranges$exposure[is.na(ranges$error)], model = if (is.null(params$atlas_model)) 6 else params$atlas_model)
  if (nrow(links)) ranges <- ranges |> dplyr::left_join(links, by = "exposure")
  ranges <- ranges |> dplyr::arrange(!is.na(error), dplyr::desc(abs(log2_ratio)))
  ranges$below_detection <- is.na(ranges$error) & (dplyr::coalesce(ranges$pct_at_min, 0) >= 0.4 | (!is.na(ranges$p05) & !is.na(ranges$p95) & ranges$p05 >= ranges$p50))
  if (!any(is.na(ranges$error))) stop("no exposure could be fitted: ", paste(utils::head(unique(ranges$error), 3), collapse = "; "),
                                      if (nzchar(opts$criteria)) ". With inclusion criteria, try more cycles (recent_cycles) or a lower min_fit_n." else "")
  write_table(ranges, out_dir, "ranges")
  write_table(errors, out_dir, "errors")
  write_run_info(out_dir, params, list(profile = prof, n_exposures = sum(is.na(ranges$error)), n_failed = sum(!is.na(ranges$error)),
                                       taus = RANGE_TAUS, nhanes_db = basename(nhanes_db),
                                       method = "quantreg::rq on log10 exposure, survey weights / number of cycles"))
  invisible(ranges)
}

# Entry point used by every analysis.R
studio_run_step <- function(step_dir) {
  params <- jsonlite::read_json(file.path(step_dir, "params.json"), simplifyVector = FALSE)
  out_dir <- file.path(step_dir, "output")
  options(exwas_studio.engine_dir = normalizePath(file.path(step_dir, "..", "..", "engine"), mustWork = FALSE))
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  nhanes_db <- Sys.getenv("EXWAS_STUDIO_NHANES_DB")
  atlas_db <- Sys.getenv("EXWAS_STUDIO_ATLAS_DB")
  t0 <- Sys.time()
  type <- params$type
  if (type == "atlas_seed") {
    studio_atlas_seed(params, out_dir, atlas_db, nhanes_db)
  } else if (type %in% c("scan", "stratified", "vibration", "dose_response", "sensitivity")) {
    studio_scan(params, out_dir, nhanes_db)
  } else if (type == "evidence") {
    studio_evidence(params, out_dir, file.path(dirname(step_dir), params$source_step), nhanes_db)
  } else if (type == "literature_check") {
    studio_literature_check(params, out_dir, file.path(dirname(step_dir), params$source_step), nhanes_db)
  } else if (type == "ranges") {
    studio_ranges(params, out_dir, nhanes_db, atlas_db)
  } else if (type == "replication") {
    studio_replication(params, out_dir, file.path(dirname(step_dir), params$source_step), nhanes_db)
  } else {
    stop("unknown step type: ", type)
  }
  studio_log(sprintf("step %s (%s) done in %.1f min", basename(step_dir), type, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
