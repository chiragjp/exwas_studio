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

STUDIO_ENGINE_VERSION <- "0.1.0"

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

nhanes_pairs <- function(con, anchor_type, anchor, targets = NULL, series = NULL, min_n = 500) {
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
  tibble::as_tibble(ss)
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
    e_levels <- tryCatch(nhanespewas::check_e_data_type(rw$evarname, con), error = function(e) list(vartype = "continuous", varlevels = NULL))
    adj <- adjustment_for(rw$evarname, rw$pvarname, opts$scenarios, opts$extra_covariates, m_table$merged_tab)
    scen_run <- unique(adj$scenario)
    m_row <- m_table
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
        args <- c(args, list(logxform_e = TRUE, scale_e = TRUE, quantile_expo = NULL, exposure_levels = NULL))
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

write_run_info <- function(out_dir, params, extra = list()) {
  pkgs <- c("nhanespewas", "survey", "dplyr", "DBI", "RSQLite")
  versions <- vapply(pkgs, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), "")
  info <- c(list(
    engine_version = STUDIO_ENGINE_VERSION,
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
    cores = if (is.null(p$cores)) max(1, min(4, parallel::detectCores() - 1)) else p$cores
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

# scan: recompute the ExWAS / PheWAS from individual-level data.
studio_scan <- function(params, out_dir, nhanes_db) {
  load_nhanespewas()
  opts <- default_opts(params)
  con_factory <- function() DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO)
  con <- con_factory(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  targets <- if (length(params$targets)) unlist(params$targets) else NULL
  series <- if (length(params$series)) unlist(params$series) else NULL
  pairs <- nhanes_pairs(con, params$anchor_type, params$anchor, targets, series, opts$min_n)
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
      r <- scan_units(con_factory, pairs, o)
      r$per_unit$stratum <- s$label
      if (nrow(r$errors)) r$errors$stratum <- s$label
      if (nrow(r$samples)) r$samples$stratum <- s$label
      r
    })
    per_unit <- dplyr::bind_rows(purrr::map(all, "per_unit"))
    errors <- dplyr::bind_rows(purrr::map(all, "errors"))
    samples <- dplyr::bind_rows(purrr::map(all, "samples"))
    meta <- meta_analyze(per_unit, by = "stratum") |> add_multiple_testing(by = "stratum")
    het <- studio_stratum_heterogeneity(meta)
    write_table(annotate(con, het), out_dir, "heterogeneity")
  } else {
    r <- scan_units(con_factory, pairs, opts)
    per_unit <- r$per_unit; errors <- r$errors; samples <- r$samples
    meta <- meta_analyze(per_unit) |> add_multiple_testing()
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
      .groups = "drop") |>
    dplyr::mutate(p_heterogeneity = stats::pchisq(q_between, df, lower.tail = FALSE),
                  p_heterogeneity_fdr = stats::p.adjust(p_heterogeneity, "BH")) |>
    dplyr::arrange(p_heterogeneity)
}

# replication: split an earlier step's per-unit estimates into discovery and
# replication units (e.g. 1999-2006 vs 2007-2018) and meta-analyse each.
studio_replication <- function(params, out_dir, source_dir, nhanes_db) {
  pu <- tibble::as_tibble(utils::read.csv(file.path(source_dir, "output", "per_unit.csv"), stringsAsFactors = FALSE))
  disc <- pu |> dplyr::filter(unit %in% unlist(params$discovery))
  repl <- pu |> dplyr::filter(unit %in% unlist(params$replication))
  if (nrow(disc) == 0 || nrow(repl) == 0) stop("discovery or replication units have no estimates")
  md <- meta_analyze(disc) |> add_multiple_testing()
  mr <- meta_analyze(repl) |> add_multiple_testing()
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

# Entry point used by every analysis.R
studio_run_step <- function(step_dir) {
  params <- jsonlite::read_json(file.path(step_dir, "params.json"), simplifyVector = FALSE)
  out_dir <- file.path(step_dir, "output")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  nhanes_db <- Sys.getenv("EXWAS_STUDIO_NHANES_DB")
  atlas_db <- Sys.getenv("EXWAS_STUDIO_ATLAS_DB")
  t0 <- Sys.time()
  type <- params$type
  if (type == "atlas_seed") {
    studio_atlas_seed(params, out_dir, atlas_db, nhanes_db)
  } else if (type %in% c("scan", "stratified", "vibration", "dose_response", "sensitivity")) {
    studio_scan(params, out_dir, nhanes_db)
  } else if (type == "replication") {
    studio_replication(params, out_dir, file.path(dirname(step_dir), params$source_step), nhanes_db)
  } else {
    stop("unknown step type: ", type)
  }
  studio_log(sprintf("step %s (%s) done in %.1f min", basename(step_dir), type, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
