# exwas-studio: mortality as a phenotype
# ---------------------------------------------------------------------------
# NHANES participants linked to the National Death Index (table `mortality` of
# the nhanespewas database: SEQN, eligstat, mortstat, ucod_leading, permth_int,
# permth_exm; adults only, follow-up to the end of 2019).
#
# A death is an event with a follow-up time, so the recipe differs from the one
# for measured phenotypes in studio_engine.R:
#   1. all cycles are pooled into one survey-weighted Cox model per exposure
#      (weights / number of cycles, a separate baseline hazard per cycle). A
#      model per cycle would rest on a handful of deaths in recent cycles;
#   2. the estimate is a log hazard ratio (per SD of the exposure, or versus the
#      lowest level); `effect` = "log_hr" marks these rows;
#   3. cycle-specific Cox estimates are kept for heterogeneity (I2) only, and
#      only for cycles with enough deaths.
# For one cause of death, people who die of something else are censored at death
# (cause-specific hazard).
# Exposures, covariates, criteria and multiple testing are as in the other scans.
# ---------------------------------------------------------------------------

# code -> underlying cause (ucod_leading recode; NULL = any cause) and its name
MORTALITY_CAUSES <- list(
  MORT_ALL        = list(ucod = NULL,    label = "Death from any cause",                                             atlas = "all"),
  MORT_CVD        = list(ucod = c(1, 5), label = "Death from cardiovascular disease (heart disease or stroke)",      atlas = NA),
  MORT_HEART      = list(ucod = 1,       label = "Death from heart disease",                                         atlas = "heart"),
  MORT_STROKE     = list(ucod = 5,       label = "Death from stroke (cerebrovascular disease)",                      atlas = "cerebrovascular"),
  MORT_CANCER     = list(ucod = 2,       label = "Death from cancer",                                                atlas = "cancer"),
  MORT_RESP       = list(ucod = 3,       label = "Death from chronic lower respiratory disease",                     atlas = NA),
  MORT_ACCIDENT   = list(ucod = 4,       label = "Death from accidents (unintentional injuries)",                    atlas = NA),
  MORT_ALZHEIMER  = list(ucod = 6,       label = "Death from Alzheimer's disease",                                   atlas = NA),
  MORT_DIABETES   = list(ucod = 7,       label = "Death from diabetes",                                              atlas = "diabetes_ucod"),
  MORT_FLU        = list(ucod = 8,       label = "Death from influenza or pneumonia",                                atlas = NA),
  MORT_KIDNEY     = list(ucod = 9,       label = "Death from kidney disease", atlas = "kidney"),
  MORT_OTHER      = list(ucod = 10,      label = "Death from all other causes",                                      atlas = NA)
)
MORTALITY_TABLE <- "mortality"
MORTALITY_SERIES <- LETTERS[1:10]   # linked cycles: 1999-2000 (A) to 2017-2018 (J)
MIN_EVENTS_CYCLE <- 20              # deaths needed for a cycle-specific estimate
MIN_EVENTS_LEVEL <- 5               # deaths needed in an exposure level, or a hazard ratio can run off to 0 or infinity

is_mortality <- function(code) code %in% names(MORTALITY_CAUSES)

# Linked adults with follow-up: SEQN, .years, and one 0/1 column per cause.
# Follow-up starts at the examination, where exposures were measured; for people
# who were interviewed but not examined, at the interview.
mortality_frame <- function(con) {
  m <- DBI::dbGetQuery(con, sprintf("SELECT SEQN, eligstat, mortstat, ucod_leading, permth_int, permth_exm FROM %s", MORTALITY_TABLE))
  m[] <- lapply(m, function(x) suppressWarnings(as.numeric(x)))
  m$.years <- dplyr::coalesce(m$permth_exm, m$permth_int) / 12
  m <- m[m$eligstat %in% 1 & !is.na(m$mortstat) & !is.na(m$.years) & m$.years > 0 & !duplicated(m$SEQN), , drop = FALSE]
  for (code in names(MORTALITY_CAUSES)) {
    u <- MORTALITY_CAUSES[[code]]$ucod
    m[[code]] <- as.numeric(m$mortstat == 1 & (if (is.null(u)) TRUE else m$ucod_leading %in% u))
  }
  tibble::as_tibble(m[, c("SEQN", ".years", names(MORTALITY_CAUSES))])
}

# Every (mortality outcome, exposure, cycle table) to analyse, in the shape of nhanes_pairs().
# The sample-size file lists exposures by phenotype pair, so an exposure's tables are
# those in which it was measured in at least min_n people with any phenotype.
mortality_pairs <- function(con, outcomes, exposures = NULL, series = NULL, min_n = 500) {
  outcomes <- outcomes[is_mortality(outcomes)]
  if (!length(outcomes) || !DBI::dbExistsTable(con, MORTALITY_TABLE)) return(tibble())
  ss <- tibble::as_tibble(utils::read.csv(sample_size_file(), stringsAsFactors = FALSE))
  if (length(exposures)) ss <- ss[ss$evarname %in% exposures, , drop = FALSE]
  ss <- ss[ss$n >= min_n & !grepl("^P_", ss$e_table_name), , drop = FALSE]
  if (!nrow(ss)) return(tibble())
  e <- ss |> dplyr::group_by(evarname, e_table_name) |> dplyr::summarise(n = max(n), .groups = "drop") |>
    dplyr::inner_join(table_series(con), by = c("e_table_name" = "Data.File.Name")) |>
    dplyr::filter(series %in% (if (length(!!series)) !!series else MORTALITY_SERIES), series %in% MORTALITY_SERIES) |>
    # one table per cycle, the larger, so nobody is counted twice
    dplyr::group_by(evarname, series) |> dplyr::slice_max(n, n = 1, with_ties = FALSE) |> dplyr::ungroup()
  tidyr::crossing(pvarname = outcomes, e) |> dplyr::mutate(p_table_name = MORTALITY_TABLE)
}

# Demographics + exposure table + follow-up for one cycle, with the survey weight.
mortality_unit <- function(con, e_table) {
  m <- nhanespewas::get_expo_pheno_tables(con, e_table, e_table) |> nhanespewas::figure_out_weight()
  m$merged_tab <- dplyr::inner_join(m$merged_tab, mortality_frame(con), by = "SEQN")
  m
}

weighted_quantile <- function(x, w, p) {
  o <- order(x); cw <- cumsum(w[o]) / sum(w)
  vapply(p, function(q) if (q <= 0) min(x) else if (q >= 1) max(x) else x[o][which(cw >= q)[1]], numeric(1))
}

# The exposure column of the model, from values pooled over cycles.
mortality_exposure <- function(x, w, type, opts) {
  if (type == "categorical") return(factor(x))
  if (type == "continuous" && isTRUE(opts$quantile)) {
    br <- unique(weighted_quantile(x, w, opts$quantile_breaks))
    if (length(br) < 3) stop("too few distinct values for quantiles (mostly one value, e.g. below detection)")
    # the group's number among the requested quantiles, also when low ones collapse into one
    full <- weighted_quantile(x, w, opts$quantile_breaks)
    top <- match(br[-1], full) - 1
    return(factor(paste0("q", top)[findInterval(x, br, left.open = TRUE, all.inside = TRUE)], levels = paste0("q", top)))
  }
  m <- sum(w * x) / sum(w)
  s <- sqrt(sum(w * (x - m)^2) / sum(w))
  if (!is.finite(s) || s == 0) stop("exposure does not vary")
  (x - m) / s
}

# Can this sample support a hazard ratio? NULL if so, else the reason.
# People count by how their value compares with the most common one of their own cycle:
# detection limits differ between cycles, and that difference is not exposure.
mortality_too_sparse <- function(expo, event, unit, min_events) {
  if (sum(event) < min_events) return(sprintf("only %d deaths (< %d)", as.integer(sum(event)), as.integer(min_events)))
  if (is.factor(expo)) {
    if (sum(event[expo == levels(expo)[1]]) < MIN_EVENTS_LEVEL) return(sprintf("fewer than %d deaths in the reference level", MIN_EVENTS_LEVEL))
    return(NULL)
  }
  modal <- function(z) { u <- unique(z); u[which.max(tabulate(match(z, u)))] }
  if (sum(event[expo != stats::ave(expo, unit, FUN = modal)]) < MIN_EVENTS_LEVEL) return(sprintf("fewer than %d deaths among people whose value differs from the most common one", MIN_EVENTS_LEVEL))
  NULL
}

# Survey-weighted Cox models, one per adjustment scenario. d: .years, event, expo,
# unit, psu, design_strata, w and the covariates.
mortality_cox <- function(d, scenarios, adj_all, extra_covariates) {
  options(survey.lonely.psu = "adjust")  # as nhanespewas does
  des <- survey::svydesign(ids = ~psu, strata = ~design_strata, weights = ~w, nest = TRUE, data = d)
  df <- survey::degf(des)
  purrr::map_dfr(scenarios, function(sc) {
    vars <- setdiff(unique(c(adj_all$variables[adj_all$scenario == sc], extra_covariates)), NA)
    vars <- vars[vapply(vars, function(v) length(unique(d[[v]])) > 1, logical(1))]
    rhs <- c("expo", vars, if (length(unique(d$unit)) > 1) "strata(unit)")
    fml <- stats::as.formula(paste("survival::Surv(.years, event) ~", paste(rhs, collapse = " + ")), env = asNamespace("survival"))
    fit <- tryCatch(suppressWarnings(survey::svycoxph(fml, design = des)), error = function(e) e)
    if (inherits(fit, "error")) return(tibble(scenario = sc, error = conditionMessage(fit)))
    b <- stats::coef(fit)
    # The design-based SE is too small when few people carry the exposure (in simulations with 1-2%
    # detected and no effect, p < 0.001 came up 5 to 12 times too often), so it may not fall below the
    # model-based one. For commonly detected exposures the design-based SE is the larger anyway.
    se <- sqrt(pmax(diag(as.matrix(stats::vcov(fit))), diag(as.matrix(fit$inv.info)))); names(se) <- names(b)
    terms <- grep("^expo", names(b), value = TRUE); dropped <- character()
    if (is.factor(d$expo)) {
      deaths <- tapply(d$event, d$expo, sum)
      few <- dplyr::coalesce(deaths[sub("^expo", "", terms)], 0) < MIN_EVENTS_LEVEL
      dropped <- terms[few]; terms <- terms[!few]
    }
    terms <- terms[is.finite(b[terms]) & is.finite(se[terms]) & se[terms] > 0 & abs(b[terms]) < 10]
    if (!length(terms)) return(tibble(scenario = sc, error = "hazard ratio not estimable"))
    tibble(scenario = sc, term = terms, estimate = unname(b[terms]), std.error = unname(se[terms]), statistic = estimate / std.error,
           p.value = 2 * stats::pt(abs(statistic), df, lower.tail = FALSE), n = nrow(d), n_events = as.integer(sum(d$event)), error = NA_character_,
           dropped = paste(sub("^expo", "", dropped), collapse = ", "))
  })
}

# One exposure, all its cycles stacked, against each outcome.
mortality_fit_exposure <- function(rows, tabs, types, opts) {
  evar <- rows$evarname[1]
  outcomes <- unique(rows$pvarname)
  fail <- function(ph, msg, stage = "model", unit = NA_character_) tibble(unit = unit, phenotype = ph, exposure = evar, stage = stage, message = msg)
  adj_all <- nhanespewas::adjustment_scenario_for_variable(evar, outcomes[1])
  here <- rows |> dplyr::distinct(series, e_table_name, n)
  # The type is guessed from each table's listed values, so it can differ between cycles. The largest
  # cycle decides: the same variable must be on one scale to be pooled. Only a cycle that is
  # categorical where the others are numeric (or the reverse) cannot be used.
  ty <- vapply(here$e_table_name, function(t) types[[paste(t, evar)]], "")
  type <- ty[[which.max(here$n)]]
  if (type != "categorical") ty[ty != "categorical"] <- type
  errors <- list()
  covs <- setdiff(unique(c((if (identical(opts$sample_definition, "atlas")) adj_all else adj_all[adj_all$scenario %in% opts$scenarios, ])$variables, opts$extra_covariates)), NA)
  d <- purrr::map_dfr(seq_len(nrow(here)), function(i) {
    unit <- here$series[i]; mt <- tabs[[here$e_table_name[i]]]
    if (is.null(mt)) return(NULL)
    if (ty[[i]] != type) { errors[[length(errors) + 1]] <<- fail(outcomes, sprintf("coded as %s in this cycle but %s in most", ty[[i]], type), "tables", unit); return(NULL) }
    lost <- setdiff(c(evar, covs), names(mt))
    if (length(lost)) { errors[[length(errors) + 1]] <<- fail(outcomes, paste("not in the cycle's tables:", paste(lost, collapse = ", ")), "tables", unit); return(NULL) }
    x <- as.numeric(mt[[evar]])
    if (type == "continuous" && !isTRUE(opts$quantile)) x <- log10_xform_variable(x)
    o <- tibble::as_tibble(c(list(unit = unit, psu = mt$SDMVPSU, design_strata = paste(unit, mt$SDMVSTRA), w = mt$wt, x = x, .years = mt$.years), mt[outcomes], lapply(mt[covs], as.numeric)))
    o[stats::complete.cases(o) & o$w > 0 & is.finite(o$x) & o$.years >= opts$exclude_first_years, , drop = FALSE]
  })
  done <- function(...) list(..., errors = dplyr::bind_rows(errors))
  if (!nrow(d)) { errors[[length(errors) + 1]] <- fail(outcomes, "no linked adults with this exposure and all covariates", "sample_size"); return(done()) }
  d$w <- d$w / length(unique(d$unit))
  d$expo <- tryCatch(mortality_exposure(d$x, d$w, type, opts), error = function(e) e)
  if (inherits(d$expo, "error")) { errors[[length(errors) + 1]] <- fail(outcomes, conditionMessage(d$expo)); return(done()) }
  meta <- list(); per_unit <- list()
  for (ph in outcomes) {
    d$event <- d[[ph]]
    why <- mortality_too_sparse(d$expo, d$event, d$unit, opts$min_events)
    if (!is.null(why)) { errors[[length(errors) + 1]] <- fail(ph, why, "events"); next }
    fit <- mortality_cox(d, opts$scenarios, adj_all, opts$extra_covariates)
    bad <- fit[!is.na(fit$error), , drop = FALSE]
    if (nrow(bad)) errors[[length(errors) + 1]] <- fail(ph, paste(paste0(bad$scenario, ": ", bad$error), collapse = " | "))
    fit <- fit[is.na(fit$error), , drop = FALSE]
    if (nrow(fit) && nzchar(fit$dropped[1])) errors[[length(errors) + 1]] <- fail(ph, sprintf("fewer than %d deaths in level %s: not reported", MIN_EVENTS_LEVEL, fit$dropped[1]), "events")
    if (!nrow(fit)) next
    units <- split(d, d$unit)
    cyc <- purrr::imap_dfr(units, function(u, nm) {
      est <- NULL
      if (is.null(mortality_too_sparse(u$expo, u$event, u$unit, MIN_EVENTS_CYCLE))) est <- tryCatch(mortality_cox(u, opts$scenarios, adj_all, opts$extra_covariates), error = function(e) NULL)
      if (!is.null(est) && "term" %in% names(est)) est <- est[is.na(est$error), c("scenario", "term", "estimate", "std.error", "statistic", "p.value")] else est <- tibble(scenario = character(), term = character(), estimate = numeric(), std.error = numeric(), statistic = numeric(), p.value = numeric())
      # every cycle in the pooled model gets a row; those with few deaths have no estimate of their own
      fit |> dplyr::select(scenario, term) |> dplyr::left_join(est, by = c("scenario", "term")) |>
        dplyr::mutate(unit = nm, n = nrow(u), n_events = as.integer(sum(u$event)))
    })
    het <- cyc |> dplyr::filter(is.finite(estimate)) |> dplyr::group_by(scenario, term) |>
      dplyr::summarise(k_het = dplyr::n(), q = sum((estimate - sum(estimate / std.error^2) / sum(1 / std.error^2))^2 / std.error^2), .groups = "drop") |>
      dplyr::mutate(i_squared = ifelse(k_het > 1, pmax(0, 1 - (k_het - 1) / q), NA_real_), q = ifelse(k_het > 1, q, NA_real_))
    id <- tibble(phenotype = ph, exposure = evar)
    meta[[ph]] <- fit |> dplyr::left_join(het, by = c("scenario", "term")) |>
      dplyr::transmute(id, term, model_number = match(scenario, ATLAS_SCENARIOS), scenario, estimate, std_error = std.error, statistic, p_value = p.value,
                       i_squared, q, k = length(units), n_total = n, units = paste(names(units), collapse = ";"), effect = "log_hr", n_events,
                       median_years = stats::median(d$.years))
    per_unit[[ph]] <- cyc |> dplyr::transmute(id, unit, model_number = match(scenario, ATLAS_SCENARIOS), scenario, term, estimate, std.error, statistic, p.value, n, n_events, exposure_type = type)
  }
  done(meta = dplyr::bind_rows(meta), per_unit = dplyr::bind_rows(per_unit))
}

# All pairs. Exposures that share tables are fitted by the same worker, a few at a
# time, so each table is read about once and only a few are in memory.
mortality_scan <- function(con_factory, pairs, opts, chunk = 12) {
  if (!nrow(pairs)) return(list(meta = tibble(), per_unit = tibble(), errors = tibble(), samples = tibble()))
  by_exposure <- split(pairs, pairs$evarname)
  key <- vapply(by_exposure, function(p) paste(sort(unique(p$e_table_name)), collapse = " "), "")
  jobs <- unlist(lapply(split(names(by_exposure), key), function(v) split(v, ceiling(seq_along(v) / chunk))), recursive = FALSE)
  studio_log(sprintf("mortality: %d exposures x %d outcomes in %d jobs; %d cores", length(by_exposure), dplyr::n_distinct(pairs$pvarname), length(jobs), opts$cores))
  worker <- function(vars) {
    con <- con_factory(); on.exit(DBI::dbDisconnect(con), add = TRUE)
    mine <- dplyr::bind_rows(by_exposure[vars])
    tabs <- list(); types <- list(); errors <- list(); samples <- list()
    studio_log(sprintf("mortality: %s (%d exposures)", paste(unique(mine$e_table_name), collapse = ", "), length(vars)))
    for (t in unique(mine$e_table_name)) {
      r <- mine[mine$e_table_name == t, , drop = FALSE]; unit <- r$series[1]
      note <- function(stage, msg) errors[[length(errors) + 1]] <<- tibble(unit = unit, phenotype = r$pvarname, exposure = r$evarname, stage = stage, message = msg)
      for (v in unique(r$evarname)) types[[paste(t, v)]] <- tryCatch(e_type_for_table(con, v, t)$vartype, error = function(e) "continuous")
      m <- tryCatch(mortality_unit(con, t)$merged_tab, error = function(e) e)
      if (inherits(m, "error")) { note("tables", conditionMessage(m)); next }
      n_before <- nrow(m)
      need <- unique(c(criteria_variables(opts$criteria), opts$extra_covariates))
      if (length(need)) {
        a <- attach_variables(con, m, unit, need)
        if (is.null(a$tab)) { note("criteria", a$error); next }
        m <- a$tab
      }
      m <- apply_criteria(m, opts$criteria)
      samples[[t]] <- tibble(unit = unit, p_table = MORTALITY_TABLE, e_table = t, n_merged = n_before, n_after_criteria = nrow(m), n_deaths = as.integer(sum(m$MORT_ALL)))
      if (nrow(m) < opts$min_n_after) { note("sample_size", sprintf("only %d linked adults after criteria (< %d)", nrow(m), opts$min_n_after)); next }
      tabs[[t]] <- m
    }
    fits <- lapply(vars, function(v) mortality_fit_exposure(by_exposure[[v]], tabs, types, opts))
    list(meta = dplyr::bind_rows(lapply(fits, `[[`, "meta")), per_unit = dplyr::bind_rows(lapply(fits, `[[`, "per_unit")),
         errors = dplyr::bind_rows(c(errors, lapply(fits, `[[`, "errors"))), samples = dplyr::bind_rows(samples))
  }
  safe_worker <- function(v) tryCatch(worker(v), error = function(e) list(errors = tibble(unit = NA_character_, phenotype = NA_character_, exposure = paste(v, collapse = ","), stage = "worker", message = conditionMessage(e))))
  outs <- if (opts$cores > 1 && .Platform$OS.type == "unix") parallel::mclapply(jobs, safe_worker, mc.cores = opts$cores, mc.preschedule = FALSE) else lapply(jobs, safe_worker)
  dead <- !vapply(outs, is.list, logical(1))   # a worker killed by the system
  if (any(dead)) outs[dead] <- lapply(jobs[dead], function(v) list(errors = tibble(unit = NA_character_, phenotype = NA_character_, exposure = paste(v, collapse = ","), stage = "worker", message = "the worker process died")))
  all <- function(what) dplyr::bind_rows(lapply(outs, `[[`, what))
  list(meta = all("meta"), per_unit = all("per_unit"), errors = all("errors"), samples = dplyr::distinct(all("samples")))
}

# Seed for a mortality study: the mortality ExWAS that exposomeql computed and
# stored beside the NHANES tables (scripts/compute-mortality-exwas*.R).
mortality_seed <- function(params, out_dir, nhanes_db, min_events = 20) {
  con <- DBI::dbConnect(RSQLite::SQLite(), nhanes_db, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  cause <- MORTALITY_CAUSES[[params$anchor]]$atlas
  tab <- if (identical(cause, "all")) "mortality_exwas" else "mortality_exwas_causes"
  if (is.na(cause) || !DBI::dbExistsTable(con, tab)) stop("no pre-computed mortality ExWAS for ", params$anchor)
  d <- tibble::as_tibble(if (cause == "all") DBI::dbReadTable(con, tab) else DBI::dbGetQuery(con, sprintf("SELECT * FROM %s WHERE cause = ?", tab), params = list(cause)))
  d <- d |> dplyr::filter(is.na(error), is.finite(p_value), is.finite(log_hr), hr_lower > 0, is.finite(hr_upper), n_events >= min_events) |> dplyr::distinct(exposure, .keep_all = TRUE)
  if (!nrow(d)) stop("the pre-computed mortality ExWAS has no results for ", params$anchor)
  meta <- d |> dplyr::transmute(phenotype = params$anchor, exposure, term = "expo", model_number = 2L, scenario = ATLAS_SCENARIOS[2], estimate = log_hr,
                                std_error = (log(hr_upper) - log(hr_lower)) / (2 * stats::qnorm(0.975)), statistic = estimate / std_error, p_value,
                                i_squared = NA_real_, q = NA_real_, k = n_cycles, n_total = n, units = gsub(",", ";", cycles), effect = "log_hr", n_events,
                                median_years = median_followup_years)
  # which cycles each exposure came from, for the correlations in the Manhattan plot
  per_unit <- meta |> dplyr::select(phenotype, exposure, units, model_number, scenario, term) |> tidyr::separate_rows(units, sep = ";") |>
    dplyr::rename(unit = units) |> dplyr::mutate(estimate = NA_real_, std.error = NA_real_, statistic = NA_real_, p.value = NA_real_, n = NA_real_)
  meta <- add_multiple_testing(meta) |> annotate(con = con)
  write_table(meta, out_dir, "meta")
  write_table(per_unit, out_dir, "per_unit")
  write_run_info(out_dir, params, list(source = paste("exposomeql", tab), nhanes_db = basename(nhanes_db), min_events = min_events))
  invisible(meta)
}
