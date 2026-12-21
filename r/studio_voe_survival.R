# exwas-studio: vibration of effects (VoE) / specification curves for
# exposure -> mortality (NHANES linked to the National Death Index).
# ---------------------------------------------------------------------------
# Question this answers: how much does an exposure-mortality hazard ratio move
# when the analyst makes different, defensible choices, and which choices move
# it? (Patel, Burford & Ioannidis, J Clin Epidemiol 2015; Simonsohn, Simmons &
# Nelson, Nat Hum Behav 2020.)
#
# Specification space
#   * covariate blocks: every subset (2^k) of k adjustment blocks
#     (sex, race/ethnicity, income, education, smoking, BMI, kidney function,
#     albumin, cholesterol, self-rated health, prevalent disease, fish intake);
#     age (+ age^2) and survey cycle are always in the model;
#   * lag: exclude the first 0 or 2 years of follow-up (reverse causation);
#   * time scale: time on study (age adjusted) or attained age.
# Every specification is fitted on the same complete-case sample, so the
# spread reflects modelling choices, not shifting samples.
#
# Explanations
#   * block effects: average shift in log HR when a block is added
#     (regression of log HR on block indicators across all specifications),
#     the "which covariate explains it" view;
#   * strata (sex, age, income, smoking, healthy participants, women by age),
#     cause of death, longer lags, and exposure x modifier interactions;
#   * correlates: what the exposure tracks (survey-weighted regression of the
#     exposure on the covariates);
#   * dose: quartile HRs.
#
# Plain DBI over the nhanespewas SQLite database; no nhanespewas functions are
# needed. Cox models are weighted by the exposure's subsample weight (divided by
# the number of pooled cycles) with cluster-robust SEs by PSU within stratum.
# The final models in strata/interactions also report svycoxph SEs.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(survival)
  library(survey)
})

VOE_VERSION <- "0.1.1"

VOE_SERIES_YEARS <- c(A = 1999, B = 2001, C = 2003, D = 2005, E = 2007, F = 2009,
                      G = 2011, H = 2013, I = 2015, J = 2017)

voe_log <- function(...) message(sprintf("[voe %s] %s", format(Sys.time(), "%H:%M:%S"), paste0(...)))

# ---------------------------------------------------------------------------
# Exposures. A derived exposure is a sum of components; the first available
# definition in a cycle wins (PFOA/PFOS were split into linear and branched
# isomers from 2013-14).
# ---------------------------------------------------------------------------
VOE_PFAS <- list(
  PFOA  = list(label = "PFOA",  defs = list("LBXPFOA", c("LBXNFOA", "LBXBFOA"))),
  PFOS  = list(label = "PFOS",  defs = list("LBXPFOS", c("LBXNFOS", "LBXMFOS"))),
  PFNA  = list(label = "PFNA",  defs = list("LBXPFNA")),
  PFHxS = list(label = "PFHxS", defs = list("LBXPFHS")),
  PFDeA = list(label = "PFDeA", defs = list("LBXPFDE")),
  PFUA  = list(label = "PFUnDA", defs = list("LBXPFUA"))
)

voe_exposure_spec <- function(x) {
  if (is.list(x)) return(x)
  if (x %in% names(VOE_PFAS)) return(VOE_PFAS[[x]])
  if (x == "PFAS_SUM4") return(list(label = "Sum of PFOA, PFOS, PFNA, PFHxS", sum_of = c("PFOA", "PFOS", "PFNA", "PFHxS")))
  list(label = x, defs = list(x))
}

# ---------------------------------------------------------------------------
# Covariate blocks
# ---------------------------------------------------------------------------
VOE_RAW_VARS <- c("LBXCOT", "BMXBMI", "LBXSCR", "LBXSAL", "LBXTC", "URXUMA", "URXUCR",
                  "HSD010", "DIQ010", "MCQ160B", "MCQ160C", "MCQ160D", "MCQ160E", "MCQ160F",
                  "MCQ220", "SMQ020", "SMQ040", "LBXTHG", "DR1TP205", "DR1TP226")

VOE_BLOCKS <- list(
  sex         = "female",
  race        = "race",
  income      = "pir",
  education   = "educ",
  smoking     = "smoking",
  bmi         = "bmi",
  kidney      = c("egfr", "log_acr"),
  albumin     = "albumin",
  cholesterol = "tchol",
  health      = "poor_health",
  disease     = c("cvd", "cancer", "diabetes"),
  fish        = c("log_hg", "log_omega3")
)

# Table for `var` in cycle `series`: never P_* (pre-pandemic files carry other
# SEQNs); among the cycle's own files, the one with the most measured values
# (URXUCR sits in every urine file; the largest is the one we want). If
# variable_names_epcf has no row (e.g. MCQ160B-F in 2011-2018), scan the
# cycle's own tables for the column.
voe_table_for <- function(con, var, series) {
  year <- VOE_SERIES_YEARS[[series]]
  all_tabs <- DBI::dbListTables(con)
  cands <- DBI::dbGetQuery(con, "SELECT DISTINCT \"Data.File.Name\" AS t FROM variable_names_epcf WHERE \"Variable.Name\" = ? AND \"Begin.Year\" = ?",
                           params = list(var, year))$t
  cands <- cands[!grepl("^P_", cands) & cands %in% all_tabs]
  own_re <- if (series == "A") "^[A-Z0-9]+$" else paste0("_", series, "$")
  if (!length(cands)) {
    own_tabs <- all_tabs[grepl(own_re, all_tabs) & !grepl("^P_", all_tabs)]
    cands <- own_tabs[vapply(own_tabs, function(t) var %in% DBI::dbListFields(con, t), logical(1))]
  }
  if (!length(cands)) return(NA_character_)
  own <- grepl(own_re, cands)
  if (any(own)) cands <- cands[own]
  if (length(cands) > 1) {
    n <- vapply(cands, function(t) DBI::dbGetQuery(con, sprintf("SELECT COUNT(\"%s\") AS n FROM \"%s\"", var, t))$n, numeric(1))
    cands <- cands[order(-n)]
  }
  cands[1]
}

voe_read_cols <- function(con, tab, cols) {
  have <- DBI::dbListFields(con, tab)
  cols <- intersect(unique(c("SEQN", cols)), have)
  q <- sprintf("SELECT %s FROM \"%s\"", paste(sprintf("\"%s\"", cols), collapse = ", "), tab)
  d <- DBI::dbGetQuery(con, q)
  d[!duplicated(d$SEQN), , drop = FALSE]
}

voe_demo <- function(con, series) {
  tab <- DBI::dbGetQuery(con, "SELECT \"Data.File.Name\" AS t FROM table_names_epcf WHERE series = ? AND component = 'DEMO'", params = list(series))$t
  tab <- tab[!grepl("^P_", tab)][1]
  d <- voe_read_cols(con, tab, c("SDMVPSU", "SDMVSTRA", "WTMEC2YR", "RIDAGEYR", "RIAGENDR", "RIDRETH1", "INDFMPIR", "DMDEDUC2",
                                 paste0("ETHNICITY_", c("MEXICAN", "OTHERHISPANIC", "OTHER", "NONHISPANICBLACK", "NONHISPANICWHITE")),
                                 paste0("EDUCATION_", c("LESS9", "9_11", "HSGRAD", "AA", "COLLEGEGRAD"))))
  if (!"RIDRETH1" %in% names(d) && "ETHNICITY_MEXICAN" %in% names(d)) {
    d$RIDRETH1 <- with(d, ifelse(ETHNICITY_MEXICAN == 1, 1, ifelse(ETHNICITY_OTHERHISPANIC == 1, 2, ifelse(ETHNICITY_NONHISPANICWHITE == 1, 3,
                     ifelse(ETHNICITY_NONHISPANICBLACK == 1, 4, ifelse(ETHNICITY_OTHER == 1, 5, NA))))))
  }
  if (!"DMDEDUC2" %in% names(d) && "EDUCATION_LESS9" %in% names(d)) {
    d$DMDEDUC2 <- with(d, ifelse(EDUCATION_LESS9 == 1, 1, ifelse(EDUCATION_9_11 == 1, 2, ifelse(EDUCATION_HSGRAD == 1, 3,
                     ifelse(EDUCATION_AA == 1, 4, ifelse(EDUCATION_COLLEGEGRAD == 1, 5, NA))))))
  }
  d$series <- series
  d[, intersect(c("SEQN", "series", "SDMVPSU", "SDMVSTRA", "WTMEC2YR", "RIDAGEYR", "RIAGENDR", "RIDRETH1", "INDFMPIR", "DMDEDUC2"), names(d))]
}

# Left-join raw variables for one cycle; NA where a variable was not collected.
voe_attach <- function(con, d, series, vars) {
  found <- list()
  for (v in setdiff(vars, names(d))) {
    tab <- voe_table_for(con, v, series)
    if (is.na(tab)) { d[[v]] <- NA_real_; found[[v]] <- NA_character_; next }
    found[[v]] <- tab
    x <- voe_read_cols(con, tab, v)
    if (!v %in% names(x)) { d[[v]] <- NA_real_; next }
    x[[v]] <- suppressWarnings(as.numeric(x[[v]]))
    d <- dplyr::left_join(d, x, by = "SEQN")
  }
  attr(d, "tables") <- found
  d
}

# Exposure values and their subsample weight for one cycle.
voe_exposure_cycle <- function(con, series, spec) {
  for (def in spec$defs) {
    tabs <- vapply(def, function(v) voe_table_for(con, v, series), character(1))
    if (any(is.na(tabs))) next
    parts <- lapply(seq_along(def), function(i) {
      tab <- tabs[[i]]
      wcols <- grep("^WT", DBI::dbListFields(con, tab), value = TRUE)
      wcol <- c(grep("2YR$", wcols, value = TRUE), wcols)[1]
      x <- voe_read_cols(con, tab, c(def[[i]], wcol))
      names(x)[names(x) == def[[i]]] <- "value"
      if (!is.na(wcol) && wcol %in% names(x)) names(x)[names(x) == wcol] <- "wt_e" else x$wt_e <- NA_real_
      x
    })
    out <- parts[[1]]
    if (length(parts) > 1) for (p in parts[-1]) {
      out <- dplyr::inner_join(out, p[, c("SEQN", "value")], by = "SEQN", suffix = c("", ".b"))
      out$value <- out$value + out$value.b; out$value.b <- NULL
    }
    out$source <- paste(def, collapse = "+")
    out$table <- paste(unique(tabs), collapse = "+")
    return(out)
  }
  NULL
}

voe_egfr <- function(scr, age, female) {
  k <- ifelse(female == 1, 0.7, 0.9); a <- ifelse(female == 1, -0.241, -0.302)
  142 * pmin(scr / k, 1)^a * pmax(scr / k, 1)^-1.200 * 0.9938^age * ifelse(female == 1, 1.012, 1)
}

voe_derive <- function(d) {
  ind1 <- function(x) ifelse(is.na(x), NA, as.numeric(x == 1))
  any1 <- function(...) { m <- cbind(...); r <- apply(m == 1, 1, any, na.rm = TRUE); r[apply(is.na(m), 1, all)] <- NA; as.numeric(r) }
  d |> dplyr::mutate(
    age = RIDAGEYR, age2 = (RIDAGEYR - 50)^2 / 100,
    female = as.numeric(RIAGENDR == 2),
    race = factor(RIDRETH1),
    pir = INDFMPIR,
    educ = factor(ifelse(DMDEDUC2 %in% 1:5, DMDEDUC2, NA)),
    smoking = factor(dplyr::case_when(SMQ020 == 2 ~ "never", SMQ020 == 1 & SMQ040 == 3 ~ "former",
                                      SMQ020 == 1 & SMQ040 %in% c(1, 2) ~ "current", TRUE ~ NA_character_),
                     levels = c("never", "former", "current")),
    bmi = BMXBMI,
    egfr = voe_egfr(LBXSCR, RIDAGEYR, as.numeric(RIAGENDR == 2)),
    log_acr = log10(pmax(URXUMA / URXUCR * 100, 0.1)),
    albumin = LBXSAL,
    tchol = LBXTC,
    poor_health = ifelse(HSD010 %in% 1:5, as.numeric(HSD010 >= 4), NA),
    cvd = any1(MCQ160B, MCQ160C, MCQ160D, MCQ160E, MCQ160F),
    cancer = ind1(MCQ220),
    diabetes = ind1(DIQ010),
    log_hg = log10(pmax(LBXTHG, 0.05)),
    log_omega3 = log10(dplyr::coalesce(DR1TP205, 0) + dplyr::coalesce(DR1TP226, 0) + 0.01) + ifelse(is.na(DR1TP205) & is.na(DR1TP226), NA, 0),
    psu_id = paste(series, SDMVSTRA, SDMVPSU, sep = "_")
  )
}

# Build the analytic cohort for one exposure: adults >= min_age, mortality
# eligible, exposure > 0, positive weight, complete on every block variable.
voe_build_cohort <- function(con, exposure, blocks = VOE_BLOCKS, min_age = 20, series = names(VOE_SERIES_YEARS),
                             time_var = "permth_exm") {
  spec <- voe_exposure_spec(exposure)
  mort <- DBI::dbGetQuery(con, sprintf("SELECT SEQN, eligstat, mortstat, ucod_leading, %s AS fu_months FROM mortality", time_var))
  mort <- mort[mort$eligstat == 1 & !is.na(mort$fu_months), , drop = FALSE]
  cycles <- list(); prov <- list()
  for (s in series) {
    if (!is.null(spec$sum_of)) {
      comps <- lapply(spec$sum_of, function(e) voe_exposure_cycle(con, s, voe_exposure_spec(e)))
      if (any(vapply(comps, is.null, logical(1)))) next
      ex <- comps[[1]][, c("SEQN", "value", "wt_e")]
      for (cc in comps[-1]) { ex <- dplyr::inner_join(ex, cc[, c("SEQN", "value")], by = "SEQN", suffix = c("", ".b")); ex$value <- ex$value + ex$value.b; ex$value.b <- NULL }
      ex$source <- paste(spec$sum_of, collapse = "+"); ex$table <- paste(unique(unlist(lapply(comps, `[[`, "table"))), collapse = "+")
    } else {
      ex <- voe_exposure_cycle(con, s, spec)
    }
    if (is.null(ex) || !nrow(ex)) next
    d <- voe_demo(con, s) |> dplyr::inner_join(ex[, c("SEQN", "value", "wt_e")], by = "SEQN")
    d <- voe_attach(con, d, s, VOE_RAW_VARS)
    prov[[s]] <- data.frame(series = s, exposure_source = ex$source[1], exposure_table = ex$table[1], stringsAsFactors = FALSE)
    cycles[[s]] <- d
  }
  if (!length(cycles)) stop("no cycles found for exposure ", exposure)
  cc <- Reduce(intersect, lapply(cycles, names))
  d <- do.call(rbind, lapply(cycles, function(x) x[, cc]))
  d <- voe_derive(d) |> dplyr::inner_join(mort, by = "SEQN")
  d$wt <- ifelse(is.na(d$wt_e), d$WTMEC2YR, d$wt_e)
  block_vars <- unique(unlist(blocks))
  flow <- list(c(step = "measured, mortality-eligible", n = nrow(d)))
  keep <- d$age >= min_age; d <- d[keep, ]; flow[[length(flow) + 1]] <- c(step = sprintf("age >= %d", min_age), n = nrow(d))
  d <- d[!is.na(d$value) & d$value > 0 & !is.na(d$wt) & d$wt > 0 & !is.na(d$fu_months) & d$fu_months > 0, ]
  flow[[length(flow) + 1]] <- c(step = "exposure > 0, weight > 0, follow-up > 0", n = nrow(d))
  miss <- vapply(block_vars, function(v) sum(is.na(d[[v]])), numeric(1))
  for (v in block_vars) {
    d <- d[!is.na(d[[v]]), ]
    flow[[length(flow) + 1]] <- c(step = paste("complete:", v), n = nrow(d))
  }
  d <- droplevels(d)
  n_cyc <- length(unique(d$series))
  d$wt <- d$wt / n_cyc
  d$wt_norm <- d$wt / mean(d$wt)
  d$x <- as.numeric(scale(log10(d$value)))
  d$cycle <- factor(d$series)
  d$t_years <- d$fu_months / 12
  attr(d, "flow") <- do.call(rbind, lapply(flow, function(f) data.frame(step = f[["step"]], n = as.integer(f[["n"]]))))
  attr(d, "missing_before_cc") <- miss
  attr(d, "provenance") <- do.call(rbind, prov)
  attr(d, "label") <- spec$label
  d
}

# ---------------------------------------------------------------------------
# One Cox fit
# ---------------------------------------------------------------------------
VOE_CAUSES <- list(all = NULL, cvd = c(1, 5), heart = 1, cancer = 2, other = -1)

voe_event <- function(d, cause) {
  ev <- as.numeric(d$mortstat == 1)
  if (cause == "all") return(ev)
  codes <- VOE_CAUSES[[cause]]
  if (identical(codes, -1)) return(ev * as.numeric(!(d$ucod_leading %in% c(1, 2, 5))))
  ev * as.numeric(d$ucod_leading %in% codes)
}

voe_formula <- function(covars, timescale, exposure_term = "x", extra = character()) {
  lhs <- if (timescale == "age") "Surv(age, age + t_years, event)" else "Surv(t_years, event)"
  fixed <- if (timescale == "age") character() else c("age", "age2")
  rhs <- unique(c(exposure_term, extra, fixed, "cycle", covars))
  as.formula(paste(lhs, "~", paste(rhs, collapse = " + ")))
}

voe_fit_one <- function(d, covars, timescale = "study", lag = 0, cause = "all", exposure_term = "x", extra = character(), terms_out = exposure_term) {
  if (lag > 0) d <- d[d$t_years >= lag, , drop = FALSE]
  d$event <- voe_event(d, cause)
  # drop covariates that are constant in this sample (e.g. sex within women)
  covars <- covars[vapply(covars, function(v) length(unique(d[[v]])) > 1, logical(1))]
  if (length(unique(d$cycle)) < 2) d$cycle <- 1
  fml <- voe_formula(covars, timescale, exposure_term, extra)
  if (length(unique(d$cycle)) < 2) fml <- update(fml, . ~ . - cycle)
  fit <- tryCatch(suppressWarnings(survival::coxph(fml, data = d, weights = wt_norm, cluster = psu_id, robust = TRUE, ties = "breslow")),
                  error = function(e) NULL)
  base <- data.frame(n = nrow(d), events = sum(d$event))
  if (is.null(fit)) return(cbind(term = terms_out, estimate = NA_real_, std.error = NA_real_, p.value = NA_real_, base))
  co <- summary(fit)$coefficients
  se_col <- if ("robust se" %in% colnames(co)) "robust se" else "se(coef)"
  rows <- lapply(terms_out, function(tm) {
    if (!tm %in% rownames(co)) return(data.frame(term = tm, estimate = NA_real_, std.error = NA_real_, p.value = NA_real_))
    data.frame(term = tm, estimate = co[tm, "coef"], std.error = co[tm, se_col], p.value = co[tm, ncol(co)])
  })
  cbind(do.call(rbind, rows), base)
}

# ---------------------------------------------------------------------------
# Specification curve
# ---------------------------------------------------------------------------
voe_spec_grid <- function(blocks = VOE_BLOCKS, lags = c(0, 2), timescales = c("study", "age")) {
  k <- length(blocks)
  ids <- 0:(2^k - 1)
  ind <- as.data.frame(sapply(seq_len(k), function(j) as.integer(bitwAnd(ids, bitwShiftL(1L, j - 1L)) > 0)))
  names(ind) <- names(blocks)
  g <- merge(cbind(block_set = ids, ind), expand.grid(lag = lags, timescale = timescales, stringsAsFactors = FALSE), by = NULL)
  g$spec_id <- seq_len(nrow(g))
  g
}

voe_run_curve <- function(d, blocks = VOE_BLOCKS, lags = c(0, 2), timescales = c("study", "age"), cause = "all", cores = 1) {
  g <- voe_spec_grid(blocks, lags, timescales)
  voe_log(sprintf("%s: %d specifications on n=%d (%d deaths), %d cores", attr(d, "label"), nrow(g), nrow(d), sum(d$mortstat == 1), cores))
  run <- function(i) {
    r <- g[i, ]
    covars <- unlist(blocks[names(blocks)[unlist(r[names(blocks)]) == 1]], use.names = FALSE)
    voe_fit_one(d, covars, r$timescale, r$lag, cause)
  }
  res <- if (cores > 1) parallel::mclapply(seq_len(nrow(g)), run, mc.cores = cores) else lapply(seq_len(nrow(g)), run)
  res <- do.call(rbind, res)
  out <- cbind(g, res[, c("estimate", "std.error", "p.value", "n", "events")])
  out$hr <- exp(out$estimate)
  out$cause <- cause
  out
}

# Average shift in log HR when each block is added, holding the other choices
# fixed (OLS of log HR on all indicators); plus medians with / without.
voe_block_effects <- function(curve, blocks = VOE_BLOCKS) {
  ok <- curve[!is.na(curve$estimate), ]
  design <- c(names(blocks), if (length(unique(ok$lag)) > 1) "factor(lag)", if (length(unique(ok$timescale)) > 1) "timescale")
  fml <- as.formula(paste("estimate ~", paste(design, collapse = " + ")))
  m <- lm(fml, data = ok)
  co <- coef(m)
  do.call(rbind, lapply(names(blocks), function(b) {
    w <- ok[ok[[b]] == 1, ]; wo <- ok[ok[[b]] == 0, ]
    data.frame(block = b, variables = paste(blocks[[b]], collapse = "+"),
               shift_log_hr = unname(co[b]), hr_ratio = exp(unname(co[b])),
               median_hr_with = exp(median(w$estimate)), median_hr_without = exp(median(wo$estimate)),
               pct_p05_with = mean(w$p.value < 0.05), pct_p05_without = mean(wo$p.value < 0.05))
  })) |> dplyr::arrange(dplyr::desc(abs(shift_log_hr)))
}

voe_curve_summary <- function(curve) {
  ok <- curve[!is.na(curve$estimate), ]
  data.frame(n_specs = nrow(curve), n_failed = sum(is.na(curve$estimate)),
             hr_median = exp(median(ok$estimate)), hr_p01 = exp(quantile(ok$estimate, .01)), hr_p99 = exp(quantile(ok$estimate, .99)),
             hr_min = exp(min(ok$estimate)), hr_max = exp(max(ok$estimate)),
             rhr = exp(quantile(ok$estimate, .99)) / exp(quantile(ok$estimate, .01)),
             rp = -log10(quantile(ok$p.value, .01)) - -log10(quantile(ok$p.value, .99)),
             pct_hr_below_1 = mean(ok$estimate < 0), pct_p05 = mean(ok$p.value < 0.05),
             pct_p05_inverse = mean(ok$p.value < 0.05 & ok$estimate < 0), pct_p05_positive = mean(ok$p.value < 0.05 & ok$estimate > 0),
             n = ok$n[1], events = max(ok$events))
}

# ---------------------------------------------------------------------------
# Explanations: strata, causes, interactions, correlates, dose
# ---------------------------------------------------------------------------
voe_key_models <- function(blocks = VOE_BLOCKS) {
  all_vars <- unlist(blocks, use.names = FALSE)
  list(
    age_cycle    = character(),
    demographic  = unlist(blocks[c("sex", "race", "income", "education")], use.names = FALSE),
    full         = all_vars,
    full_no_ses  = unlist(blocks[setdiff(names(blocks), c("income", "education"))], use.names = FALSE),
    full_no_frailty = unlist(blocks[setdiff(names(blocks), c("albumin", "kidney", "health", "disease"))], use.names = FALSE)
  )
}

VOE_STRATA <- list(
  all = "TRUE", men = "female == 0", women = "female == 1",
  women_lt50 = "female == 1 & age < 50", women_ge50 = "female == 1 & age >= 50",
  age_lt60 = "age < 60", age_ge60 = "age >= 60",
  pir_lt2 = "pir < 2", pir_ge2 = "pir >= 2", pir_ge4 = "pir >= 4",
  never_smoker = "smoking == 'never'",
  healthy = "cvd == 0 & cancer == 0 & diabetes == 0 & poor_health == 0 & egfr >= 60"
)

voe_strata <- function(d, blocks = VOE_BLOCKS, strata = VOE_STRATA, causes = c("all", "cvd", "cancer", "other"), lags = c(0, 2, 5)) {
  km <- voe_key_models(blocks)
  rows <- list()
  for (sn in names(strata)) {
    keep <- eval(parse(text = strata[[sn]]), envir = d); keep[is.na(keep)] <- FALSE
    ds <- d[keep, , drop = FALSE]
    for (mn in names(km)) for (ca in causes) for (lg in lags) {
      if (ca != "all" && lg != 0) next
      if (sn != "all" && lg == 5) next
      r <- voe_fit_one(ds, km[[mn]], "study", lg, ca)
      rows[[length(rows) + 1]] <- cbind(stratum = sn, model = mn, cause = ca, lag = lg, r)
    }
  }
  out <- do.call(rbind, rows)
  out$hr <- exp(out$estimate); out$hr_lo <- exp(out$estimate - 1.96 * out$std.error); out$hr_hi <- exp(out$estimate + 1.96 * out$std.error)
  out
}

voe_interactions <- function(d, blocks = VOE_BLOCKS) {
  km <- voe_key_models(blocks)
  d$age60 <- as.numeric(d$age >= 60)
  d$pir_c <- d$pir - 2
  d$current_smoker <- as.numeric(d$smoking == "current")
  mods <- list(sex = "female", income = "pir_c", age = "age60", current_smoker = "current_smoker", albumin = "albumin")
  do.call(rbind, lapply(names(mods), function(mn) {
    tm <- paste0("x:", mods[[mn]])
    covs <- unique(c(km$full, if (mn %in% c("age")) "age60" else if (mn == "income") "pir_c" else character()))
    r <- voe_fit_one(d, covs, "study", 0, "all", exposure_term = "x", extra = tm, terms_out = c("x", tm))
    cbind(modifier = mn, r)
  }))
}

# What the exposure tracks: survey-weighted linear regression of exposure (SD
# of log10) on all block variables jointly, and on each alone (+ age, cycle).
voe_correlates <- function(d, blocks = VOE_BLOCKS) {
  options(survey.lonely.psu = "adjust")
  dsn <- survey::svydesign(ids = ~psu_id, strata = ~interaction(series, SDMVSTRA), weights = ~wt, nest = TRUE, data = d)
  vars <- unlist(blocks, use.names = FALSE)
  tidy <- function(fit, model) {
    co <- summary(fit)$coefficients
    co <- co[!rownames(co) %in% c("(Intercept)") & !grepl("^cycle|^age$|^age2$", rownames(co)), , drop = FALSE]
    data.frame(model = model, term = rownames(co), estimate = co[, 1], std.error = co[, 2], p.value = co[, 4], row.names = NULL)
  }
  joint <- tidy(survey::svyglm(as.formula(paste("x ~ age + age2 + cycle +", paste(vars, collapse = " + "))), design = dsn), "joint")
  single <- do.call(rbind, lapply(vars, function(v) tidy(survey::svyglm(as.formula(paste("x ~ age + age2 + cycle +", v)), design = dsn), "single")))
  rbind(joint, single)
}

voe_dose <- function(d, blocks = VOE_BLOCKS) {
  km <- voe_key_models(blocks)
  qs <- quantile(d$x, c(.25, .5, .75))
  d$xq <- factor(cut(d$x, c(-Inf, qs, Inf), labels = paste0("Q", 1:4)))
  do.call(rbind, lapply(c("age_cycle", "demographic", "full"), function(mn) {
    r <- voe_fit_one(d, km[[mn]], "study", 0, "all", exposure_term = "xq", terms_out = paste0("xq", c("Q2", "Q3", "Q4")))
    cbind(model = mn, r)
  }))
}

# survey-design SEs for the headline models (for reporting)
voe_svy_headline <- function(d, blocks = VOE_BLOCKS) {
  options(survey.lonely.psu = "adjust")
  km <- voe_key_models(blocks)
  d$event <- voe_event(d, "all")
  dsn <- survey::svydesign(ids = ~psu_id, strata = ~interaction(series, SDMVSTRA), weights = ~wt, nest = TRUE, data = d)
  do.call(rbind, lapply(names(km), function(mn) {
    fit <- NULL
    invisible(utils::capture.output(fit <- tryCatch(survey::svycoxph(voe_formula(km[[mn]], "study"), design = dsn), error = function(e) NULL)))
    if (is.null(fit)) return(data.frame(model = mn, estimate = NA, std.error = NA, p.value = NA))
    co <- summary(fit)$coefficients
    data.frame(model = mn, estimate = co["x", 1], std.error = co["x", ncol(co) - 2], p.value = co["x", ncol(co)])
  }))
}

# ---------------------------------------------------------------------------
# Driver
# ---------------------------------------------------------------------------
voe_run <- function(db, exposures, out_dir, blocks = VOE_BLOCKS, lags = c(0, 2), timescales = c("study", "age"),
                    cores = max(1, parallel::detectCores() - 1), min_age = 20) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), db, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  wr <- function(x, f) utils::write.csv(x, file.path(out_dir, f), row.names = FALSE)
  all <- list()
  for (e in exposures) {
    t0 <- Sys.time()
    d <- voe_build_cohort(con, e, blocks, min_age)
    lab <- attr(d, "label")
    wr(cbind(exposure = e, attr(d, "flow")), sprintf("flow_%s.csv", e))
    wr(cbind(exposure = e, attr(d, "provenance")), sprintf("provenance_%s.csv", e))
    curve <- voe_run_curve(d, blocks, lags, timescales, "all", cores)
    curve$exposure <- e
    wr(curve, sprintf("curve_%s.csv", e))
    be <- cbind(exposure = e, voe_block_effects(curve, blocks))
    cs <- cbind(exposure = e, label = lab, voe_curve_summary(curve))
    voe_log(e, ": strata and causes")
    st <- cbind(exposure = e, voe_strata(d, blocks))
    it <- cbind(exposure = e, voe_interactions(d, blocks))
    co <- cbind(exposure = e, voe_correlates(d, blocks))
    ds <- cbind(exposure = e, voe_dose(d, blocks))
    sv <- cbind(exposure = e, voe_svy_headline(d, blocks))
    all[[e]] <- list(curve = curve, block_effects = be, summary = cs, strata = st, interactions = it, correlates = co, dose = ds, svy = sv)
    voe_log(sprintf("%s done in %.1f min", e, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
  pick <- function(k) do.call(rbind, lapply(all, `[[`, k))
  wr(pick("summary"), "curve_summary.csv")
  wr(pick("block_effects"), "block_effects.csv")
  wr(pick("strata"), "strata.csv")
  wr(pick("interactions"), "interactions.csv")
  wr(pick("correlates"), "correlates.csv")
  wr(pick("dose"), "dose.csv")
  wr(pick("svy"), "headline_svycoxph.csv")
  jsonlite::write_json(list(voe_version = VOE_VERSION, db = db, exposures = exposures, blocks = blocks, lags = lags,
                            timescales = timescales, min_age = min_age, run_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                            r_version = R.version.string), file.path(out_dir, "run_info.json"), auto_unbox = TRUE, pretty = TRUE)
  invisible(all)
}
