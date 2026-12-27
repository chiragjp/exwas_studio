# Build a small synthetic NHANES-shaped database (same schema nhanespewas
# expects) plus an atlas summary database and a sample-size file, so the
# engine can be tested end to end without the 20 GB data.
#
# Usage: Rscript make_fixture.R <out_dir>
suppressPackageStartupMessages({ library(DBI); library(RSQLite); library(dplyr) })
set.seed(20261221)
out <- commandArgs(trailingOnly = TRUE)[1]
dir.create(out, showWarnings = FALSE, recursive = TRUE)
nh_path <- file.path(out, "nhanes_fixture.sqlite")
unlink(nh_path)
con <- dbConnect(SQLite(), nh_path)

series <- c("A", "B", "C", "D", "E", "F")
years <- c(A = 1999, B = 2001, C = 2003, D = 2005, E = 2007, F = 2009)
sfx <- function(base, s) if (s == "A") base else paste0(base, "_", s)
N <- 1000

deaths <- list()
table_names <- list(); var_names <- list(); levels_tab <- list(); seqn0 <- 0
add_vars <- function(tab, s, vars, descs) {
  var_names[[length(var_names) + 1]] <<- tibble(Variable.Name = vars, Variable.Description = descs, Data.File.Name = tab, Begin.Year = years[[s]])
}
for (s in series) {
  seqn <- seqn0 + seq_len(N); seqn0 <- seqn0 + N
  sex <- sample(1:2, N, TRUE)
  age <- sample(12:80, N, TRUE)
  eth <- sample(1:5, N, TRUE)
  edu <- sample(1:5, N, TRUE)
  demo <- tibble(
    SEQN = seqn, WTMEC2YR = runif(N, 2000, 60000), SDMVPSU = sample(1:2, N, TRUE), SDMVSTRA = sample(1:15, N, TRUE) + 15 * match(s, series),
    SDDSRVYR = match(s, series), RIDAGEYR = age, AGE_SQUARED = age^2, RIAGENDR = sex, INDFMPIR = round(runif(N, 0, 5), 2),
    ETHNICITY_MEXICAN = as.integer(eth == 1), ETHNICITY_OTHERHISPANIC = as.integer(eth == 2), ETHNICITY_OTHER = as.integer(eth == 3),
    ETHNICITY_NONHISPANICBLACK = as.integer(eth == 4), ETHNICITY_NONHISPANICWHITE = as.integer(eth == 5),
    EDUCATION_LESS9 = as.integer(edu == 1), EDUCATION_9_11 = as.integer(edu == 2), EDUCATION_HSGRAD = as.integer(edu == 3),
    EDUCATION_AA = as.integer(edu == 4), EDUCATION_COLLEGEGRAD = as.integer(edu == 5),
    RIDEXPRG = ifelse(sex == 2 & age >= 18 & age <= 45, sample(c(1, 2), N, TRUE, prob = c(.15, .85)), NA)
  )
  dt <- sfx("DEMO", s); dbWriteTable(con, dt, demo)
  table_names[[length(table_names) + 1]] <- tibble(Data.File.Name = dt, series = s, component = "DEMO", Begin.Year = years[[s]])
  add_vars(dt, s, c("RIDAGEYR", "RIAGENDR", "RIDEXPRG"), c("Age in years", "Gender", "Pregnancy status at exam"))

  # exposures (blood metals, cotinine), urinary phthalate, categorical smoking;
  # lead rises with age and is higher in men (for the profile ranges test)
  cd <- exp(rnorm(N, -1, .8)); pb <- exp(rnorm(N, .5 + .012 * (age - 45) + .25 * (sex == 1), .6)); cot <- exp(rnorm(N, -2, 2.2))
  ucr <- runif(N, 30, 250); mep <- exp(rnorm(N, 4, 1)) * ucr / 100
  smk <- sample(c(1, 2), N, TRUE)
  diab <- rbinom(N, 1, .12)
  glu <- 95 + 4 * scale(log10(cd))[, 1] + 6 * diab + 0.1 * age + rnorm(N, 0, 10) + 2 * (sex == 1)
  bmi <- 27 - 1.2 * scale(log10(cot))[, 1] + 0.8 * scale(log10(pb))[, 1] + rnorm(N, 0, 5)
  # Linked deaths. Truth: per SD of log cadmium, log HR 0.6 for cancer and 0 for heart disease;
  # lead has no effect, but rises with age, which does (so it must vanish once age is adjusted).
  rng <- .Random.seed  # restored below, so the rest of the fixture does not depend on this block
  haz <- function(lp, base) rexp(N, base * exp(0.05 * (age - 50) + lp))
  t_cancer <- haz(0.6 * scale(log10(cd))[, 1], .010); t_heart <- haz(0, .010); t_other <- haz(0, .004)
  t_all <- pmin(t_cancer, t_heart, t_other); end <- 2020 - years[[s]] - runif(N, 0, 1.5); died <- t_all < end; adult <- age >= 18
  cause <- ifelse(t_all == t_cancer, 2, ifelse(t_all == t_heart, 1, 10)); months <- pmax(1, round(12 * pmin(t_all, end)))
  deaths[[s]] <- tibble(SEQN = seqn, eligstat = ifelse(adult, 1, 2), mortstat = ifelse(adult, as.integer(died), NA), ucod_leading = ifelse(adult & died, cause, NA),
                        diabetes = NA, hyperten = NA, permth_int = ifelse(adult, months, NA), permth_exm = ifelse(adult, months, NA))
  .Random.seed <- rng
  cd[sample(N, 20)] <- 0  # values at zero exercise the atlas zero replacement
  keep_lab <- sample(c(TRUE, FALSE), N, TRUE, prob = c(.85, .15))

  l06 <- sfx("L06", s); dbWriteTable(con, l06, tibble(SEQN = seqn, LBXBCD = cd, LBXBPB = pb, LBXCOT = cot)[keep_lab, ])
  add_vars(l06, s, c("LBXBCD", "LBXBPB", "LBXCOT"), c("Cadmium, blood (ug/L)", "Lead, blood (ug/dL)", "Cotinine (ng/mL)"))
  ph <- sfx("PHPYPA", s); dbWriteTable(con, ph, tibble(SEQN = seqn, URXMEP = mep, URXUCR = ucr, URXUCR_adj = log10(ucr), WTSA2YR = runif(N, 2000, 90000))[keep_lab, ])
  add_vars(ph, s, c("URXMEP", "URXUCR"), c("Mono-ethyl phthalate (ng/mL)", "Creatinine, urine (mg/dL)"))
  smq <- sfx("SMQ", s); dbWriteTable(con, smq, tibble(SEQN = seqn, SMQ020 = smk))
  add_vars(smq, s, "SMQ020", "Smoked at least 100 cigarettes in life")
  levels_tab[[length(levels_tab) + 1]] <- tibble(Variable.Name = "SMQ020", values = c(1, 2), Data.File.Name = smq)
  for (v in c("LBXBCD", "LBXBPB", "LBXCOT")) levels_tab[[length(levels_tab) + 1]] <- tibble(Variable.Name = v, values = 1, Data.File.Name = l06)
  levels_tab[[length(levels_tab) + 1]] <- tibble(Variable.Name = "URXMEP", values = 1, Data.File.Name = ph)

  lab <- sfx("L10AM", s); dbWriteTable(con, lab, tibble(SEQN = seqn, LBXGLU = glu)[keep_lab, ])
  add_vars(lab, s, "LBXGLU", "Fasting Glucose (mg/dL)")
  bmx <- sfx("BMX", s); dbWriteTable(con, bmx, tibble(SEQN = seqn, BMXBMI = bmi))
  add_vars(bmx, s, "BMXBMI", "Body Mass Index (kg/m**2)")
  diq <- sfx("DIQ", s); dbWriteTable(con, diq, tibble(SEQN = seqn, DIQ010 = ifelse(diab == 1, 1, 2)))
  add_vars(diq, s, "DIQ010", "Doctor told you have diabetes")
  if (s == "F") {
    # Mimic the 2017-2020 "pre-pandemic" P_* files: same Begin.Year, more rows,
    # different participants and text-coded answers. Must never be used.
    dbWriteTable(con, "P_DIQ", tibble(SEQN = 900000 + seq_len(3 * N), DIQ010 = sample(c("Yes", "No"), 3 * N, TRUE)))
    add_vars("P_DIQ", s, "DIQ010", "Doctor told you have diabetes")
  }
  for (t in c(l06, ph, smq, lab, bmx, diq)) table_names[[length(table_names) + 1]] <- tibble(Data.File.Name = t, series = s, component = sub("_[A-Z]$", "", t), Begin.Year = years[[s]])
}
dbWriteTable(con, "mortality", bind_rows(deaths))
# the pre-computed all-cause scan that exposomeql stores beside the data
dbWriteTable(con, "mortality_exwas", tibble(exposure = c("LBXBCD", "LBXBPB"), log_hr = c(.3, .01), hr = exp(log_hr), hr_lower = exp(log_hr - .1), hr_upper = exp(log_hr + .1),
                                            p_value = 2 * pnorm(-abs(log_hr / .051)), n = 4000, n_events = 900, n_cycles = 6, cycles = "A,B,C,D,E,F", median_followup_years = 12, model = "", error = NA_character_))
dbWriteTable(con, "table_names_epcf", bind_rows(table_names))
dbWriteTable(con, "variable_names_epcf", bind_rows(var_names))
dbWriteTable(con, "e_variable_levels", bind_rows(levels_tab))

# sample-size file (pairs per series, like select/sample_size_pe_category_0824.csv)
pairs <- expand.grid(p = c("LBXGLU", "BMXBMI"), e = c("LBXBCD", "LBXBPB", "LBXCOT", "URXMEP", "SMQ020"), s = series, stringsAsFactors = FALSE)
tabs <- bind_rows(var_names) |> mutate(series = names(years)[match(Begin.Year, years)])
ss <- purrr::pmap_dfr(pairs, function(p, e, s) {
  pt <- tabs$Data.File.Name[tabs$Variable.Name == p & tabs$series == s][1]
  et <- tabs$Data.File.Name[tabs$Variable.Name == e & tabs$series == s][1]
  n <- dbGetQuery(con, sprintf("SELECT COUNT(*) n FROM %s p INNER JOIN %s e USING (SEQN) WHERE p.%s IS NOT NULL AND e.%s IS NOT NULL", pt, et, p, e))$n
  tibble(pvarname = p, evarname = e, n = n, e_table_name = et, p_table_name = pt)
})
utils::write.csv(ss, file.path(out, "sample_size_pe_fixture.csv"), row.names = FALSE)
dbDisconnect(con)

# atlas summary database (same tables/columns exposomeql reads)
at_path <- file.path(out, "pe_summary_stats_fixture.sqlite"); unlink(at_path)
acon <- dbConnect(SQLite(), at_path)
meta <- expand.grid(pvarname = c("LBXGLU", "BMXBMI"), evarname = c("LBXBCD", "LBXBPB", "LBXCOT", "URXMEP"), model_number = 1:9, stringsAsFactors = FALSE) |>
  mutate(term = "expo", expo_name = "expo",
         estimate.uwls = ifelse(pvarname == "LBXGLU" & evarname == "LBXBCD", .3, ifelse(pvarname == "BMXBMI" & evarname == "LBXCOT", -.22, rnorm(n(), 0, .02))),
         std.error.uwls = .03, statistic.uwls = estimate.uwls / std.error.uwls, p.value.uwls = 2 * pnorm(-abs(statistic.uwls)),
         i.squared.uwls = runif(n(), 0, .4), k.uwls = 4, Q.uwls = runif(n(), 0, 6), p.value.stouffer = p.value.uwls)
dbWriteTable(acon, "adjusted_meta_uwls", meta)
pe <- meta |> tidyr::crossing(series = series) |>
  transmute(exposure = evarname, phenotype = pvarname, series, model_number, term, estimate = estimate.uwls + rnorm(n(), 0, .02), std.error = .06, statistic = estimate / std.error, p.value = 2 * pnorm(-abs(statistic)), nobs = 1000)
dbWriteTable(acon, "pe", pe)
dbWriteTable(acon, "variable_domain", tibble(varname = c("LBXBCD", "LBXBPB", "LBXCOT", "URXMEP", "SMQ020", "LBXGLU", "BMXBMI"),
                                             epcf = c("e", "e", "e", "e", "e", "p", "p"),
                                             category = c("pollutant", "pollutant", "smoking", "pollutant", "smoking", "biochemistry", "anthropometric"),
                                             subcategory = c("metals", "metals", "smoking", "phthalates", "smoking behavior", "metabolic", "body measures")))
dbDisconnect(acon)
message("fixture written to ", out)
