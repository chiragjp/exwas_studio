# Synthetic NHANES-shaped database with PFAS, covariates and linked mortality,
# for testing studio_voe_survival.R without the real data.
# Truth built in: PFAS rise with income and albumin; mortality falls with
# income and albumin; PFAS have NO direct effect on mortality. So the crude
# HR is < 1 and adjusting for income/albumin should move it toward 1.
# Usage: Rscript make_voe_fixture.R <out.sqlite>
suppressPackageStartupMessages({ library(DBI); library(RSQLite) })
set.seed(42)
out <- commandArgs(trailingOnly = TRUE)[1]
unlink(out)
con <- dbConnect(SQLite(), out)
series <- c("C", "D", "E", "F", "G", "H", "I")
years <- c(C = 2003, D = 2005, E = 2007, F = 2009, G = 2011, H = 2013, I = 2015)
N <- 900
vn <- list(); tn <- list(); mort <- list(); seq0 <- 0
reg <- function(tab, s, vars, comp = "LAB") {
  vn[[length(vn) + 1]] <<- data.frame(Variable.Name = vars, Variable.Description = vars, Data.File.Name = tab, Begin.Year = years[[s]])
  tn[[length(tn) + 1]] <<- data.frame(Data.File.Name = tab, series = s, component = comp, Begin.Year = years[[s]])
}
for (s in series) {
  seqn <- seq0 + seq_len(N); seq0 <- seq0 + N
  age <- sample(12:85, N, TRUE); sex <- sample(1:2, N, TRUE)
  pir <- round(pmin(5, rexp(N, 1 / 2.3)), 2); pir[sample(N, 40)] <- NA
  alb <- rnorm(N, 4.2, 0.35) - 0.004 * (age - 50)
  frail <- rnorm(N)
  pfoa <- exp(0.3 * scale(pir)[, 1] + 0.4 * scale(alb)[, 1] + 0.2 * (sex == 1) + rnorm(N, 1, 0.6))
  pfoa[is.na(pfoa)] <- exp(rnorm(sum(is.na(pfoa)), 1, .6))
  others <- sapply(1:5, function(j) pfoa^runif(1, .5, 1) * exp(rnorm(N, 0, .5)))
  demo <- data.frame(SEQN = seqn, SDMVPSU = sample(1:2, N, TRUE), SDMVSTRA = sample(1:15, N, TRUE) + 15 * match(s, series),
                     WTMEC2YR = runif(N, 3000, 60000), RIDAGEYR = age, RIAGENDR = sex, RIDRETH1 = sample(1:5, N, TRUE),
                     INDFMPIR = pir, DMDEDUC2 = ifelse(age >= 20, sample(c(1:5, 9), N, TRUE, prob = c(1, 1, 2, 2, 2, .05)), NA))
  dbWriteTable(con, paste0("DEMO_", s), demo); reg(paste0("DEMO_", s), s, names(demo)[-1], "DEMO")
  sub <- sample(N, N / 3)
  if (s %in% c("H", "I")) {
    pf <- data.frame(SEQN = seqn, WTSB2YR = runif(N, 9000, 180000), LBXNFOA = pfoa * .9, LBXBFOA = pfoa * .1, LBXNFOS = others[, 1] * .7, LBXMFOS = others[, 1] * .3,
                     LBXPFNA = others[, 2], LBXPFHS = others[, 3], LBXPFDE = others[, 4], LBXPFUA = others[, 5])[sub, ]
    tab <- paste0("PFAS_", s)
  } else {
    pf <- data.frame(SEQN = seqn, WTSA2YR = runif(N, 9000, 180000), LBXPFOA = pfoa, LBXPFOS = others[, 1],
                     LBXPFNA = others[, 2], LBXPFHS = others[, 3], LBXPFDE = others[, 4], LBXPFUA = others[, 5])[sub, ]
    tab <- if (s == "C") "L24PFC_C" else paste0("PFC_", s)
  }
  dbWriteTable(con, tab, pf); reg(tab, s, setdiff(names(pf), c("SEQN", "WTSA2YR", "WTSB2YR")))
  bio <- data.frame(SEQN = seqn, LBXSCR = exp(rnorm(N, log(.9), .25)), LBXSAL = round(alb, 1), LBXTC = rnorm(N, 195, 35))
  dbWriteTable(con, paste0("BIOPRO_", s), bio); reg(paste0("BIOPRO_", s), s, names(bio)[-1])
  oth <- data.frame(SEQN = seqn, LBXCOT = exp(rnorm(N, -2, 2.5)), BMXBMI = rnorm(N, 28, 6), URXUMA = exp(rnorm(N, 2, 1)), URXUCR = runif(N, 30, 250),
                    HSD010 = sample(1:5, N, TRUE), DIQ010 = sample(1:2, N, TRUE, prob = c(.12, .88)),
                    MCQ160B = 2, MCQ160C = sample(1:2, N, TRUE, prob = c(.06, .94)), MCQ160D = 2, MCQ160E = sample(1:2, N, TRUE, prob = c(.04, .96)), MCQ160F = 2,
                    MCQ220 = sample(1:2, N, TRUE, prob = c(.1, .9)), SMQ020 = sample(1:2, N, TRUE), SMQ040 = sample(1:3, N, TRUE),
                    LBXTHG = exp(rnorm(N, 0, 1)), DR1TP205 = rexp(N, 20), DR1TP226 = rexp(N, 10))
    # like the real database, MCQ160B-F are missing from variable_names_epcf in later cycles
  dbWriteTable(con, paste0("OTH_", s), oth); reg(paste0("OTH_", s), s, if (s %in% c("H", "I")) setdiff(names(oth)[-1], grep("^MCQ160", names(oth), value = TRUE)) else names(oth)[-1])
  # a small second file carrying URXUCR (like the perchlorate subsample); the larger file must win
  dbWriteTable(con, paste0("PERNT_", s), oth[1:50, c("SEQN", "URXUCR")]); reg(paste0("PERNT_", s), s, "URXUCR")
  # mortality: no PFAS effect
  pir0 <- ifelse(is.na(pir), 2.3, pir)
  lp <- 0.085 * (age - 50) - 0.25 * scale(pir0)[, 1] - 0.5 * scale(alb)[, 1] + 0.3 * (sex == 1)
  tdeath <- rexp(N, 0.004 * exp(lp)); cens <- (2019 - years[[s]]) * 12 + runif(N, 0, 12)
  mort[[s]] <- data.frame(SEQN = seqn, eligstat = 1, mortstat = as.integer(tdeath < cens), ucod_leading = sample(1:10, N, TRUE),
                          permth_int = pmax(1, round(pmin(tdeath, cens))), permth_exm = pmax(1, round(pmin(tdeath, cens))))
}
dbWriteTable(con, "variable_names_epcf", do.call(rbind, vn))
dbWriteTable(con, "table_names_epcf", do.call(rbind, tn))
dbWriteTable(con, "mortality", do.call(rbind, mort))
dbDisconnect(con)
cat("wrote", out, "\n")
