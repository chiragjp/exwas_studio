#!/usr/bin/env Rscript
# Vibration of effects / specification curve for exposure -> mortality.
#
# Usage:
#   Rscript r/voe_survival_cli.R --db /path/nhanes.sqlite --out out_dir \
#     [--exposures PFOA,PFOS,PFNA,PFHxS,PFDeA,PFUA,PFAS_SUM4] [--cores 8] [--quick]
#
# --quick: 6 blocks (64 covariate sets) instead of 12 (4,096), lag 0 only.
# Defaults: db from EXWAS_STUDIO_NHANES_DB, all six PFAS and their sum.
args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) return(default)
  if (i == length(args) || startsWith(args[i + 1], "--")) return(TRUE)
  args[i + 1]
}
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "studio_voe_survival.R"))
source(file.path(here, "studio_voe_figures.R"))

db <- opt("db", Sys.getenv("EXWAS_STUDIO_NHANES_DB"))
if (!nzchar(db) || !file.exists(db)) stop("give --db or set EXWAS_STUDIO_NHANES_DB")
out <- opt("out", "voe_out")
exposures <- strsplit(opt("exposures", "PFOA,PFOS,PFNA,PFHxS,PFDeA,PFUA,PFAS_SUM4"), ",")[[1]]
cores <- as.integer(opt("cores", max(1, parallel::detectCores() - 1)))
quick <- isTRUE(opt("quick", FALSE))
blocks <- if (quick) VOE_BLOCKS[c("sex", "income", "education", "albumin", "health", "fish")] else VOE_BLOCKS
lags <- if (quick) 0 else c(0, 2)

voe_run(db, exposures, out, blocks = blocks, lags = lags, cores = cores)
voe_figures(out, blocks = blocks)
voe_log("outputs in ", normalizePath(out))
