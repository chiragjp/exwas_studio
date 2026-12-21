# exwas-studio variable catalog: every phenotype and exposure that can anchor
# or be scanned, with descriptions, categories and sample sizes.
# Usage: Rscript studio_catalog.R <out.json>
suppressPackageStartupMessages({ library(DBI); library(RSQLite); library(dplyr); library(jsonlite) })

args <- commandArgs(trailingOnly = TRUE)
out_file <- args[1]
nhanes_db <- Sys.getenv("EXWAS_STUDIO_NHANES_DB")
atlas_db <- Sys.getenv("EXWAS_STUDIO_ATLAS_DB")
ss_file <- Sys.getenv("EXWAS_STUDIO_SAMPLE_SIZE_FILE")
if (!nzchar(ss_file) || !file.exists(ss_file)) ss_file <- system.file("extdata", "sample_size_pe_category_0824.csv", package = "nhanespewas")

ss <- utils::read.csv(ss_file, stringsAsFactors = FALSE)
ss <- ss[ss$n >= 500, ]
p <- ss |> group_by(variable = pvarname) |> summarise(kind = "phenotype", n_partners = n_distinct(evarname), max_n = max(n), .groups = "drop")
e <- ss |> group_by(variable = evarname) |> summarise(kind = "exposure", n_partners = n_distinct(pvarname), max_n = max(n), .groups = "drop")
cat_tab <- bind_rows(p, e)

con <- dbConnect(SQLite(), nhanes_db, flags = SQLITE_RO)
desc <- tbl(con, "variable_names_epcf") |> filter(Variable.Name %in% !!unique(cat_tab$variable)) |>
  select(variable = Variable.Name, description = Variable.Description, Begin.Year) |> collect()
dbDisconnect(con)
units <- desc |> group_by(variable) |> summarise(description = first(description), first_year = min(Begin.Year), last_year = max(Begin.Year), n_cycles = n_distinct(Begin.Year), .groups = "drop")
cat_tab <- cat_tab |> left_join(units, by = "variable")

if (nzchar(atlas_db) && file.exists(atlas_db)) {
  acon <- dbConnect(SQLite(), atlas_db, flags = SQLITE_RO)
  if ("variable_domain" %in% dbListTables(acon)) {
    dom <- dbGetQuery(acon, "SELECT varname, epcf, category, subcategory FROM variable_domain")
    dom <- dom |> mutate(kind = ifelse(epcf == "e", "exposure", "phenotype")) |> distinct(varname, kind, .keep_all = TRUE)
    cat_tab <- cat_tab |> left_join(dom |> select(variable = varname, kind, category, subcategory), by = c("variable", "kind"))
  }
  dbDisconnect(acon)
}
write_json(cat_tab, out_file, dataframe = "rows", na = "null", auto_unbox = TRUE)
message(sprintf("catalog: %d phenotypes, %d exposures", sum(cat_tab$kind == "phenotype"), sum(cat_tab$kind == "exposure")))
