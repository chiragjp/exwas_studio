# ---------------------------------------------------------------------------
# CTD: mechanistic context for a hit, from the Comparative Toxicogenomics
# Database (ctdbase.org), as filtered to the NHANES chemicals and written to
# parquet by exposomeql's scripts/ctd-etl.ts.
#
# CTD is laboratory and literature knowledge about a chemical: which genes it
# interacts with, which diseases it is linked to, which pathways its genes
# enrich. It is not a population study, it carries no direction of effect and
# no population, so it can make an association plausible but never replicate,
# support or contradict it. The output says so in every summary.
#
# Two mappings are needed, both plain CSVs beside this file:
#   ctd_chemical_map.csv  NHANES exposure code -> MeSH chemical id (from exposomeql)
#   ctd_phenotype_map.csv NHANES phenotype code -> CTD disease-name patterns
# A hit whose variable is in neither is reported as not covered, never as "no link".
# ---------------------------------------------------------------------------

CTD_TABLES <- c(disease = "ctd_chem_disease", gene = "ctd_chem_gene", pathway = "ctd_chem_pathway")

ctd_dir <- function() {
  d <- Sys.getenv("EXWAS_STUDIO_CTD_DIR")
  if (nzchar(d) && dir.exists(d)) return(d)
  ""
}

ctd_engine_csv <- function(name) file.path(getOption("exwas_studio.engine_dir", "."), name)

# Disease names that a phenotype stands for, as LIKE patterns.
ctd_phenotype_terms <- function(codes) {
  f <- ctd_engine_csv("ctd_phenotype_map.csv")
  if (!file.exists(f)) return(tibble::tibble(nhanes_code = character(), pattern = character(), relation = character()))
  m <- tibble::as_tibble(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character"))
  if (!"relation" %in% names(m)) m$relation <- "same"
  m$relation[is.na(m$relation) | m$relation == ""] <- "same"
  m[m$nhanes_code %in% codes, c("nhanes_code", "pattern", "relation"), drop = FALSE]
}

# Variables that are not chemicals at all (behaviour, infection, counts): CTD cannot cover them,
# and saying "not in the chemical map" would read as an oversight. Patterns live beside this file.
ctd_not_chemical <- function(codes) {
  f <- ctd_engine_csv("ctd_not_chemical.csv")
  if (!file.exists(f)) return(rep(NA_character_, length(codes)))
  m <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
  out <- rep(NA_character_, length(codes))
  for (i in seq_len(nrow(m))) {
    hit <- is.na(out) & grepl(m$pattern[i], codes)
    out[hit] <- m$kind[i]
  }
  out
}

ctd_chemicals <- function(codes) {
  f <- ctd_engine_csv("ctd_chemical_map.csv")
  if (!file.exists(f)) return(tibble::tibble(nhanes_code = character(), mesh_id = character(), ctd_name = character(), mesh_match = character()))
  m <- tibble::as_tibble(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character"))
  m[m$nhanes_code %in% codes, c("nhanes_code", "mesh_id", "ctd_name", "mesh_match"), drop = FALSE]
}

# One query per CTD table, run through the same duckdb route as the evidence step.
ctd_fetch <- function(kind, sql, out_dir) {
  f <- file.path(out_dir, paste0("ctd_", kind, "_raw.csv"))
  tryCatch(evidence_query(sql, f), error = function(e) {
    studio_log("CTD ", kind, " query failed: ", conditionMessage(e))
    tibble()
  })
}

# Chemical -> disease links for each (exposure, phenotype) hit, plus the chemical's
# gene and pathway context. `pairs` has pair_id, ex_code, ph_code.
studio_ctd <- function(pairs, out_dir, dir = ctd_dir()) {
  if (!nzchar(dir)) return(NULL)
  files <- vapply(CTD_TABLES, function(t) file.path(dir, paste0(t, ".parquet")), "")
  if (!file.exists(files[["disease"]])) return(NULL)
  chem <- ctd_chemicals(unique(pairs$ex_code))
  terms <- ctd_phenotype_terms(unique(pairs$ph_code))
  if (!nrow(chem)) {
    studio_log("CTD: none of the exposures are in ctd_chemical_map.csv")
  }
  q <- function(x) gsub("'", "''", normalizePath(x, mustWork = FALSE))
  csv <- function(d, name) { f <- file.path(out_dir, name); utils::write.csv(d, f, row.names = FALSE); q(f) }
  pairs_csv <- csv(pairs, "ctd_pairs.csv")
  chem_csv <- csv(if (nrow(chem)) chem else tibble::tibble(nhanes_code = "", mesh_id = "", ctd_name = "", mesh_match = ""), "ctd_chemicals_used.csv")
  term_csv <- csv(if (nrow(terms)) terms else tibble::tibble(nhanes_code = "", pattern = "", relation = ""), "ctd_phenotype_terms_used.csv")
  with_ctes <- sprintf("WITH pairs AS (SELECT * FROM read_csv_auto('%s', all_varchar = true)),
       chem AS (SELECT * FROM read_csv_auto('%s', all_varchar = true)),
       terms AS (SELECT * FROM read_csv_auto('%s', all_varchar = true)),
       mesh AS (SELECT CAST(p.pair_id AS INTEGER) AS pair_id, p.ex_code, p.ph_code, c.mesh_id, c.ctd_name, c.mesh_match
                FROM pairs p JOIN chem c ON c.nhanes_code = p.ex_code),
       pt AS (SELECT CAST(p.pair_id AS INTEGER) AS pair_id, t.pattern, t.relation
              FROM pairs p JOIN terms t ON t.nhanes_code = p.ph_code)", pairs_csv, chem_csv, term_csv)

  # (1) disease links for the pair's own phenotype terms
  disease <- ctd_fetch("disease", paste0(with_ctes, sprintf("
    SELECT m.pair_id, m.mesh_id, m.ctd_name, d.disease_name, d.disease_id,
           COALESCE(d.direct_evidence, '') AS direct_evidence,
           TRY_CAST(d.inference_score AS DOUBLE) AS inference_score,
           COALESCE(d.inference_gene_symbol, '') AS inference_gene_symbol,
           COALESCE(d.pubmed_ids, '') AS pubmed_ids, t.relation
    FROM mesh m
    JOIN read_parquet('%s') d ON d.mesh_id = m.mesh_id
    JOIN pt t ON t.pair_id = m.pair_id AND lower(d.disease_name) LIKE t.pattern
    ORDER BY m.pair_id, (COALESCE(d.direct_evidence, '') = ''), inference_score DESC NULLS LAST", q(files[["disease"]]))), out_dir)

  # (2) what CTD holds on the chemical itself, whatever the phenotype
  chem_sql <- paste0(with_ctes, sprintf("
    , ids AS (SELECT DISTINCT mesh_id, ctd_name FROM mesh)
    SELECT i.mesh_id, i.ctd_name,
      (SELECT count(DISTINCT d.disease_name) FROM read_parquet('%1$s') d WHERE d.mesh_id = i.mesh_id AND COALESCE(d.direct_evidence, '') <> '') AS n_curated_diseases,
      (SELECT string_agg(x.disease_name, '; ') FROM (SELECT DISTINCT d.disease_name FROM read_parquet('%1$s') d WHERE d.mesh_id = i.mesh_id AND COALESCE(d.direct_evidence, '') <> '' ORDER BY d.disease_name LIMIT 5) x) AS top_curated_diseases
    FROM ids i ORDER BY i.mesh_id", q(files[["disease"]])))
  chem_ctx <- ctd_fetch("chemical", chem_sql, out_dir)

  genes <- if (file.exists(files[["gene"]])) ctd_fetch("gene", paste0(with_ctes, sprintf("
    , ids AS (SELECT DISTINCT mesh_id FROM mesh),
      g AS (SELECT g.mesh_id, g.gene_symbol, count(*) AS n FROM read_parquet('%s') g JOIN ids i ON i.mesh_id = g.mesh_id
            WHERE g.organism = 'Homo sapiens' GROUP BY 1, 2)
    SELECT mesh_id, count(*) AS n_genes, sum(n) AS n_interactions,
           string_agg(gene_symbol, '; ' ORDER BY n DESC) FILTER (WHERE rk <= 8) AS top_genes
    FROM (SELECT *, row_number() OVER (PARTITION BY mesh_id ORDER BY n DESC, gene_symbol) AS rk FROM g)
    GROUP BY mesh_id ORDER BY mesh_id", q(files[["gene"]]))), out_dir) else tibble()

  pathways <- if (file.exists(files[["pathway"]])) ctd_fetch("pathway", paste0(with_ctes, sprintf("
    , ids AS (SELECT DISTINCT mesh_id FROM mesh),
      p AS (SELECT p.mesh_id, p.pathway_name, TRY_CAST(p.corrected_p_value AS DOUBLE) AS q,
                   row_number() OVER (PARTITION BY p.mesh_id ORDER BY TRY_CAST(p.corrected_p_value AS DOUBLE)) AS rk
            FROM read_parquet('%s') p JOIN ids i ON i.mesh_id = p.mesh_id)
    SELECT mesh_id, count(*) FILTER (WHERE q < 0.05) AS n_pathways,
           string_agg(pathway_name, '; ' ORDER BY rk) FILTER (WHERE rk <= 5 AND q < 0.05) AS top_pathways
    FROM p GROUP BY mesh_id ORDER BY mesh_id", q(files[["pathway"]]))), out_dir) else tibble()

  mapped <- pairs |> dplyr::left_join(chem, by = c("ex_code" = "nhanes_code")) |>
    dplyr::mutate(has_terms = ph_code %in% terms$nhanes_code, not_chemical = ctd_not_chemical(ex_code))
  empty_pair <- tibble::tibble(pair_id = integer(), n_disease_records = integer(), n_curated = integer(), n_inferred = integer(),
                              n_related = integer(), curated_diseases = character(), curated_evidence = character(),
                              inferred_diseases = character(), max_inference_score = numeric(), inference_genes = character(),
                              n_pubmed = integer())
  per_pair <- if (nrow(disease)) {
    disease$curated <- disease$direct_evidence != ""
    disease |> dplyr::group_by(pair_id) |> dplyr::summarise(
      n_disease_records = dplyr::n(),
      n_curated = sum(curated & relation == "same"),
      n_inferred = sum(!curated & relation == "same"),
      n_related = sum(relation != "same"),
      curated_diseases = paste(utils::head(unique(disease_name[curated]), 5), collapse = "; "),
      curated_evidence = paste(sort(unique(direct_evidence[curated])), collapse = "; "),
      inferred_diseases = paste(utils::head(unique(disease_name[!curated]), 5), collapse = "; "),
      max_inference_score = suppressWarnings(max(c(-Inf, inference_score[!curated]), na.rm = TRUE)),
      inference_genes = paste(utils::head(unique(unlist(strsplit(paste(inference_gene_symbol[!curated], collapse = "|"), "[|]"))), 8), collapse = "; "),
      n_pubmed = dplyr::n_distinct(unlist(strsplit(paste(pubmed_ids[curated], collapse = "|"), "[|]"))),
      .groups = "drop")
  } else empty_pair

  out <- mapped |> dplyr::left_join(per_pair, by = "pair_id") |>
    dplyr::left_join(chem_ctx, by = c("mesh_id", "ctd_name")) |>
    dplyr::left_join(genes, by = "mesh_id") |> dplyr::left_join(pathways, by = "mesh_id") |>
    dplyr::mutate(
      dplyr::across(dplyr::any_of(c("n_disease_records", "n_curated", "n_inferred", "n_related", "n_pubmed", "n_genes", "n_interactions", "n_pathways", "n_curated_diseases")),
                    ~ dplyr::coalesce(as.integer(.x), 0L)),
      max_inference_score = ifelse(is.finite(max_inference_score), max_inference_score, NA_real_),
      ctd_link = dplyr::case_when(
        is.na(mesh_id) & !is.na(not_chemical) ~ paste0("not a chemical (", not_chemical, "), so CTD has nothing on it"),
        is.na(mesh_id) ~ "exposure not in the CTD chemical map",
        !has_terms ~ "no CTD disease term for this phenotype",
        n_curated > 0 ~ "curated chemical-disease link",
        n_inferred > 0 ~ "inferred link only (shared genes)",
        n_related > 0 ~ "link to a related disease only",
        TRUE ~ "no CTD link for this disease"),
      # Only the last three are informative absences; the first two mean CTD was not asked.
      ctd_can_answer = !is.na(mesh_id) & has_terms) |>
    # several NHANES variables can share one CTD chemical (a metabolite and its parent, two isomers):
    # their CTD rows are then the same evidence, not independent corroboration.
    dplyr::group_by(mesh_id) |> dplyr::mutate(shares_chemical_with = ifelse(is.na(mesh_id) | dplyr::n() < 2, NA_character_,
      vapply(seq_len(dplyr::n()), function(i) paste(ex_code[-i], collapse = "; "), ""))) |> dplyr::ungroup()
  write_table(out, out_dir, "ctd")
  write_table(disease, out_dir, "ctd_records")
  studio_log(sprintf("CTD: %d of %d hits have a curated chemical-disease link, %d could not be looked up",
                     sum(out$ctd_link == "curated chemical-disease link"), nrow(out), sum(!out$ctd_can_answer)))
  list(n_targets = nrow(out), n_curated = sum(out$ctd_link == "curated chemical-disease link"),
       n_inferred_only = sum(out$ctd_link == "inferred link only (shared genes)"),
       n_no_link = sum(out$ctd_link == "no CTD link for this disease"),
       n_cannot_answer = sum(!out$ctd_can_answer),
       exposures_not_mapped = unique(out$ex_code[is.na(out$mesh_id) & is.na(out$not_chemical)]),
       exposures_not_chemicals = unique(out$ex_code[!is.na(out$not_chemical)]),
       phenotypes_without_terms = unique(out$ph_code[!out$has_terms]),
       ctd_dir = basename(dir))
}
