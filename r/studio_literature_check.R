# Reverse lookup: start from the literature, not from this study's hits.
#
# The evidence step only looks up associations that passed a filter, so a
# published finding this scan contradicts - or finds nothing for - is never
# looked up at all. This step turns that round: it takes every exposure the
# Evidence Atlas literature studied against this study's anchor, finds the
# NHANES variable that measures it, and reports what the scan says, nulls
# included. A null here is a result, not a gap, which is exactly what a
# formulaic single-factor paper never shows.

STUDIO_LITERATURE_CHECK_VERSION <- 1L

# NHANES codes that measure a literature entity: a shared ontology curie, or a
# hand row in evidence_entity_map.csv read backwards.
reverse_entity_map <- function() {
  map_csv <- file.path(getOption("exwas_studio.engine_dir", "."), "evidence_entity_map.csv")
  if (!file.exists(map_csv)) return(tibble::tibble(nhanes_code = character(), entity_id = character(), relation = character(), note = character()))
  tab <- utils::read.csv(map_csv, stringsAsFactors = FALSE, colClasses = "character")
  if (!"relation" %in% names(tab)) tab$relation <- "same"
  tab$relation[is.na(tab$relation) | tab$relation == ""] <- "same"
  if (!"note" %in% names(tab)) tab$note <- ""
  tibble::as_tibble(tab)
}

# How the scan's own number compares with what the paper reported.
literature_verdict <- function(scan_p, scan_estimate, published_direction, alpha = 0.05) {
  dplyr::case_when(
    is.na(scan_p) ~ "not estimated in this study",
    !published_direction %in% c("positive", "negative") ~ dplyr::if_else(scan_p < alpha, "this scan finds an association where the paper reported none", "both null"),
    scan_p >= alpha & sign(scan_estimate) == dplyr::if_else(published_direction == "positive", 1, -1) ~ "null in this scan (point estimate in the same direction)",
    scan_p >= alpha ~ "null in this scan (point estimate in the opposite direction)",
    sign(scan_estimate) == dplyr::if_else(published_direction == "positive", 1, -1) ~ "same direction",
    TRUE ~ "opposite direction")
}

studio_literature_check <- function(params, out_dir, source_dir, nhanes_db) {
  pq <- Sys.getenv("EXWAS_STUDIO_EVIDENCE_DIR")
  ent_file <- file.path(pq, "atlas_entities.parquet"); ass_file <- file.path(pq, "atlas_associations.parquet")
  if (!file.exists(ass_file)) stop("Evidence atlas parquet not found in ", pq, ". Build it with exposomeql's `npm run atlas-etl` or set EXWAS_STUDIO_EVIDENCE_DIR.")
  anchor <- params$anchor
  anchor_type <- params$anchor_type
  if (anchor_type != "phenotype") stop("the literature check starts from an anchor phenotype; this study is anchored on an exposure")
  meta <- tibble::as_tibble(jsonlite::read_json(file.path(source_dir, "output", "meta.json"), simplifyVector = TRUE))
  model <- if (is.null(params$model)) 6 else params$model
  alpha <- if (is.null(params$alpha)) 0.05 else as.numeric(params$alpha)
  include_nhanes_papers <- isTRUE(params$include_nhanes_papers)
  use_related <- !isFALSE(params$related_outcomes)
  scan <- meta |> dplyr::filter(model_number == model)
  if (nrow(scan) == 0) stop("the source step has no results for model ", model)

  emap <- reverse_entity_map()
  if (!use_related) emap <- emap[emap$relation == "same", , drop = FALSE]
  map_csv <- file.path(out_dir, "entity_map_used.csv"); utils::write.csv(emap, map_csv, row.names = FALSE)
  anchor_csv <- file.path(out_dir, "anchor.csv"); utils::write.csv(tibble::tibble(nhanes_code = anchor), anchor_csv, row.names = FALSE)
  q <- function(x) gsub("'", "''", normalizePath(x, mustWork = FALSE))

  # Which literature phenotype entities stand for this study's phenotype, and
  # which NHANES codes stand for each literature exposure (the map backwards).
  sql <- sprintf("
    WITH anchor AS (SELECT * FROM read_csv_auto('%1$s', all_varchar = true)),
         emap AS (SELECT * FROM read_csv_auto('%2$s', all_varchar = true)),
         ent AS (SELECT entity_id, kind, label, ontology_curie FROM read_parquet('%3$s')),
         a AS (SELECT * FROM read_parquet('%4$s') WHERE evidence_source = 'literature'),
         phids AS (
           SELECT e.entity_id, e.ontology_curie AS curie, 'same' AS relation FROM anchor p JOIN ent e ON e.entity_id = 'ATO-' || p.nhanes_code
           UNION SELECT m.entity_id, e.ontology_curie, m.relation FROM anchor p JOIN emap m ON m.nhanes_code = p.nhanes_code LEFT JOIN ent e ON e.entity_id = m.entity_id),
         ex_codes AS (
           SELECT e.entity_id, SUBSTR(e.entity_id, 5) AS nhanes_code FROM ent e WHERE e.entity_id LIKE 'ATX-%%'
           UNION SELECT m.entity_id, m.nhanes_code FROM emap m WHERE m.entity_id LIKE 'EAX-%%'
           UNION SELECT x.entity_id, SUBSTR(n.entity_id, 5) FROM ent x JOIN ent n ON n.ontology_curie = x.ontology_curie
             WHERE x.entity_id LIKE 'EAX-%%' AND n.entity_id LIKE 'ATX-%%' AND x.ontology_curie IS NOT NULL)
    SELECT a.assoc_id, a.exposure_id, a.exposure, a.phenotype_id, a.phenotype, a.metric, a.estimate, a.ci_lower, a.ci_upper,
           a.direction, a.passed_fdr, a.paper_id, a.citation, a.doi, a.year, a.cohort, a.cohort_kind, a.nhanes_based,
           y.relation AS phenotype_relation,
           string_agg(DISTINCT c.nhanes_code, ';') AS nhanes_codes
    FROM a
    JOIN phids y ON (a.phenotype_id = y.entity_id OR (y.curie IS NOT NULL AND a.phenotype_curie = y.curie))
    LEFT JOIN ex_codes c ON c.entity_id = a.exposure_id
    GROUP BY ALL ORDER BY a.year DESC, a.assoc_id", q(anchor_csv), q(map_csv), q(ent_file), q(ass_file))
  writeLines(c(sql, ";"), file.path(out_dir, "literature_check_query.sql"))
  lit <- evidence_query(sql, file.path(out_dir, "literature_raw.csv"))
  if (nrow(lit) == 0) {
    write_table(tibble::tibble(), out_dir, "literature_check")
    write_run_info(out_dir, params, list(source_step = basename(source_dir), evidence_dir = basename(pq), n_published = 0L,
                                         note = paste0("the atlas literature holds no studies of ", anchor, "; nothing to check")))
    return(invisible(NULL))
  }
  lit$nhanes_based <- as.logical(lit$nhanes_based)
  if (!include_nhanes_papers) lit <- lit |> dplyr::filter(!nhanes_based)
  lit$nhanes_codes[is.na(lit$nhanes_codes)] <- ""

  # One row per published finding and NHANES code that measures its exposure.
  codes <- strsplit(lit$nhanes_codes, ";")
  codes <- lapply(codes, function(x) if (!length(x)) NA_character_ else x)
  rows <- lit[rep(seq_len(nrow(lit)), lengths(codes)), , drop = FALSE]
  rows$code <- unlist(codes, use.names = FALSE)
  rows$code[!is.na(rows$code) & rows$code == ""] <- NA_character_
  rows <- tibble::as_tibble(rows)

  scan_cols <- intersect(c("exposure", "estimate", "std_error", "p_value", "p_fdr", "k", "n_total"), names(scan))
  scan_small <- scan |> dplyr::select(dplyr::all_of(scan_cols))
  names(scan_small) <- paste0("scan_", names(scan_small))
  scan_small <- scan_small |> dplyr::rename(code = scan_exposure) |> dplyr::distinct(code, .keep_all = TRUE)
  rows <- rows |> dplyr::left_join(scan_small, by = "code")
  for (v in c("scan_k", "scan_n_total", "scan_p_fdr", "scan_std_error")) if (!v %in% names(rows)) rows[[v]] <- NA_real_
  rows <- rows |>
    dplyr::mutate(
      measured_in_this_study = !is.na(code),
      estimated_in_this_study = !is.na(scan_p_value),
      scan_direction = dplyr::case_when(is.na(scan_p_value) ~ NA_character_, scan_p_value >= alpha ~ "null", scan_estimate > 0 ~ "positive", TRUE ~ "negative"),
      verdict = dplyr::case_when(
        !measured_in_this_study ~ "no NHANES variable measures this exposure",
        !estimated_in_this_study ~ "not estimated in this study",
        TRUE ~ literature_verdict(scan_p_value, scan_estimate, direction, alpha)),
      passes_fdr_here = !is.na(scan_p_fdr) & scan_p_fdr < 0.05)

  # One published finding can be measured by more than one NHANES variable (PFOA
  # is LBXPFOA in 2003-2012 and LBXNFOA in 2015-2020). Report one verdict per
  # published finding, taken from the best-measured variable - the one resting on
  # the most cycles - and keep the others beside it, so a single finding can never
  # appear in two contradictory buckets at once.
  per_variable <- rows |> dplyr::transmute(
    assoc_id, paper_id, published_exposure = exposure, nhanes_code = code,
    nhanes_estimate = scan_estimate, nhanes_p_value = scan_p_value, nhanes_p_fdr = scan_p_fdr,
    nhanes_k = scan_k, estimated_in_this_study, verdict)
  write_table(per_variable, out_dir, "literature_check_variables")
  rows <- rows |>
    dplyr::group_by(assoc_id) |>
    dplyr::mutate(
      n_variables = dplyr::n(),
      other_variables = vapply(seq_len(n_variables[1]), function(i) {
        j <- setdiff(seq_len(n_variables[1]), i)
        if (!length(j)) return(NA_character_)
        paste(sprintf("%s (estimate %.4g, p %.3g%s)", code[j], scan_estimate[j], scan_p_value[j],
                      ifelse(is.na(scan_k[j]), "", sprintf(", k %d", as.integer(scan_k[j])))), collapse = "; ")
      }, character(1)),
      # best measured = most cycles, then most participants, then by code, so the
      # choice never depends on which variable happens to be significant
      rank = order(order(-dplyr::coalesce(as.numeric(scan_k), -1), -dplyr::coalesce(as.numeric(scan_n_total), -1), code))) |>
    dplyr::ungroup() |>
    dplyr::filter(rank == 1) |>
    dplyr::select(-rank)

  out <- rows |> dplyr::transmute(
    assoc_id, paper_id, citation, doi, year, cohort, cohort_kind, nhanes_based,
    published_exposure = exposure, published_exposure_id = exposure_id,
    published_phenotype = phenotype, published_phenotype_id = phenotype_id, phenotype_relation,
    published_direction = direction, published_metric = metric, published_estimate = estimate,
    published_ci_lower = ci_lower, published_ci_upper = ci_upper, published_passed_fdr = passed_fdr,
    nhanes_code = code, nhanes_estimate = scan_estimate, nhanes_std_error = scan_std_error,
    nhanes_p_value = scan_p_value, nhanes_p_fdr = scan_p_fdr,
    nhanes_k = scan_k, nhanes_n = scan_n_total,
    measured_in_this_study, estimated_in_this_study, scan_direction, passes_fdr_here, verdict,
    n_nhanes_variables = n_variables, other_nhanes_variables = other_variables)
  write_table(out, out_dir, "literature_check")

  checked <- out |> dplyr::filter(estimated_in_this_study)
  summary <- list(
    anchor = anchor, model = model, alpha = alpha,
    related_outcomes = use_related, nhanes_papers_included = include_nhanes_papers,
    n_published_findings = nrow(out), n_papers = length(unique(out$paper_id)),
    n_published_exposures = length(unique(out$published_exposure_id)),
    n_checked = nrow(checked),
    n_same_direction = sum(checked$verdict == "same direction"),
    n_opposite_direction = sum(checked$verdict == "opposite direction"),
    n_null_here = sum(startsWith(checked$verdict, "null in this scan")),
    n_not_measured = sum(!out$measured_in_this_study),
    n_not_estimated = sum(out$measured_in_this_study & !out$estimated_in_this_study),
    stats_version = STUDIO_LITERATURE_CHECK_VERSION,
    note = paste("Published findings for this phenotype, checked against this study's own estimates for the same exposure.",
                 "A null here does not refute the paper: populations, exposure contrasts and covariates differ, and a NHANES",
                 "cross-section cannot see what a cohort with higher exposure can. It does say what these data show.",
                 "One row per published finding; where more than one NHANES variable measures the same exposure (different",
                 "cycles use different codes), the verdict is the best-measured one and the others are listed beside it.",
                 "Read cohort_kind before weighing a record: some are reviews, not single cohorts."))
  write_run_info(out_dir, params, c(list(source_step = basename(source_dir), evidence_dir = basename(pq)), summary))
  invisible(out)
}
