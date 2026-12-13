####
fn_lines <- readLines("R/functions.R", warn = FALSE)

locate_pattern <- function(pat, label) {
  hits <- grep(pat, fn_lines, perl = TRUE)
  cat(sprintf("\n--- %s (%d hit%s) ---\n", label, length(hits), if (length(hits) == 1L) "" else "s"))
  if (length(hits) > 0L) {
    cat(sprintf("  L%-5d: %s\n", hits, trimws(fn_lines[hits])), sep = "")
  }
}

locate_pattern("^validate_input_schema\\s*<-",           "Stage 0: validate_input_schema()")
locate_pattern("^make_stage1_ontology_ls\\s*<-",         "Stage 1: make_stage1_ontology_ls()")
locate_pattern("^make_stage1_master_ls\\s*<-",           "Stage 1: make_stage1_master_ls()")
locate_pattern("Evaluation methods|Statistic_Type",      "Stage 1: Step 5 Statistic_Type fallback")
locate_pattern("Cost_Effectiveness_Status|\"Dominated\"", "All stages: qualitative CE status guards")
####
show_lines <- function(lines_chr, from_int, to_int, title_chr) {
  cat(sprintf("\n=== %s (L%d-L%d) ===\n", title_chr, from_int, to_int))
  idx <- seq.int(max(1L, from_int), min(length(lines_chr), to_int))
  cat(sprintf("%5d: %s\n", idx, lines_chr[idx]), sep = "")
}
#### NExt bit

# A. Check why pipe_repaired_ls gave identical KPIs
cat("names(raw_data_ls):", paste(names(raw_data_ls), collapse = ", "), "\n")
cat("Changed Results rows between raw and repaired:",
    sum(dplyr::coalesce(raw_data_ls$extended$Results, "") !=
          dplyr::coalesce(raw_data_repaired_ls$extended$Results, "")), "\n")

# Compare what actually entered pipe_repaired_ls for Paper 431
cat("\n--- pipe_repaired_ls Paper 431 extended Results (first 160 chars) ---\n")
p431_ext <- pipe_repaired_ls$updated_inputs_ls$extended %>%
  dplyr::filter(as.character(.data$paper_id) == "431") %>%
  dplyr::pull(.data$Results)
cat(stringr::str_sub(p431_ext, 1L, 160L), "\n")

cat("\n--- pipe_repaired_ls Stage 4 Implausible_Conversion rows ---\n")
pipe_repaired_ls$stage4_ls$conversion_audit_tb %>%
  dplyr::filter(.data$Audit_Status == "Implausible_Conversion") %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
    "Master_Orig_CE", "Ext_Matched_CE", "Audit_Status"
  ))) %>%
  print(width = Inf)

# B. Remaining line windows needed for exact non-destructive R/functions.R patch
show_lines(fn_lines, 8495, 8605, "make_stage1_ontology_ls()")
show_lines(fn_lines, 2610, 2675, "Qualitative status parser around L2648")

# Locate where make_he_pipeline_results_ls() calls validate_input_schema() and builds gate1
pipe_fn_ln <- grep("^make_he_pipeline_results_ls\\s*<-", fn_lines)[1L]
show_lines(fn_lines, pipe_fn_ln, pipe_fn_ln + 100L, "make_he_pipeline_results_ls() Stages 0-1")
# 1. Stage 1 Step 5 fallback & end of make_stage1_master_ls()
show_lines(fn_lines, 8180, 8205, "Stage 1 Step 5 fallback")
show_lines(fn_lines, 8450, 8494, "End of make_stage1_master_ls()")

# 2. make_stage1_ontology_ls() result_status_patterns_ls
ont_hit <- grep("result_status_patterns_ls", fn_lines)
if (length(ont_hit) > 0L) show_lines(fn_lines, ont_hit[1L] - 2L, ont_hit[1L] + 25L, "Ontology result_status_patterns_ls")

# 3. End of validate_input_schema()
end_val <- min(length(fn_lines), 13281L + 160L)
show_lines(fn_lines, 13281, end_val, "validate_input_schema()")

# 4. Qualitative status parser hits (check which ones parse text vs format output)
for (ln in c(177L, 293L, 509L, 2648L, 4492L)) {
  show_lines(fn_lines, ln - 6L, ln + 4L, paste0("Parser hit L", ln))
}
###
cfg_repaired_ls <- make_he_pipeline_config_ls(
  extraction_scope_chr         = "full",
  macro_cache_path_chr         = file.path(path_to_output_1L_chr, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls           = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb       = NULL,
  qa_overrides_tb              = NULL,
  study_meta_overrides_tb      = NULL
)

pipe_repaired_ls <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = cfg_repaired_ls,
  stop_after_stage_chr = "stage4_harmonise"
)

print(pipe_repaired_ls$stage4_ls$kpi_tb, width = Inf)
print(dplyr::count(pipe_repaired_ls$stage4_ls$conversion_audit_tb, .data$Audit_Status))
###
### More....
# Confirm corrupted raw_data_ls vs repaired raw_data_repaired_ls actually differ in Stage 4
pipe_corrupt_check <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = cfg_repaired_ls,
  stop_after_stage_chr = "stage4_harmonise"
)
print(dplyr::bind_rows(
  dplyr::mutate(pipe_corrupt_check$stage4_ls$kpi_tb, Dataset = "Corrupted_Raw"),
  dplyr::mutate(pipe_repaired_ls$stage4_ls$kpi_tb,   Dataset = "Repaired_37")
) %>% dplyr::relocate("Dataset"), width = Inf)
####
patch_he_functions_v2 <- function(
    in_file_chr  = "R/functions.R",
    out_file_chr = "R/functions_v2.R"
) {
  stopifnot(file.exists(in_file_chr))
  if (identical(
    tolower(normalizePath(in_file_chr,  winslash = "/", mustWork = TRUE)),
    tolower(normalizePath(out_file_chr, winslash = "/", mustWork = FALSE))
  )) {
    stop("Refusing to overwrite `in_file_chr`.", call. = FALSE)
  }
  
  txt <- paste(readLines(in_file_chr, warn = FALSE), collapse = "\n")
  
  replace_exact <- function(text, old, new, label, expected_n = 1L) {
    hits <- gregexpr(old, text, fixed = TRUE)[[1L]]
    n_found <- if (length(hits) == 1L && hits[[1L]] == -1L) 0L else length(hits)
    if (!is.null(expected_n) && n_found != expected_n) {
      stop(sprintf("Patch '%s' expected %d match(es), found %d.", label, expected_n, n_found), call. = FALSE)
    }
    message(sprintf("[OK] %-42s (%d replacement%s)", label, n_found, if (n_found == 1L) "" else "s"))
    gsub(old, new, text, fixed = TRUE)
  }
  
  sim_rx <- "\\\\bnon[- ]?inferior(?:ity)?\\\\b|no\\\\s+(?:statistically\\\\s+)?significant\\\\s+differences?|\\\\bcost[- ]?neutral\\\\b|\\\\bequivalen(?:t|ce)\\\\b"
  
  # 1. Propagate "Similar" across qualitative guards & HTML legend
  txt <- replace_exact(
    txt,
    'c("Dominant", "Dominated")',
    'c("Dominant", "Dominated", "Similar")',
    "Stage 2/4 Dominant/Dominated guards",
    expected_n = NULL
  )
  txt <- replace_exact(
    txt,
    'ce      = c("Numeric", "Dominant", "Dominated")',
    'ce      = c("Numeric", "Dominant", "Dominated", "Similar")',
    "Allowed CE status vector (L5124)",
    expected_n = 1L
  )
  txt <- replace_exact(
    txt,
    "(<span class='he-code'>Dominant</span>, <span class='he-code'>Dominated</span>)",
    "(<span class='he-code'>Dominant</span>, <span class='he-code'>Dominated</span>, <span class='he-code'>Similar</span>)",
    "HTML report status legend (L7730)",
    expected_n = 1L
  )
  
  # 2. Add "Similar" branches to qualitative parsers (after Dominant & Dominated)
  txt <- replace_exact(
    txt,
    '    if (stringr::str_detect(tl, "\\\\bdominated\\\\b")) {\n      return(list(val = NA_real_, status = "Dominated"))\n    }',
    paste0(
      '    if (stringr::str_detect(tl, "\\\\bdominated\\\\b")) {\n      return(list(val = NA_real_, status = "Dominated"))\n    }\n',
      '    if (stringr::str_detect(tl, "', sim_rx, '")) {\n      return(list(val = NA_real_, status = "Similar"))\n    }'
    ),
    "Parser L177 (tl)",
    expected_n = 1L
  )
  txt <- replace_exact(
    txt,
    '    } else if (stringr::str_detect(pre_low, "\\\\bdominated\\\\b")) {\n      pt_val <- NA_real_\n      pt_st  <- "Dominated"',
    paste0(
      '    } else if (stringr::str_detect(pre_low, "\\\\bdominated\\\\b")) {\n      pt_val <- NA_real_\n      pt_st  <- "Dominated"\n',
      '    } else if (stringr::str_detect(pre_low, "', sim_rx, '")) {\n      pt_val <- NA_real_\n      pt_st  <- "Similar"'
    ),
    "Parser L293 (pre_low)",
    expected_n = 1L
  )
  txt <- replace_exact(
    txt,
    '    if (stringr::str_detect(low_lead_chr, "\\\\bdominated\\\\b")) {\n      return(list(value = NA_real_, status = "Dominated"))\n    }',
    paste0(
      '    if (stringr::str_detect(low_lead_chr, "\\\\bdominated\\\\b")) {\n      return(list(value = NA_real_, status = "Dominated"))\n    }\n',
      '    if (stringr::str_detect(low_lead_chr, "', sim_rx, '")) {\n      return(list(value = NA_real_, status = "Similar"))\n    }'
    ),
    "Parser L509 (low_lead_chr)",
    expected_n = 1L
  )
  txt <- replace_exact(
    txt,
    '    if (stringr::str_detect(low_chr, "\\\\bdominated\\\\b")) {\n      return(list(val = NA_real_, status = "Dominated"))\n    }',
    paste0(
      '    if (stringr::str_detect(low_chr, "\\\\bdominated\\\\b")) {\n      return(list(val = NA_real_, status = "Dominated"))\n    }\n',
      '    if (stringr::str_detect(low_chr, "', sim_rx, '")) {\n      return(list(val = NA_real_, status = "Similar"))\n    }'
    ),
    "Parser L4492 (low_chr)",
    expected_n = 1L
  )
  
  # 3. Expand make_stage1_ontology_ls() Similar patterns (L8600)
  txt <- replace_exact(
    txt,
    'Similar   = c("no significant difference", "no significant differences", "non-inferior", "noninferior", "equivalent", "equivalence")',
    'Similar   = c("no significant difference", "no significant differences", "non-inferior", "noninferior", "equivalent", "equivalence", "cost-neutral", "cost neutral")',
    "Ontology Similar patterns (L8600)",
    expected_n = 1L
  )
  
  # 4. Broaden Stage 1 Step 5 Statistic_Type fallback (L8189-L8194)
  txt <- replace_exact(
    txt,
    paste(
      '      Statistic_Type         = dplyr::case_when(',
      '        is.na(.data$Statistic_Type) &',
      '          dplyr::coalesce(.data$`Evaluation methods`, "") == "CEA" &',
      '          dplyr::coalesce(.data$Final_Result_Status, "") == "Numeric" ~ "ICER",',
      '        TRUE ~ .data$Statistic_Type',
      '      )',
      sep = "\n"
    ),
    paste(
      '      Statistic_Type         = dplyr::case_when(',
      '        is.na(.data$Statistic_Type) &',
      '          dplyr::coalesce(.data$Final_Result_Status, "") %in% c("Numeric", "Dominant", "Dominated", "Similar") &',
      '          stringr::str_detect(stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")), "\\\\b(CUA|CEA)\\\\b") ~ "ICER",',
      '        is.na(.data$Statistic_Type) &',
      '          dplyr::coalesce(.data$Final_Result_Status, "") %in% c("Numeric", "Dominant", "Dominated", "Similar") &',
      '          stringr::str_detect(stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")), "\\\\b(CBA|ROI|BCR)\\\\b") ~ "BCR",',
      '        is.na(.data$Statistic_Type) &',
      '          dplyr::coalesce(.data$Final_Result_Status, "") %in% c("Numeric", "Dominant", "Dominated", "Similar") &',
      '          stringr::str_detect(stringr::str_to_upper(dplyr::coalesce(.data$`Evaluation methods`, "")), "\\\\b(CMA|CCA)\\\\b") ~ "Qualitative_CE",',
      '        TRUE ~ .data$Statistic_Type',
      '      )',
      sep = "\n"
    ),
    "Stage 1 Step 5 fallback (L8189-L8194)",
    expected_n = 1L
  )
  
  # 5. Attach dropped_papers_tb inside make_stage1_master_ls() (L8484-L8493)
  txt <- replace_exact(
    txt,
    paste(
      '  list(',
      '    master_tb        = reporting_master_tb,',
      '    ce_comparison_tb = ce_comparison_tb,',
      '    stage1_diag_ls   = list(',
      '      intervention_qa_tb = intervention_qa_tb,',
      '      link_failures_tb   = link_failures_tb,',
      '      cost_final_tb      = cost_final_tb,',
      '      outcome_final_tb   = outcome_final_tb',
      '    )',
      '  )',
      sep = "\n"
    ),
    paste(
      '  sum_ce_diag_cols <- grep("cost[- ]effectiveness|icer", names(sum_tb), ignore.case = TRUE, value = TRUE)',
      '  dropped_papers_tb <- sum_tb %>%',
      '    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%',
      '    dplyr::anti_join(',
      '      dplyr::distinct(reporting_master_tb, Paper_id = as.character(.data$Paper_id)),',
      '      by = "Paper_id"',
      '    ) %>%',
      '    dplyr::select(dplyr::any_of(c("Paper_id", "Lead author (Year)", "Evaluation methods", sum_ce_diag_cols))) %>%',
      '    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)',
      '',
      '  list(',
      '    master_tb        = reporting_master_tb,',
      '    ce_comparison_tb = ce_comparison_tb,',
      '    stage1_diag_ls   = list(',
      '      intervention_qa_tb = intervention_qa_tb,',
      '      link_failures_tb   = link_failures_tb,',
      '      cost_final_tb      = cost_final_tb,',
      '      outcome_final_tb   = outcome_final_tb,',
      '      dropped_papers_tb  = dropped_papers_tb',
      '    )',
      '  )',
      sep = "\n"
    ),
    "Stage 1 dropped_papers_tb diagnostic",
    expected_n = 1L
  )
  
  # 6. Warn in make_he_pipeline_results_ls() if any summary paper dropped in Stage 1
  txt <- replace_exact(
    txt,
    '  validation_tb <- validate_master_table(master_tb, config_ls$grain_cols_chr)',
    paste(
      '  validation_tb <- validate_master_table(master_tb, config_ls$grain_cols_chr)',
      '  if (!is.null(s1_ls$stage1_diag_ls$dropped_papers_tb) && nrow(s1_ls$stage1_diag_ls$dropped_papers_tb) > 0L) {',
      '    warning(',
      '      sprintf("Stage 1 dropped %d summary paper(s): %s. Inspect pipe_ls$review_gates$gate1_ontology_and_grain$stage1_diag_ls$dropped_papers_tb.",',
      '              nrow(s1_ls$stage1_diag_ls$dropped_papers_tb),',
      '              paste(s1_ls$stage1_diag_ls$dropped_papers_tb$Paper_id, collapse = ", ")),',
      '      call. = FALSE',
      '    )',
      '  }',
      sep = "\n"
    ),
    "Gate 1 dropped-paper warning hook",
    expected_n = 1L
  )
  
  # 7. Hook validate_cross_sheet_alignment() into validate_input_schema()
  txt <- replace_exact(
    txt,
    paste(
      'validate_input_schema <- function(',
      '    raw_data_ls,',
      '    extraction_scope_chr = c("full", "ce_only"),',
      '    contract_ls = make_he_input_contract_ls(extraction_scope_chr),',
      '    strict_lgl = TRUE',
      ') {',
      sep = "\n"
    ),
    paste(
      'validate_input_schema <- function(',
      '    raw_data_ls,',
      '    extraction_scope_chr = c("full", "ce_only"),',
      '    contract_ls = make_he_input_contract_ls(extraction_scope_chr),',
      '    strict_lgl = TRUE,',
      '    check_cross_sheet_lgl = TRUE,',
      '    stop_on_severe_shift_lgl = TRUE',
      ') {',
      sep = "\n"
    ),
    "validate_input_schema() signature",
    expected_n = 1L
  )
  
  txt <- replace_exact(
    txt,
    paste(
      '  n_missing_req <- sum(report_tb$Status %in% c("MISSING_REQUIRED", "Missing_Sheet"))',
      '  if (isTRUE(strict_lgl) && n_missing_req > 0L) {',
      '    print(dplyr::filter(report_tb, .data$Status %in% c("MISSING_REQUIRED", "Missing_Sheet")))',
      '    stop(sprintf("Input schema check failed (%s mode): %d required field(s) missing.", extraction_scope_chr, n_missing_req), call. = FALSE)',
      '  }',
      '  ',
      '  report_tb',
      '}',
      sep = "\n"
    ),
    paste(
      '  n_missing_req <- sum(report_tb$Status %in% c("MISSING_REQUIRED", "Missing_Sheet"))',
      '  if (isTRUE(strict_lgl) && n_missing_req > 0L) {',
      '    print(dplyr::filter(report_tb, .data$Status %in% c("MISSING_REQUIRED", "Missing_Sheet")))',
      '    stop(sprintf("Input schema check failed (%s mode): %d required field(s) missing.", extraction_scope_chr, n_missing_req), call. = FALSE)',
      '  }',
      '',
      '  if (isTRUE(check_cross_sheet_lgl) && !is.null(raw_data_ls$summary) && !is.null(raw_data_ls$extended) &&',
      '      exists("validate_cross_sheet_alignment", mode = "function")) {',
      '    cs_ls <- validate_cross_sheet_alignment(',
      '      summary_tb               = raw_data_ls$summary,',
      '      extended_tb              = raw_data_ls$extended,',
      '      schema_report_tb         = report_tb,',
      '      stop_on_severe_shift_lgl = isTRUE(strict_lgl) && isTRUE(stop_on_severe_shift_lgl)',
      '    )',
      '    report_tb <- dplyr::bind_rows(report_tb, cs_ls$report_rows_tb)',
      '    attr(report_tb, "cross_sheet_alignment_tb") <- cs_ls$detail_tb',
      '  }',
      '',
      '  report_tb',
      '}',
      sep = "\n"
    ),
    "validate_input_schema() cross-sheet hook",
    expected_n = 1L
  )
  
  # 8. Append standalone validate_cross_sheet_alignment() helper
  cs_helper_chr <- '
# =============================================================================
# Stage 0 Cross-Sheet Integrity Guard (Author, Price Year, Results Alignment)
# =============================================================================
validate_cross_sheet_alignment <- function(
    summary_tb,
    extended_tb,
    schema_report_tb         = NULL,
    stop_on_severe_shift_lgl = TRUE,
    severe_min_n_int         = 3L,
    severe_min_prop_dbl      = 0.15
) {
  resolve_col <- function(df, sheet_nm, canonical_chr, fallback_chr) {
    if (!is.null(schema_report_tb)) {
      hit <- schema_report_tb$Matched_Col[
        schema_report_tb$Sheet == sheet_nm &
          schema_report_tb$Canonical == canonical_chr &
          !is.na(schema_report_tb$Matched_Col)
      ]
      if (length(hit) > 0L && hit[[1L]] %in% names(df)) return(hit[[1L]])
    }
    cand <- intersect(fallback_chr, names(df))
    if (length(cand) > 0L) cand[[1L]] else NA_character_
  }

  s_id   <- resolve_col(summary_tb,  "summary",  "Paper_id",                      c("Paper_id", "paper_id"))
  e_id   <- resolve_col(extended_tb, "extended", "paper_id",                      c("paper_id", "Paper_id"))
  s_auth <- resolve_col(summary_tb,  "summary",  "Lead author (Year)",            c("Lead author (Year)", "Author_Year"))
  e_auth <- resolve_col(extended_tb, "extended", "Author_Year",                   c("Author_Year", "Lead author (Year)"))
  s_yr   <- resolve_col(summary_tb,  "summary",  "Year of pricing & Discounting", c("Year of pricing & Discounting", "Year_of_Pricing"))
  e_yr   <- resolve_col(extended_tb, "extended", "Year_of_Pricing",               c("Year_of_Pricing"))
  e_res  <- resolve_col(extended_tb, "extended", "Results",                       c("Results", "ICER_Text"))
  s_ce   <- grep("cost[- ]effectiveness|icer", names(summary_tb), ignore.case = TRUE, value = TRUE)[1L]

  if (is.na(s_id) || is.na(e_id)) {
    return(list(report_rows_tb = tibble::tibble(), detail_tb = tibble::tibble()))
  }

  get_col_chr <- function(df, col_nm) {
    if (!is.na(col_nm) && col_nm %in% names(df)) as.character(df[[col_nm]]) else rep(NA_character_, nrow(df))
  }

  sum_agg <- summary_tb %>%
    dplyr::mutate(.pid = as.character(.data[[s_id]])) %>%
    dplyr::group_by(.data$.pid) %>%
    dplyr::summarise(
      Sum_Author  = dplyr::first(stats::na.omit(get_col_chr(dplyr::pick(dplyr::everything()), s_auth))),
      Sum_Surname = stringr::str_to_lower(stringr::str_extract(.data$Sum_Author, "^[A-Za-z\'\\\\-]+")),
      Sum_PubYr   = stringr::str_extract(.data$Sum_Author, "(19|20)\\\\d{2}"),
      Sum_PriceYr = dplyr::first(stats::na.omit(stringr::str_extract(get_col_chr(dplyr::pick(dplyr::everything()), s_yr), "(19|20)\\\\d{2}"))),
      Sum_Text    = paste(stats::na.omit(c(
        get_col_chr(dplyr::pick(dplyr::everything()), intersect("Intervention description", names(summary_tb))[1L]),
        get_col_chr(dplyr::pick(dplyr::everything()), intersect("Comparator", names(summary_tb))[1L]),
        get_col_chr(dplyr::pick(dplyr::everything()), intersect("Outcomes", names(summary_tb))[1L]),
        get_col_chr(dplyr::pick(dplyr::everything()), s_ce)
      )), collapse = " "),
      .groups = "drop"
    ) %>%
    dplyr::rename(Paper_id = ".pid")

  ext_agg <- tibble::tibble(
    Paper_id    = as.character(extended_tb[[e_id]]),
    Ext_Author  = get_col_chr(extended_tb, e_auth),
    Ext_PriceYr = stringr::str_extract(get_col_chr(extended_tb, e_yr), "(19|20)\\\\d{2}"),
    Ext_Results = get_col_chr(extended_tb, e_res)
  ) %>%
    dplyr::mutate(
      Ext_Surname = stringr::str_to_lower(stringr::str_extract(.data$Ext_Author, "^[A-Za-z\'\\\\-]+")),
      Ext_PubYr   = stringr::str_extract(.data$Ext_Author, "(19|20)\\\\d{2}")
    ) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

  joined <- dplyr::inner_join(sum_agg, ext_agg, by = "Paper_id")
  n_p    <- nrow(joined)

  stop_toks <- c(
    "cost", "costs", "qaly", "qalys", "daly", "dalys", "icer", "dominant", "dominated",
    "incremental", "perspective", "health", "healthcare", "sector", "societal", "total",
    "intervention", "control", "usual", "care", "year", "years", "month", "months"
  )
  tok_fn <- function(x) {
    x <- stringr::str_to_lower(dplyr::coalesce(as.character(x), ""))
    nums  <- stringr::str_extract_all(stringr::str_remove_all(x, ","), "\\\\b\\\\d{2,}(?:\\\\.\\\\d+)?\\\\b")[[1L]]
    words <- stringr::str_extract_all(x, "\\\\b[a-z]{4,}\\\\b")[[1L]]
    setdiff(unique(c(words, nums)), stop_toks)
  }

  sum_toks_ls <- stats::setNames(lapply(joined$Sum_Text, tok_fn), joined$Paper_id)
  doc_freq    <- table(unlist(sum_toks_ls, use.names = FALSE))
  idf_score   <- function(a, b) {
    ov <- intersect(a, b)
    if (length(ov) == 0L) return(0)
    dfv <- as.numeric(doc_freq[ov]); dfv[is.na(dfv)] <- 1
    sum(log((n_p + 1) / dfv))
  }

  self_sc <- best_other_sc <- rep(NA_real_, n_p)
  best_other_pid <- rep(NA_character_, n_p)

  for (i in seq_len(n_p)) {
    rt <- tok_fn(joined$Ext_Results[[i]])
    if (length(rt) == 0L) next
    sc_vec <- vapply(sum_toks_ls, function(st) idf_score(rt, st), numeric(1L))
    pid    <- joined$Paper_id[[i]]
    self_sc[[i]] <- sc_vec[[pid]]
    other_vec    <- sc_vec[names(sc_vec) != pid]
    if (length(other_vec) > 0L) {
      best_other_pid[[i]] <- names(other_vec)[which.max(other_vec)]
      best_other_sc[[i]]  <- max(other_vec)
    }
  }

  res_norm <- stringr::str_squish(dplyr::coalesce(joined$Ext_Results, ""))
  dup_res  <- nzchar(res_norm) & (duplicated(res_norm) | duplicated(res_norm, fromLast = TRUE))

  detail_tb <- joined %>%
    dplyr::mutate(
      Author_Mismatch    = !is.na(.data$Sum_Surname) & !is.na(.data$Ext_Surname) &
        (.data$Sum_Surname != .data$Ext_Surname | .data$Sum_PubYr != .data$Ext_PubYr),
      PriceYr_Mismatch   = !is.na(.data$Sum_PriceYr) & !is.na(.data$Ext_PriceYr) &
        .data$Sum_PriceYr != .data$Ext_PriceYr,
      Duplicate_Results  = dup_res,
      Self_Token_Score   = round(self_sc, 1),
      Best_Other_Paper   = best_other_pid,
      Best_Other_Score   = round(best_other_sc, 1),
      Results_Misaligned = !is.na(self_sc) & !is.na(best_other_sc) & (best_other_sc >= self_sc + 4)
    ) %>%
    dplyr::select(
      "Paper_id", "Sum_Author", "Ext_Author", "Author_Mismatch",
      "Sum_PriceYr", "Ext_PriceYr", "PriceYr_Mismatch",
      "Duplicate_Results", "Self_Token_Score", "Best_Other_Paper",
      "Best_Other_Score", "Results_Misaligned"
    )

  n_auth <- sum(detail_tb$Author_Mismatch,    na.rm = TRUE)
  n_yr   <- sum(detail_tb$PriceYr_Mismatch,   na.rm = TRUE)
  n_dup  <- sum(detail_tb$Duplicate_Results,  na.rm = TRUE)
  n_mis  <- sum(detail_tb$Results_Misaligned, na.rm = TRUE)
  severe <- n_mis >= severe_min_n_int && (n_mis / max(1L, n_p)) >= severe_min_prop_dbl

  fmt_ids <- function(flag) {
    ids <- detail_tb$Paper_id[which(flag)]
    if (length(ids) == 0L) "All aligned" else paste(ids, collapse = ", ")
  }

  if (n_auth > 0L) warning("Stage 0 Author_Year mismatch on Paper_id(s): ", fmt_ids(detail_tb$Author_Mismatch), call. = FALSE)
  if (n_yr   > 0L) warning("Stage 0 Year_of_Pricing mismatch on Paper_id(s): ", fmt_ids(detail_tb$PriceYr_Mismatch), call. = FALSE)
  if (n_dup  > 0L) warning("Stage 0 duplicate extended$Results on Paper_id(s): ", fmt_ids(detail_tb$Duplicate_Results), call. = FALSE)

  if (isTRUE(stop_on_severe_shift_lgl) && severe) {
    stop(sprintf(
      "Stage 0 HALT: %d of %d papers (%.0f%%) show misaligned `extended$Results` text (suspected Excel partial-column sort/paste). First affected IDs: %s.",
      n_mis, n_p, 100 * n_mis / n_p,
      paste(head(detail_tb$Paper_id[which(detail_tb$Results_Misaligned)], 10L), collapse = ", ")
    ), call. = FALSE)
  }

  report_rows_tb <- tibble::tribble(
    ~Sheet,        ~Canonical,                   ~Required, ~Matched_Col,                            ~Status,
    "cross_sheet", "Author_Year_Parity",         FALSE,     fmt_ids(detail_tb$Author_Mismatch),      if (n_auth == 0L) "PASS" else "WARNING",
    "cross_sheet", "Year_of_Pricing_Parity",     FALSE,     fmt_ids(detail_tb$PriceYr_Mismatch),     if (n_yr   == 0L) "PASS" else "WARNING",
    "cross_sheet", "Duplicate_Extended_Results", FALSE,     fmt_ids(detail_tb$Duplicate_Results),    if (n_dup  == 0L) "PASS" else "WARNING",
    "cross_sheet", "Results_Content_Alignment",  TRUE,      fmt_ids(detail_tb$Results_Misaligned),   if (severe) "SEVERE_SHIFT" else if (n_mis == 0L) "PASS" else "WARNING"
  )

  list(report_rows_tb = report_rows_tb, detail_tb = detail_tb)
}
'

out_txt <- paste0(txt, "\n", cs_helper_chr)
writeLines(out_txt, con = out_file_chr, useBytes = FALSE)
parse(file = out_file_chr)
message("Successfully wrote and syntax-verified: ", out_file_chr)
invisible(out_file_chr)
}

patch_he_functions_v2("R/functions.R", "R/functions_v2.R")
####
v2_env <- new.env(parent = parent.env(.GlobalEnv))
sys.source("R/functions_v2.R", envir = v2_env)

# 1. Must HALT at Stage 0 on corrupted raw_data_ls
tryCatch(
  v2_env$validate_input_schema(raw_data_ls, extraction_scope_chr = "full", strict_lgl = TRUE),
  error = function(e) cat("Stage 0 guard triggered as expected:\n ", conditionMessage(e), "\n")
)

# 2. Must PASS on raw_data_repaired_ls and recover all 37 papers (including Paper 543)
cfg_v2_ls <- v2_env$make_he_pipeline_config_ls(
  extraction_scope_chr   = "full",
  macro_cache_path_chr   = file.path(path_to_output_1L_chr, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls     = v2_env$make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb = NULL,
  qa_overrides_tb        = NULL,
  study_meta_overrides_tb = NULL
)

pipe_v2_ls <- v2_env$make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = v2_env$make_stage1_master_ls,
  config_ls            = cfg_v2_ls,
  stop_after_stage_chr = "stage4_harmonise"
)

print(dplyr::filter(pipe_v2_ls$schema_report_tb, .data$Sheet == "cross_sheet"), width = Inf)
print(pipe_v2_ls$stage4_ls$kpi_tb, width = Inf)
pipe_v2_ls$stage4_ls$master_ci_tb %>%
  dplyr::filter(as.character(.data$Paper_id) == "543") %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Perspective", "Statistic_Type", "Cost_Effectiveness_Status",
    "Incremental_Cost", "Incremental_Outcome", "QA_Flags"
  ))) %>%
  print(width = Inf)
###
### Clean 37 paper audit
# 1. Stage 0 Results_Content_Alignment detail for the 5 warning papers
cat("\n=== 1. STAGE 0 ALIGNMENT WARNINGS ===\n")
attr(pipe_v2_ls$schema_report_tb, "cross_sheet_alignment_tb") %>%
  dplyr::filter(.data$Results_Misaligned | .data$Author_Mismatch) %>%
  print(width = Inf)

# 2. Paper 543 sanity check (verify Perspective and Incremental_Cost = 156)
cat("\n=== 2. PAPER 543 RAW TEXT ===\n")
s543 <- dplyr::filter(raw_data_repaired_ls$summary,  as.character(.data$Paper_id) == "543")
e543 <- dplyr::filter(raw_data_repaired_ls$extended, as.character(.data$paper_id) == "543")
cat("Summary Perspective:", s543$Perspective, "\n")
cat("Extended Results:\n", e543$Results, "\n")

# 3. Inspect the 5 Stage 4 Implausible_Conversion rows (with numeric comparison columns)
cat("\n=== 3. STAGE 4 IMPLAUSIBLE CONVERSIONS (REPAIRED BASELINE) ===\n")
pipe_v2_ls$stage4_ls$conversion_audit_tb %>%
  dplyr::filter(.data$Audit_Status == "Implausible_Conversion") %>%
  print(width = Inf)

# 4. Gate 1 Warning Queue & Gate 2 Flagged Audit breakdown
cat("\n=== 4. GATE 1 WARNING QUEUE ===\n")
print(pipe_v2_ls$review_gates$gate1_ontology_and_grain$warning_queue_tb, n = Inf, width = Inf)

cat("\n=== 5. GATE 2 QA SUMMARY & FLAGGED PAPERS ===\n")
print(pipe_v2_ls$review_gates$gate2_extraction_qa$qa_summary_tb, n = Inf, width = Inf)
pipe_v2_ls$review_gates$gate2_extraction_qa$flagged_audit_tb %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
    "Final_Intervention", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

####
finalize_functions_v2 <- function(v2_file_chr = "R/functions_v2.R") {
  stopifnot(file.exists(v2_file_chr))
  lines_chr <- readLines(v2_file_chr, warn = FALSE)
  
  # 1. Strip previous appended Stage 0 cross-sheet block (makes re-running idempotent)
  hdr_idx <- grep("^# Stage 0 Cross-Sheet Integrity Guard", lines_chr)
  if (length(hdr_idx) == 0L) {
    stop("Could not locate Stage 0 Cross-Sheet Integrity Guard block in ", v2_file_chr, call. = FALSE)
  }
  cut_idx <- hdr_idx[1L]
  if (cut_idx > 1L && grepl("^# =====", lines_chr[cut_idx - 1L])) {
    cut_idx <- cut_idx - 1L
  }
  base_lines <- lines_chr[seq_len(cut_idx - 1L)]
  
  # 2. Calibrated validate_cross_sheet_alignment()
  calibrated_cs_chr <- r"---(
# =============================================================================
# Stage 0 Cross-Sheet Integrity Guard (Author, Price Year, Results Alignment)
# =============================================================================
validate_cross_sheet_alignment <- function(
    summary_tb,
    extended_tb,
    schema_report_tb         = NULL,
    stop_on_severe_shift_lgl = TRUE,
    min_other_score_dbl      = 10,
    min_score_margin_dbl     = 6,
    severe_min_n_int         = 4L,
    severe_min_prop_dbl      = 0.25
) {
  resolve_col <- function(df, sheet_nm, canonical_chr, fallback_chr) {
    if (!is.null(schema_report_tb)) {
      hit <- schema_report_tb$Matched_Col[
        schema_report_tb$Sheet == sheet_nm &
          schema_report_tb$Canonical == canonical_chr &
          !is.na(schema_report_tb$Matched_Col)
      ]
      if (length(hit) > 0L && hit[[1L]] %in% names(df)) return(hit[[1L]])
    }
    cand <- intersect(fallback_chr, names(df))
    if (length(cand) > 0L) cand[[1L]] else NA_character_
  }

  s_id   <- resolve_col(summary_tb,  "summary",  "Paper_id",                      c("Paper_id", "paper_id"))
  e_id   <- resolve_col(extended_tb, "extended", "paper_id",                      c("paper_id", "Paper_id"))
  s_auth <- resolve_col(summary_tb,  "summary",  "Lead author (Year)",            c("Lead author (Year)", "Author_Year"))
  e_auth <- resolve_col(extended_tb, "extended", "Author_Year",                   c("Author_Year", "Lead author (Year)"))
  s_yr   <- resolve_col(summary_tb,  "summary",  "Year of pricing & Discounting", c("Year of pricing & Discounting", "Year_of_Pricing"))
  e_yr   <- resolve_col(extended_tb, "extended", "Year_of_Pricing",               c("Year_of_Pricing"))
  e_res  <- resolve_col(extended_tb, "extended", "Results",                       c("Results", "ICER_Text"))
  s_ce   <- grep("cost[- ]effectiveness|icer", names(summary_tb), ignore.case = TRUE, value = TRUE)

  if (is.na(s_id) || is.na(e_id)) {
    return(list(report_rows_tb = tibble::tibble(), detail_tb = tibble::tibble()))
  }

  get_col_chr <- function(df, col_nm) {
    if (!is.na(col_nm) && col_nm %in% names(df)) as.character(df[[col_nm]]) else rep(NA_character_, nrow(df))
  }

  sum_text_cols <- unique(c(
    intersect(c("Target population", "Intervention description", "Comparator", "Costs", "Outcomes", "Delivery settings"), names(summary_tb)),
    s_ce
  ))

  sum_agg <- summary_tb %>%
    dplyr::mutate(.pid = as.character(.data[[s_id]])) %>%
    dplyr::group_by(.data$.pid) %>%
    dplyr::summarise(
      Sum_Author  = dplyr::first(stats::na.omit(get_col_chr(dplyr::pick(dplyr::everything()), s_auth))),
      Sum_Surname = stringr::str_to_lower(stringr::str_extract(.data$Sum_Author, "^[A-Za-z'\\-]+")),
      Sum_PubYr   = stringr::str_extract(.data$Sum_Author, "(19|20)\\d{2}"),
      Sum_PriceYr = dplyr::first(stats::na.omit(stringr::str_extract(get_col_chr(dplyr::pick(dplyr::everything()), s_yr), "(19|20)\\d{2}"))),
      Sum_Text    = paste(stats::na.omit(unlist(dplyr::pick(dplyr::all_of(sum_text_cols)), use.names = FALSE)), collapse = " "),
      .groups     = "drop"
    ) %>%
    dplyr::rename(Paper_id = ".pid")

  ext_agg <- tibble::tibble(
    Paper_id    = as.character(extended_tb[[e_id]]),
    Ext_Author  = get_col_chr(extended_tb, e_auth),
    Ext_PriceYr = stringr::str_extract(get_col_chr(extended_tb, e_yr), "(19|20)\\d{2}"),
    Ext_Results = get_col_chr(extended_tb, e_res)
  ) %>%
    dplyr::mutate(
      Ext_Surname = stringr::str_to_lower(stringr::str_extract(.data$Ext_Author, "^[A-Za-z'\\-]+")),
      Ext_PubYr   = stringr::str_extract(.data$Ext_Author, "(19|20)\\d{2}")
    ) %>%
    dplyr::distinct(.data$Paper_id, .keep_all = TRUE)

  joined <- dplyr::inner_join(sum_agg, ext_agg, by = "Paper_id")
  n_p    <- nrow(joined)

  stop_toks <- c(
    "cost", "costs", "qaly", "qalys", "daly", "dalys", "icer", "dominant", "dominated",
    "incremental", "perspective", "health", "healthcare", "sector", "societal", "total",
    "intervention", "control", "usual", "care", "year", "years", "month", "months",
    "point", "points", "gained", "averted", "lower", "higher", "from", "with", "that",
    "this", "were", "mean", "difference", "differences", "statistically", "significant",
    "probability", "effective", "effectiveness", "bias", "corrected", "bootstrap", "group",
    "groups", "study", "model", "based", "analysis", "adults", "people", "patients",
    "reported", "both", "across", "between", "compared", "comparator", "table", "results",
    "abstract", "section", "follow", "base", "case", "provider", "system", "service", "services"
  )
  tok_fn <- function(x) {
    x <- stringr::str_to_lower(dplyr::coalesce(as.character(x), ""))
    nums  <- stringr::str_extract_all(stringr::str_remove_all(x, ","), "\\b\\d{2,}(?:\\.\\d+)?\\b")[[1L]]
    words <- stringr::str_extract_all(x, "\\b[a-z]{4,}\\b")[[1L]]
    setdiff(unique(c(words, nums)), stop_toks)
  }

  sum_toks_ls <- stats::setNames(lapply(joined$Sum_Text, tok_fn), joined$Paper_id)
  doc_freq    <- table(unlist(sum_toks_ls, use.names = FALSE))
  idf_score   <- function(a, b) {
    ov <- intersect(a, b)
    if (length(ov) == 0L) return(0)
    dfv <- as.numeric(doc_freq[ov]); dfv[is.na(dfv)] <- 1
    sum(log((n_p + 1) / dfv))
  }

  self_sc <- best_other_sc <- rep(NA_real_, n_p)
  best_other_pid <- rep(NA_character_, n_p)

  for (i in seq_len(n_p)) {
    rt <- tok_fn(joined$Ext_Results[[i]])
    if (length(rt) == 0L) next
    sc_vec <- vapply(sum_toks_ls, function(st) idf_score(rt, st), numeric(1L))
    pid    <- joined$Paper_id[[i]]
    self_sc[[i]] <- sc_vec[[pid]]
    other_vec    <- sc_vec[names(sc_vec) != pid]
    if (length(other_vec) > 0L) {
      best_other_pid[[i]] <- names(other_vec)[which.max(other_vec)]
      best_other_sc[[i]]  <- max(other_vec)
    }
  }

  res_norm <- stringr::str_squish(dplyr::coalesce(joined$Ext_Results, ""))
  dup_res  <- nzchar(res_norm) & (duplicated(res_norm) | duplicated(res_norm, fromLast = TRUE))

  detail_tb <- joined %>%
    dplyr::mutate(
      Author_Mismatch    = !is.na(.data$Sum_Surname) & !is.na(.data$Ext_Surname) &
        (.data$Sum_Surname != .data$Ext_Surname | .data$Sum_PubYr != .data$Ext_PubYr),
      PriceYr_Mismatch   = !is.na(.data$Sum_PriceYr) & !is.na(.data$Ext_PriceYr) &
        .data$Sum_PriceYr != .data$Ext_PriceYr,
      Duplicate_Results  = dup_res,
      Self_Token_Score   = round(self_sc, 1),
      Best_Other_Paper   = best_other_pid,
      Best_Other_Score   = round(best_other_sc, 1),
      Results_Misaligned = !is.na(self_sc) & !is.na(best_other_sc) &
        (best_other_sc >= min_other_score_dbl) &
        (best_other_sc >= self_sc + min_score_margin_dbl)
    ) %>%
    dplyr::select(
      "Paper_id", "Sum_Author", "Ext_Author", "Author_Mismatch",
      "Sum_PriceYr", "Ext_PriceYr", "PriceYr_Mismatch",
      "Duplicate_Results", "Self_Token_Score", "Best_Other_Paper",
      "Best_Other_Score", "Results_Misaligned"
    )

  n_auth <- sum(detail_tb$Author_Mismatch,    na.rm = TRUE)
  n_yr   <- sum(detail_tb$PriceYr_Mismatch,   na.rm = TRUE)
  n_dup  <- sum(detail_tb$Duplicate_Results,  na.rm = TRUE)
  n_mis  <- sum(detail_tb$Results_Misaligned, na.rm = TRUE)
  severe <- n_mis >= severe_min_n_int && (n_mis / max(1L, n_p)) >= severe_min_prop_dbl

  fmt_ids <- function(flag) {
    ids <- detail_tb$Paper_id[which(flag)]
    if (length(ids) == 0L) "All aligned" else paste(ids, collapse = ", ")
  }

  if (n_auth > 0L) warning("Stage 0 Author_Year mismatch on Paper_id(s): ", fmt_ids(detail_tb$Author_Mismatch), call. = FALSE)
  if (n_yr   > 0L) warning("Stage 0 Year_of_Pricing mismatch on Paper_id(s): ", fmt_ids(detail_tb$PriceYr_Mismatch), call. = FALSE)
  if (n_dup  > 0L) warning("Stage 0 duplicate extended$Results on Paper_id(s): ", fmt_ids(detail_tb$Duplicate_Results), call. = FALSE)

  if (isTRUE(stop_on_severe_shift_lgl) && severe) {
    stop(sprintf(
      "Stage 0 HALT: %d of %d papers (%.0f%%) show misaligned `extended$Results` text (suspected Excel partial-column sort/paste). First affected IDs: %s.",
      n_mis, n_p, 100 * n_mis / n_p,
      paste(head(detail_tb$Paper_id[which(detail_tb$Results_Misaligned)], 10L), collapse = ", ")
    ), call. = FALSE)
  }

  report_rows_tb <- tibble::tribble(
    ~Sheet,        ~Canonical,                   ~Required, ~Matched_Col,                            ~Status,
    "cross_sheet", "Author_Year_Parity",         FALSE,     fmt_ids(detail_tb$Author_Mismatch),      if (n_auth == 0L) "PASS" else "WARNING",
    "cross_sheet", "Year_of_Pricing_Parity",     FALSE,     fmt_ids(detail_tb$PriceYr_Mismatch),     if (n_yr   == 0L) "PASS" else "WARNING",
    "cross_sheet", "Duplicate_Extended_Results", FALSE,     fmt_ids(detail_tb$Duplicate_Results),    if (n_dup  == 0L) "PASS" else "WARNING",
    "cross_sheet", "Results_Content_Alignment",  TRUE,      fmt_ids(detail_tb$Results_Misaligned),   if (severe) "SEVERE_SHIFT" else if (n_mis == 0L) "PASS" else "WARNING"
  )

  list(report_rows_tb = report_rows_tb, detail_tb = detail_tb)
}
)---"

# 3. Append check_extended_column_boundary() if not already present
boundary_helper_chr <- if (!any(grepl("^check_extended_column_boundary\\s*<-", base_lines))) {
  r"---(
check_extended_column_boundary <- function(summary_tb, extended_tb) {
  pairs_ls <- list(
    list(ext = "Cost_Components",      sum = "Costs"),
    list(ext = "Consequence_Measures", sum = "Outcomes"),
    list(ext = "Intervention_Type",    sum = "Intervention description"),
    list(ext = "Comparator",           sum = "Comparator"),
    list(ext = "Setting",              sum = "Delivery settings")
  )
  tok <- function(x) {
    x <- stringr::str_to_lower(dplyr::coalesce(as.character(x), ""))
    setdiff(unique(stringr::str_extract_all(x, "\\b[a-z]{4,}\\b")[[1L]]),
            c("with", "from", "that", "this", "care", "cost", "costs", "health", "mental", "setting"))
  }
  sum_agg <- summary_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(dplyr::across(dplyr::everything(), ~ paste(unique(stats::na.omit(as.character(.x))), collapse = " ")), .groups = "drop")

  dplyr::bind_rows(lapply(pairs_ls, function(p) {
    if (!p$ext %in% names(extended_tb) || !p$sum %in% names(sum_agg)) return(NULL)
    joined <- dplyr::inner_join(
      dplyr::transmute(extended_tb, Paper_id = as.character(.data$paper_id), Ext_Val = .data[[p$ext]]),
      dplyr::transmute(sum_agg, Paper_id = .data$Paper_id, Sum_Val = .data[[p$sum]]),
      by = "Paper_id"
    )
    sum_toks <- stats::setNames(lapply(joined$Sum_Val, tok), joined$Paper_id)
    res <- vapply(seq_len(nrow(joined)), function(i) {
      et <- tok(joined$Ext_Val[[i]])
      if (length(et) == 0L) return(NA_real_)
      scores <- vapply(sum_toks, function(st) length(intersect(et, st)), integer(1L))
      self_s <- scores[[joined$Paper_id[[i]]]]
      max_other <- max(scores[names(scores) != joined$Paper_id[[i]]])
      as.numeric(self_s >= max_other && self_s > 0L)
    }, numeric(1L))
    tibble::tibble(
      Col_Idx       = match(p$ext, names(extended_tb)),
      Extended_Col  = p$ext,
      Summary_Col   = p$sum,
      Self_Best_Pct = round(100 * mean(res, na.rm = TRUE), 1)
    )
  }))
}
)---"
} else {
  ""
}

out_chr <- paste(c(paste(base_lines, collapse = "\n"), calibrated_cs_chr, boundary_helper_chr), collapse = "\n")
writeLines(out_chr, con = v2_file_chr, useBytes = FALSE)
parse(file = v2_file_chr)
message("Updated and syntax-verified: ", v2_file_chr)
invisible(v2_file_chr)
}

finalize_functions_v2("R/functions_v2.R")
####
v2_env <- new.env(parent = parent.env(.GlobalEnv))
sys.source("R/functions_v2.R", envir = v2_env)

# Check 1: Must STILL halt on corrupted raw_data_ls
tryCatch(
  v2_env$validate_input_schema(raw_data_ls, extraction_scope_chr = "full", strict_lgl = TRUE),
  error = function(e) cat("[PASS] Corrupted workbook halted:\n ", conditionMessage(e), "\n")
)

# Check 2: Must PASS cleanly on raw_data_repaired_ls (expect Results_Content_Alignment = PASS)
rep_check <- v2_env$validate_input_schema(raw_data_repaired_ls, extraction_scope_chr = "full", strict_lgl = TRUE)
print(dplyr::filter(rep_check, .data$Sheet == "cross_sheet"), width = Inf)

###
# 1. Back up v1 and promote v2
file.copy("R/functions.R", "R/functions_deprecated_backup.R", overwrite = TRUE)
file.copy("R/functions_v2.R", "R/functions.R", overwrite = TRUE)
rm(v2_env)

# 2. Reload promoted functions
source("R/functions.R")

# 3. Run clean 37-paper baseline on the temporarily realigned extended table
config_ls <- make_he_pipeline_config_ls(
  extraction_scope_chr    = "full",
  macro_cache_path_chr    = file.path(path_to_output_1L_chr, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls      = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb  = NULL,
  qa_overrides_tb         = NULL,
  study_meta_overrides_tb = NULL
)

pipe_ls <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = config_ls,
  stop_after_stage_chr = "stage4_harmonise"
)

# Confirm promoted baseline KPIs
print(dplyr::filter(pipe_ls$schema_report_tb, .data$Sheet == "cross_sheet"), width = Inf)
print(pipe_ls$stage4_ls$kpi_tb, width = Inf)
