# =============================================================================
# HE Analysis Pipeline — Production Runner (3-Object Architecture)
# Workspace objects produced: raw_data_ls, config_ls, pipe_ls
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  # library(stringr)
  # library(purrr)
  # library(tibble)
  # library(readr)
  # library(readxl)
  library(rlang)
})

source("Private/Paths.R") # Get path information

# -----------------------------------------------------------------------------
# 0. RUN SETTINGS (Edit per data cut)
# -----------------------------------------------------------------------------
.run_opts <- list(
  # Mode: "full" (summary + extended Costs/Outcomes/CE) or "ce_only" (summary CE only)
  extraction_scope_chr      = "full",
  
  # Stop gate: "stage0_schema", "stage1_master", "stage2_extract",
  #            "stage3_pricing", "stage4_harmonise", or "stage5_export"
  stop_after_stage_chr      = "stage5_export",
  
  # Paths
  functions_path_chr        = "R/functions.R",
  output_dir_chr            = path_to_output_1L_chr,
  overrides_dir_chr         = path_to_input_1L_chr,
  macro_cache_path_chr      = paste0(path_to_output_1L_chr,"/macro_index_2024_snapshot.rds"),
  refresh_macro_cache_lgl   = FALSE,
  html_filename_chr         = "visual_compare_interactive.html",
  open_browser_lgl          = FALSE,
  export_outputs_lgl        = TRUE,
  
  # Input workbook / sheet definitions (supports .xlsx, .xls, or .csv)
  summary_file_chr          = paste0(path_to_input_1L_chr,"/",file_names_ls$summary),
  summary_sheet_chr         = 1L,             # sheet name or index (ignored for .csv)
  extended_file_chr         = paste0(path_to_input_1L_chr,"/",file_names_ls$extended), # set NULL if absent in ce_only
  extended_sheet_chr        = 1L,
  
  # Target harmonisation currency & price year
  target_country_chr        = "Australia",
  target_currency_chr       = "AUD",
  target_price_year_int     = 2024L,
  adjust_unconverted_ce_lgl = FALSE,
  
  # Optional corpus-specific Stage 1 outcome grammar IDs (set empty lists on new cuts)
  outcome_grammar_paper_ids_ls = list(
    Embedded_CE_Tuple      = c("551"),
    Clinical_Outcome_Table = c("538"),
    ICER_Only              = c("440"),
    Narrative              = c("543", "598"),
    Non_Standard_Outcome   = c("571")
  )
)

source(.run_opts$functions_path_chr)

# -----------------------------------------------------------------------------
# 1. OBJECT 1: raw_data_ls (Ingest Summary + Optional Extended Sheets)
# -----------------------------------------------------------------------------
raw_data_ls <- local({
  read_table_auto <- function(path_chr, sheet = 1L) {
    if (is.null(path_chr) || !nzchar(path_chr)) return(NULL)
    if (!file.exists(path_chr)) {
      stop("Input file not found: ", path_chr, call. = FALSE)
    }
    ext <- tolower(tools::file_ext(path_chr))
    if (ext %in% c("xlsx", "xls")) {
      readxl::read_excel(path_chr, sheet = sheet)
    } else if (ext == "csv") {
      readr::read_csv(path_chr, show_col_types = FALSE, na = c("", "NA", "N/A"))
    } else {
      stop("Unsupported input extension '.", ext, "' for: ", path_chr, call. = FALSE)
    }
  }
  
  sum_tb <- read_table_auto(.run_opts$summary_file_chr, .run_opts$summary_sheet_chr)
  
  ext_tb <- if (!is.null(.run_opts$extended_file_chr) && file.exists(.run_opts$extended_file_chr)) {
    read_table_auto(.run_opts$extended_file_chr, .run_opts$extended_sheet_chr)
  } else if (identical(.run_opts$extraction_scope_chr, "full")) {
    stop("`extended_file_chr` is required when extraction_scope_chr = 'full'.", call. = FALSE)
  } else {
    NULL
  }
  
  out <- list(summary = sum_tb)
  if (!is.null(ext_tb)) out$extended <- ext_tb
  out
})

# -----------------------------------------------------------------------------
# 2. OBJECT 2: config_ls (Load Optional CSV Overrides + Assemble Config)
# -----------------------------------------------------------------------------
config_ls <- local({
  read_override_csv <- function(filename_chr, numeric_cols_chr = character()) {
    fp <- file.path(.run_opts$overrides_dir_chr, filename_chr)
    if (!file.exists(fp)) return(NULL)
    
    tb <- readr::read_csv(
      fp,
      col_types      = readr::cols(.default = readr::col_character()),
      na             = c("", "NA", "N/A"),
      show_col_types = FALSE
    )
    if (nrow(tb) == 0L) return(NULL)
    
    for (col_nm in intersect(numeric_cols_chr, names(tb))) {
      tb[[col_nm]] <- suppressWarnings(as.numeric(tb[[col_nm]]))
    }
    if ("Source_Price_Year" %in% names(tb)) {
      tb$Source_Price_Year <- suppressWarnings(as.integer(tb$Source_Price_Year))
    }
    if ("Year" %in% names(tb)) {
      tb$Year <- suppressWarnings(as.integer(tb$Year))
    }
    tb
  }
  
  # Use project helper if present; otherwise load individual CSVs safely
  overrides_ls <- if (exists("get_he_overrides_ls", mode = "function") &&
                      dir.exists(.run_opts$overrides_dir_chr)) {
    tryCatch(
      get_he_overrides_ls(overrides_dir_chr = .run_opts$overrides_dir_chr),
      error = function(e) NULL
    )
  } else {
    NULL
  }
  
  ce_src_ov_tb <- overrides_ls$ce_source_overrides_tb %||%
    read_override_csv("ce_source_overrides.csv")
  
  qa_ov_tb <- overrides_ls$qa_overrides_tb %||%
    read_override_csv(
      "qa_overrides.csv",
      numeric_cols_chr = c("Override_Value", "Override_CI_Low", "Override_CI_High")
    )
  
  meta_ov_tb <- overrides_ls$study_meta_overrides_tb %||%
    read_override_csv("study_meta_overrides.csv")
  
  health_ov_tb <- overrides_ls$custom_health_overrides_tb %||%
    read_override_csv("custom_health_overrides.csv", numeric_cols_chr = c("Health_CPI"))
  
  stage1_ont_ls <- if (identical(.run_opts$extraction_scope_chr, "full")) {
    make_stage1_ontology_ls(
      outcome_grammar_paper_ids_ls = .run_opts$outcome_grammar_paper_ids_ls
    )
  } else {
    make_stage1_ontology_ls()
  }
  
  make_he_pipeline_config_ls(
    extraction_scope_chr       = .run_opts$extraction_scope_chr,
    target_country_chr         = .run_opts$target_country_chr,
    target_currency_chr        = .run_opts$target_currency_chr,
    target_price_year_int      = .run_opts$target_price_year_int,
    adjust_unconverted_ce_lgl  = .run_opts$adjust_unconverted_ce_lgl,
    macro_cache_path_chr       = .run_opts$macro_cache_path_chr,
    refresh_macro_cache_lgl    = .run_opts$refresh_macro_cache_lgl,
    stage1_ontology_ls         = stage1_ont_ls,
    ce_source_overrides_tb     = ce_src_ov_tb,
    qa_overrides_tb            = qa_ov_tb,
    study_meta_overrides_tb    = meta_ov_tb,
    custom_health_overrides_tb = health_ov_tb
  )
})

# -----------------------------------------------------------------------------
# 3. OBJECT 3: pipe_ls (Execute Gated Pipeline Stages 0 -> stop_after_stage_chr)
# -----------------------------------------------------------------------------
if (!dir.exists(.run_opts$output_dir_chr)) {
  dir.create(.run_opts$output_dir_chr, recursive = TRUE, showWarnings = FALSE)
}

pipe_ls <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = config_ls,
  stop_after_stage_chr = .run_opts$stop_after_stage_chr,
  html_out_path_chr    = if (identical(.run_opts$stop_after_stage_chr, "stage5_export")) {
    file.path(.run_opts$output_dir_chr, .run_opts$html_filename_chr)
  } else {
    NULL
  },
  open_browser_lgl     = .run_opts$open_browser_lgl
)

# -----------------------------------------------------------------------------
# 4. GATE INSPECTION SUMMARY
# -----------------------------------------------------------------------------
local({
  cat("\n=== STAGE 0: INPUT SCHEMA REPORT ===\n")
  print(pipe_ls$schema_report_tb, n = Inf)
  
  if (!is.null(pipe_ls$review_gates$gate1_ontology_and_grain)) {
    g1 <- pipe_ls$review_gates$gate1_ontology_and_grain
    cat(sprintf("\n=== GATE 1: MASTER TABLE (%d rows) ===\n", nrow(pipe_ls$stage1_ls$master_tb)))
    print(g1$validation_tb, n = Inf)
    if (!is.null(g1$warning_queue_tb) && nrow(g1$warning_queue_tb) > 0L) {
      cat(sprintf("Gate 1 Warning Queue: %d candidate(s)\n", nrow(g1$warning_queue_tb)))
      print(g1$warning_queue_tb, n = 20)
    }
  }
  
  if (!is.null(pipe_ls$review_gates$gate2_extraction_qa)) {
    g2 <- pipe_ls$review_gates$gate2_extraction_qa
    cat("\n=== GATE 2: EXTRACTION QA SUMMARY ===\n")
    print(g2$qa_summary_tb, n = Inf)
    cat(sprintf(
      "Flagged audit rows: %d | Unmatched extended items: %d\n",
      nrow(g2$flagged_audit_tb),
      nrow(g2$unmatched_ext_tb)
    ))
  }
  
  if (!is.null(pipe_ls$review_gates$gate3_pricing_meta)) {
    g3 <- pipe_ls$review_gates$gate3_pricing_meta
    cat("\n=== GATE 3: PRICING METADATA & MACRO FACTORS ===\n")
    cat(sprintf(
      "Pricing metadata issues: %d | Missing macro factors: %d\n",
      nrow(g3$pricing_issues_tb),
      nrow(g3$missing_factors_tb)
    ))
    if (nrow(g3$pricing_issues_tb) > 0L)  print(g3$pricing_issues_tb, n = Inf)
    if (nrow(g3$missing_factors_tb) > 0L) print(g3$missing_factors_tb, n = Inf)
  }
  
  if (!is.null(pipe_ls$stage4_ls)) {
    cat("\n=== STAGE 4: HARMONISATION KPIs ===\n")
    print(pipe_ls$stage4_ls$kpi_tb, width = Inf)
    
    if (!is.null(pipe_ls$stage4_ls$conversion_audit_tb) &&
        nrow(pipe_ls$stage4_ls$conversion_audit_tb) > 0L) {
      cat("\nReviewer Conversion Audit Status:\n")
      print(dplyr::count(pipe_ls$stage4_ls$conversion_audit_tb, .data$Audit_Status))
    }
  }
})

# -----------------------------------------------------------------------------
# 5. PRODUCTION EXPORTS (Stage 5 / Gate Files)
# -----------------------------------------------------------------------------
if (isTRUE(.run_opts$export_outputs_lgl)) {
  local({
    scope_tag <- config_ls$extraction_scope_chr
    out_dir   <- .run_opts$output_dir_chr
    
    # Export review gate workbooks/CSVs if helper is available
    if (exists("write_he_review_gate_files", mode = "function")) {
      write_he_review_gate_files(
        pipe_ls        = pipe_ls,
        output_dir_chr = file.path(out_dir, "review_gates")
      )
    }
    
    # Export final harmonised master table & full pipeline snapshot
    if (!is.null(pipe_ls$stage4_ls$master_ci_tb)) {
      readr::write_csv(
        pipe_ls$stage4_ls$master_ci_tb,
        file.path(out_dir, paste0("he_master_harmonised_", scope_tag, ".csv"))
      )
      readr::write_csv(
        pipe_ls$stage4_ls$kpi_tb,
        file.path(out_dir, paste0("he_kpi_summary_", scope_tag, ".csv"))
      )
      saveRDS(
        pipe_ls,
        file.path(out_dir, paste0("he_pipeline_results_", scope_tag, ".rds"))
      )
      cat(sprintf("\nExported harmonised dataset and RDS snapshot to: %s\n", out_dir))
    }
    
    if (!is.null(pipe_ls$html_report_path_chr)) {
      cat(sprintf("Interactive QA report: %s\n", pipe_ls$html_report_path_chr))
    }
  })
}

# Remove dot-prefixed run options so only raw_data_ls, config_ls, pipe_ls remain
rm(.run_opts)