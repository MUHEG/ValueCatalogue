# ==============================================================================
# FULL VALUE CATALOGUE PIPELINE — 37 PAPERS (FIXED EXTENDED INPUT)
# ==============================================================================

suppressPackageStartupMessages({
  library(ready4)
})

# ------------------------------------------------------------------------------
# 1. Load Promoted Pipeline Functions
# ------------------------------------------------------------------------------
stopifnot(file.exists("R/functions.R"))
parse(file = "R/functions.R")
sys.source("R/functions.R", envir = .GlobalEnv)

# Verify `raw_data_ls` has both `summary` and the already-fixed `extended` table
stopifnot(
  is.list(raw_data_ls),
  all(c("summary", "extended") %in% names(raw_data_ls)),
  nrow(raw_data_ls$extended) > 0L
)



# ------------------------------------------------------------------------------
# 2. Override Table for Verified Source / Extraction Discrepancies (37 Papers)
# ------------------------------------------------------------------------------
qa_overrides_tb <- tibble::tribble(
  ~Paper_id, ~Final_Intervention, ~Final_Comparator, ~Perspective, ~Time_Horizon, ~Outcome_Measure, ~Field_Name, ~Override_Value,
  "431", "contains:Stepped care", NA_character_, "Societal", "1-year", "QALY", "Cost_Effectiveness_Status", "Dominant",
  "431", "contains:Stepped care", NA_character_, "Societal", "1-year", "QALY", "Cost_Effectiveness_Value", NA_character_,
  "432", "Psychoeducation", "Psychoeducation + CBT", "Healthcare", NA_character_, "QALY", "Incremental_Cost", "-7798",
  "432", "Psychoeducation", "Psychoeducation + CBT", "Healthcare", NA_character_, "MADRS", "Incremental_Cost", "-7798",
  "435", NA_character_, NA_character_, "Societal", "1-year", "K10", "Cost_Effectiveness_Value", "1431",
  "462", NA_character_, NA_character_, "Societal", NA_character_, "PSP", "Incremental_Outcome", "0.489",
  "462", NA_character_, NA_character_, "Societal", NA_character_, "PSP", "Outcome_CI_Lower", "-3.707",
  "462", NA_character_, NA_character_, "Societal", NA_character_, "PSP", "Outcome_CI_Upper", "4.624",
  "491", NA_character_, NA_character_, "Healthcare", NA_character_, "QALY", "Incremental_Cost", "-407.3",
  "491", NA_character_, NA_character_, "Healthcare", NA_character_, "QALY", "Cost_CI_Lower", "-475.0",
  "491", NA_character_, NA_character_, "Healthcare", NA_character_, "QALY", "Cost_CI_Upper", "-338.6",
  "571", NA_character_, NA_character_, "Healthcare", NA_character_, NA_character_, "Incremental_Cost", "240",
  "660", "contains:CBT", NA_character_, "Societal", NA_character_, "QALY", "Incremental_Cost", "-46000000",
  "660", "contains:CBT", NA_character_, "Societal", NA_character_, NA_character_, "Incremental_Cost", "-46000000"
)
# Ensure exact column types on Rule 14
qa_overrides_tb <- qa_overrides_tb %>%
  dplyr::mutate(Outcome_Measure = dplyr::if_else(.data$Paper_id == "660" & .data$Field_Name == "Incremental_Cost" & dplyr::row_number() == 14L, NA_character_, .data$Outcome_Measure))

# ------------------------------------------------------------------------------
# 3. Configure & Execute Full Pipeline (Stages 0 -> Stage 5 Visual QA Export)
# ------------------------------------------------------------------------------
out_dir <- path_to_output_1L_chr
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

config_37 <- make_he_pipeline_config_ls(
  extraction_scope_chr    = "full",
  macro_cache_path_chr    = file.path(out_dir, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls      = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb  = NULL,
  qa_overrides_tb         = qa_overrides_tb,
  study_meta_overrides_tb = NULL
)

pipe_37_full <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = config_37,
  stop_after_stage_chr = "stage5_export",
  html_out_path_chr    = file.path(out_dir, "qa_visual_compare_37papers.html"),
  open_browser_lgl     = FALSE
)

# ------------------------------------------------------------------------------
# 4. Run New Diagnostics & Build Audited Value Catalogue Export Table
# ------------------------------------------------------------------------------
diag_37 <- make_new_data_diagnostics_ls(pipe_37_full)
print(diag_37$missingness_report, n = Inf, width = Inf)
cat("Scaled CI issues:", nrow(diag_37$scaled_ci_issues),
    "| Cost sign issues:", nrow(diag_37$cost_sign_issues),
    "| Pipe/tie rows:", nrow(diag_37$pipe_or_tie_rows),
    "| Non-OK conversion rows:", nrow(diag_37$conversion_flags), "\n")

value_catalogue_37_tb <- pipe_37_full$stage4_ls$master_ci_tb %>%
  dplyr::select(any_of(c(
    "Paper_id", "Author_Year", "Final_Intervention", "Final_Comparator",
    "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type",
    "Incremental_Cost", "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source",
    "Incremental_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "CE_CI_Lower", "CE_CI_Upper", "CE_Point_Source",
    "QA_Flags"
  ))) %>%
  dplyr::mutate(
    Audit_Tier = dplyr::case_when(
      stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "DISAGREE|IMPLAUSIBLE") ~ "Manual_Review_Disagree_Or_Implausible",
      stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|") |
        stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "AMBIGUOUS_TIE") ~ "MultiArm_Or_Ambiguous_Tie",
      !is.na(.data$QA_Flags) & nzchar(.data$QA_Flags) ~ "Other_QA_Flag",
      TRUE ~ "Clean_Baseline"
    )
  )

saveRDS(value_catalogue_37_tb, file.path(out_dir, "value_catalogue_v0_5_37papers.rds"))
readr::write_csv(value_catalogue_37_tb, file.path(out_dir, "value_catalogue_v0_5_37papers.csv"))
readr::write_csv(qa_overrides_tb, file.path(out_dir, "qa_overrides_37papers.csv"))