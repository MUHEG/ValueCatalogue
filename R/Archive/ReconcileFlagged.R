# Assuming `pipe_v3_clean` (or `pipe_stage5_full`) and `value_catalogue_baseline_tb` are in your environment
mci <- pipe_v3_clean$stage4_ls$master_ci_tb

cat("=== 1. DISAGREE / IMPLAUSIBLE ROWS (DETAILED) ===\n")
mci %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "DISAGREE|IMPLAUSIBLE")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type",
    "Final_Intervention", "Final_Comparator",
    "Incremental_Cost", "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source",
    "Incremental_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "CE_Point_Source",
    "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

cat("\n=== 2. REMAINING PIPE-CONCATENATED ROWS (549 / 551 / OTHER) ===\n")
mci %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Perspective", "Time_Horizon",
    "Outcome_Measure", "Statistic_Type", "Final_Result_Text", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

cat("\n=== 3. AMBIGUOUS_TIE ROWS SUMMARY BY PAPER & FLAG ===\n")
mci %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "AMBIGUOUS_TIE")) %>%
  dplyr::count(.data$Paper_id, .data$Statistic_Type, .data$QA_Flags, name = "Rows") %>%
  print(n = Inf, width = Inf)

cat("\n=== 4. MISSINGNESS (NA COUNTS) ACROSS CORE CATALOGUE FIELDS ===\n")
core_cols <- intersect(
  c("Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon",
    "Outcome_Measure", "Statistic_Type", "Incremental_Cost", "Incremental_Outcome",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status"),
  names(value_catalogue_baseline_tb)
)
tibble::tibble(
  Column = core_cols,
  NA_Rows = purrr::map_int(core_cols, ~ sum(is.na(value_catalogue_baseline_tb[[.x]]))),
  Pct_NA  = round(100 * NA_Rows / nrow(value_catalogue_baseline_tb), 1)
) %>%
  print(n = Inf, width = Inf)

cat("\n=== 5. STAGE 4 CONVERSION AUDIT NON-OK / FLAGGED ROWS ===\n")
pipe_v3_clean$stage4_ls$conversion_audit_tb %>%
  dplyr::filter(.data$Audit_Status != "OK" | is.na(.data$Audit_Status)) %>%
  print(n = Inf, width = Inf)

cat("\n=== 6. TOP PAPERS IN UNMATCHED EXTENDED ITEMS ===\n")
pipe_v3_clean$stage4_ls$unmatched_ext_tb %>%
  dplyr::count(.data$Paper_id, name = "Unmatched_Items", sort = TRUE) %>%
  print(n = Inf, width = Inf)
##
## Step 2
##
# A. Check NA breakdown for Time_Horizon and Outcome_Measure
cat("=== A. OUTCOME_MEASURE NA BY STATISTIC_TYPE & STATUS ===\n")
mci %>%
  dplyr::filter(is.na(.data$Outcome_Measure)) %>%
  dplyr::count(.data$Statistic_Type, .data$Cost_Effectiveness_Status, name = "NA_Outcome_Rows") %>%
  print(n = Inf, width = Inf)

cat("\n=== B. CHECK SOURCE HORIZON COLUMNS IN UPDATED INPUTS ===\n")
print(grep("horizon|time", names(pipe_v3_clean$updated_inputs_ls$summary), ignore.case = TRUE, value = TRUE))
print(grep("horizon|time", names(pipe_v3_clean$updated_inputs_ls$extended), ignore.case = TRUE, value = TRUE))

# C. Sample unmatched extended items for top papers (549, 551, 493, 511) & 660 CE_AMBIGUOUS_TIE
cat("\n=== C. UNMATCHED EXTENDED ITEMS (PAPERS 549, 551, 493, 511) ===\n")
pipe_v3_clean$stage4_ls$unmatched_ext_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("549", "551", "493", "511")) %>%
  print(n = 40, width = Inf)

cat("\n=== D. PAPER 660 CE_AMBIGUOUS_TIE ROW ===\n")
mci %>%
  dplyr::filter(as.character(.data$Paper_id) == "660",
                stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "AMBIGUOUS_TIE")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Perspective", "Outcome_Measure", "Statistic_Type",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "CE_CI_Lower", "CE_CI_Upper",
    "Final_Result_Text", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)
###
###
# Build a clean Value Catalogue export table with explicit QA reconciliation tiers
vc_export_tb <- value_catalogue_baseline_tb %>%
  dplyr::mutate(
    Has_Disagree_Or_Implausible = stringr::str_detect(
      dplyr::coalesce(.data$QA_Flags, ""),
      "DISAGREE|IMPLAUSIBLE"
    ),
    Has_Ambiguous_Tie = stringr::str_detect(
      dplyr::coalesce(.data$QA_Flags, ""),
      "AMBIGUOUS_TIE"
    ),
    Has_Pipe_Concat = stringr::str_detect(
      dplyr::coalesce(.data$Final_Intervention, ""),
      "\\|"
    ),
    Audit_Tier = dplyr::case_when(
      Has_Disagree_Or_Implausible ~ "Manual_Review_Disagree_Or_Implausible",
      Has_Pipe_Concat | Has_Ambiguous_Tie ~ "MultiArm_Or_Ambiguous_Tie",
      !is.na(.data$QA_Flags) & nzchar(.data$QA_Flags) ~ "Other_QA_Flag",
      TRUE ~ "Clean_Baseline"
    )
  )

cat("=== VALUE CATALOGUE AUDIT TIERS (113 ROWS) ===\n")
vc_export_tb %>%
  dplyr::count(.data$Audit_Tier, name = "Rows") %>%
  dplyr::mutate(Pct = round(100 * .data$Rows / sum(.data$Rows), 1)) %>%
  print(n = Inf, width = Inf)

# Save final Value Catalogue release candidate
readr::write_csv(
  vc_export_tb,
  file.path(path_to_output_1L_chr, "value_catalogue_v0_5_37papers_audited.csv")
)
saveRDS(
  vc_export_tb,
  file.path(path_to_output_1L_chr, "value_catalogue_v0_5_37papers_audited.rds")
)
