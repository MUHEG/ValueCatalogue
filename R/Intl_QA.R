# ==============================================================================
# INTERNATIONAL PIPELINE QA & FILTERING DIAGNOSTICS (471-ROW BATCH)
# ==============================================================================

# 1. Stage-by-stage row & unique study retention
retention_tb <- tibble::tibble(
  Stage = c(
    "0. Raw intl_summary_tb",
    "1. Stage 1 master_tb (expanded arms/outcomes)",
    "2. Stage 4 master_ci_tb (pre-filter)",
    "3. Clean filtered (clean_intl_tb)",
    "4. Final classified (classified_intl_tb)"
  ),
  Rows = c(
    nrow(intl_summary_tb),
    nrow(pipe_intl_ls$stage1_ls$master_tb),
    nrow(pipe_intl_ls$stage4_ls$master_ci_tb),
    nrow(clean_intl_tb),
    nrow(classified_intl_tb)
  ),
  Unique_Papers = c(
    dplyr::n_distinct(stringr::str_squish(as.character(intl_summary_tb$paper_id))),
    dplyr::n_distinct(pipe_intl_ls$stage1_ls$master_tb$Paper_id),
    dplyr::n_distinct(pipe_intl_ls$stage4_ls$master_ci_tb$Paper_id),
    dplyr::n_distinct(clean_intl_tb$Paper_id),
    dplyr::n_distinct(classified_intl_tb$Paper_id)
  )
)
print(retention_tb)

# Inspect any papers dropped in Stage 1 or post-Stage-4 filtering
s1_dropped_tb <- pipe_intl_ls$review_gates$gate1_ontology_and_grain$stage1_diag_ls$dropped_papers_tb
cat("\nStage 1 dropped papers:", nrow(s1_dropped_tb), "\n")
if (nrow(s1_dropped_tb) > 0L) print(s1_dropped_tb, n = 30)

post_dropped_ids <- setdiff(
  unique(pipe_intl_ls$stage4_ls$master_ci_tb$Paper_id),
  unique(classified_intl_tb$Paper_id)
)
cat("\nPost-Stage-4 filter dropped papers:", length(post_dropped_ids), "\n")
if (length(post_dropped_ids) > 0L) {
  pipe_intl_ls$stage4_ls$master_ci_tb %>%
    dplyr::filter(.data$Paper_id %in% post_dropped_ids) %>%
    dplyr::select(
      "Paper_id", "Author_Year", "Perspective", "Statistic_Type",
      "Cost_Effectiveness_Status", "Cost_Effectiveness_Value", "QA_Flags"
    ) %>%
    print(n = 50)
}

# 2. Perspective, Statistic_Type & Outcome profile (Pre-filter vs. Post-filter)
#    Use this breakdown to decide your international filtering policy
cat("\n--- Pre-filter Stage 4 Perspective x Statistic_Type ---\n")
pipe_intl_ls$stage4_ls$master_ci_tb %>%
  dplyr::count(.data$Perspective, .data$Statistic_Type, sort = TRUE) %>%
  print(n = 40)

cat("\n--- Post-filter classified_intl_tb Perspective x Statistic_Type ---\n")
classified_intl_tb %>%
  dplyr::count(.data$Perspective, .data$Statistic_Type, sort = TRUE) %>%
  print(n = 40)

cat("\n--- Multi-row arms per Paper_id in classified_intl_tb ---\n")
classified_intl_tb %>%
  dplyr::count(.data$Paper_id, name = "n_rows") %>%
  dplyr::count(.data$n_rows, name = "n_papers") %>%
  print()

# 3. PF / SPT Classification coverage & fallback check
cat("\n--- PF Category coverage (classified_intl_tb) ---\n")
classified_intl_tb %>%
  dplyr::count(.data$Class_PF_Category, sort = TRUE) %>%
  print(n = 30)

cat("\nPapers still missing Class_PF_Category:\n")
classified_intl_tb %>%
  dplyr::filter(is.na(.data$Class_PF_Category) | !nzchar(.data$Class_PF_Category)) %>%
  dplyr::distinct(.data$Paper_id, .data$Author_Year, .data$Final_Intervention, .data$EAG_PF_Fallback_Chr) %>%
  print(n = 30)

# 4. CE Classification Audit: Canonical Reviewer Code vs. Algorithm
cat("\n--- Canonical CE_Classification (Reviewer) vs. CE_Classification_Algo ---\n")
classified_intl_tb %>%
  dplyr::count(.data$CE_Classification, .data$CE_Classification_Algo, sort = TRUE) %>%
  print(n = 40)

cat("\nSummary of Reviewer vs. Algo agreement:\n")
classified_intl_tb %>%
  dplyr::summarise(
    Total_Rows            = dplyr::n(),
    Reviewer_Populated    = sum(!is.na(.data$CE_Code_Reviewer)),
    Exact_Match           = sum(.data$CE_Algo_Matches_Reviewer_lgl, na.rm = TRUE),
    Algo_Needs_Escalation = sum(.data$CE_Needs_Escalation_Algo_lgl, na.rm = TRUE)
  ) %>%
  print()

# 5. Numeric 2024 AUD sanity check & currency symbol leak check
cat("\n--- Numeric Cost_Effectiveness_Value distribution by Statistic_Type ---\n")
classified_intl_tb %>%
  dplyr::group_by(.data$Statistic_Type, .data$Cost_Effectiveness_Status) %>%
  dplyr::summarise(
    n      = dplyr::n(),
    n_num  = sum(!is.na(.data$Cost_Effectiveness_Value)),
    min    = suppressWarnings(min(.data$Cost_Effectiveness_Value, na.rm = TRUE)),
    median = suppressWarnings(stats::median(.data$Cost_Effectiveness_Value, na.rm = TRUE)),
    p95    = suppressWarnings(stats::quantile(.data$Cost_Effectiveness_Value, 0.95, na.rm = TRUE)),
    max    = suppressWarnings(max(.data$Cost_Effectiveness_Value, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  print(n = 30)

# Check for non-AUD currency symbols inside raw CE text (e.g., EUR/GBP qualitative rows)
non_aud_rows <- classified_intl_tb %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$Final_Result_Text, ""), "[€£¥]|\\b(EUR|GBP|USD|CAD|SEK|NOK|DKK|CHF|JPY|KRW)\\b"))
cat("\nRows with non-AUD currency tokens in Final_Result_Text:", nrow(non_aud_rows), "\n")
if (nrow(non_aud_rows) > 0L) {
  non_aud_rows %>%
    dplyr::select("Paper_id", "Country", "Cost_Effectiveness_Status", "Cost_Effectiveness_Value", "Final_Result_Text") %>%
    print(n = 30)
}

# 6. Inspect summary functions & column overlap between Aus_37 and Intl_471
cat("\nColumns in classified_37_tb missing from classified_intl_tb:\n")
print(setdiff(names(classified_37_tb), names(classified_intl_tb)))
cat("\nColumns in classified_intl_tb missing from classified_37_tb:\n")
print(setdiff(names(classified_intl_tb), names(classified_37_tb)))

for (fn_nm in c("make_ce_summary_tb", "make_all_pf_summaries_ls", "write_pf_summaries_outputs")) {
  if (exists(fn_nm, mode = "function")) {
    cat("\n==================== ", fn_nm, " ====================\n", sep = "")
    print(get(fn_nm))
  }
}
###########
# 1. Inspect top ICER values (> 1,000,000 AUD) and negative ICERs
classified_intl_tb %>%
  dplyr::filter(!is.na(.data$Cost_Effectiveness_Value) &
                  (.data$Cost_Effectiveness_Value > 1e6 | .data$Cost_Effectiveness_Value < -1e4)) %>%
  dplyr::select("Paper_id", "Author_Year", "Statistic_Type", "Cost_Effectiveness_Value", "Final_Result_Text") %>%
  print(n = 30)

# 2. Sample the "Unknown" status rows and Numeric-with-NA rows
classified_intl_tb %>%
  dplyr::filter(.data$Cost_Effectiveness_Status == "Unknown" |
                  (.data$Cost_Effectiveness_Status == "Numeric" & is.na(.data$Cost_Effectiveness_Value))) %>%
  dplyr::select("Paper_id", "Perspective", "Outcome_Measure", "Cost_Effectiveness_Status", "CE_Classification", "Final_Result_Text") %>%
  print(n = 25)

# 3. Inspect outcome measures in classified_intl_tb (QALY/DALY vs natural units)
classified_intl_tb %>%
  dplyr::count(.data$Outcome_Measure, sort = TRUE) %>%
  print(n = 30)

# 4. Print make_export_catalogue_tb and make_pf_summary_level_tb for AUS + INTL pooling
for (fn_nm in c("make_export_catalogue_tb", "make_pf_summary_level_tb")) {
  if (exists(fn_nm, mode = "function")) {
    cat("\n==================== ", fn_nm, " ====================\n", sep = "")
    print(get(fn_nm))
  }
}

