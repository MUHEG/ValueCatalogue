# ==============================================================================
# APPLY CE CLASSIFICATION RULES & ADD CLASSIFICATIONS TO FILTERED TABLE
# ==============================================================================

suppressPackageStartupMessages({
  library(ready4)
  # library(dplyr)
  # library(stringr)
  # library(readr)
  # library(tibble)
})

# Source your classification functions if stored in a separate script:
# source("R/classify_ce_ready4.R")


# ------------------------------------------------------------------------------
# 3. Apply Classification Rules & Add Columns to Your Filtered Table
# ------------------------------------------------------------------------------
ce_input_tb <- make_ce_ready_input_tb(clean_filtered_vc_tb)

classified_vc_tb <- add_ce_classifications(
  data_tb           = ce_input_tb,
  t_low_aud_1L_dbl  = 64000,
  t_high_aud_1L_dbl = 96000,
  wtp_aud_1L_dbl    = 96000,
  prob_cut_1L_dbl   = 0.60
)

ce_summary_tb <- make_ce_classification_summary_tb(classified_vc_tb)

print(ce_summary_tb, n = Inf, width = Inf)

# Optional: inspect rows flagged for manual review / escalation
classified_vc_tb %>%
  dplyr::filter(.data$CE_Needs_Escalation_lgl) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
    "Statistic_Type", "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "CE_Classification"
  ))) %>%
  print(n = Inf, width = Inf)

# Optional: save outputs to out_dir
# write_ce_classified_out(classified_vc_tb, ce_summary_tb, out_dir)

html_report_path_1L_chr <- write_ce_9col_html_report(
  classified_tb    = classified_vc_tb,
  out_dir_1L_chr   = out_dir,
  file_name_1L_chr = "value_catalogue_v0_5_9col_classified.html"
)
cat("Saved HTML report to:", html_report_path_1L_chr, "\n")