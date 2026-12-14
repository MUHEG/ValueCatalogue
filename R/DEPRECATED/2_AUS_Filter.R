# Inspect candidate quality & author/year column names first
mci_raw <- pipe_37_full$stage4_ls$master_ci_tb
meta_tb <- pipe_37_full$stage3_ls$study_meta_tb

# Join study_meta_tb if quality/author fields live there
joined_tb <- mci_raw %>%
  dplyr::left_join(
    meta_tb %>% dplyr::select(dplyr::any_of(c("Paper_id", "Author_Year", "Study_Quality", "Quality_Tier"))),
    by = "Paper_id",
    suffix = c("", "_meta")
  )

# Derive Author and Publication_Year if needed
author_yr_vec <- dplyr::coalesce(
  get_chr_or_na(joined_tb, "Author_Year"),
  get_chr_or_na(joined_tb, "Author_Year_meta"),
  ""
)

filtered_vc_tb <- joined_tb %>%
  dplyr::mutate(
    .persp_norm = dplyr::coalesce(get_chr_or_na(., "Perspective"), ""),
    .author_parsed = dplyr::coalesce(
      get_chr_or_na(., "Author"),
      stringr::str_trim(stringr::str_remove(author_yr_vec, "[,\\s(]*\\b(19|20)\\d{2}\\b.*$"))
    ),
    .yr_parsed = dplyr::coalesce(
      get_int_or_na(., "Publication_Year"),
      suppressWarnings(as.integer(stringr::str_extract(author_yr_vec, "\\b(19|20)\\d{2}\\b")))
    ),
    .ce_result = dplyr::case_when(
      .data$Cost_Effectiveness_Status %in% c("Dominant", "Dominated") ~ .data$Cost_Effectiveness_Status,
      !is.na(.data$Cost_Effectiveness_Value) ~ as.character(signif(as.numeric(.data$Cost_Effectiveness_Value), 5)),
      TRUE ~ dplyr::coalesce(get_chr_or_na(., "Cost_Effectiveness_Status"), NA_character_)
    ),
    .has_complete_trio = !is.na(.data$Incremental_Cost) &
      !is.na(.data$Incremental_Outcome) &
      (!is.na(.data$Cost_Effectiveness_Value) | .data$Cost_Effectiveness_Status %in% c("Dominant", "Dominated")),
    .is_dom_sub = .data$Cost_Effectiveness_Status %in% c("Dominant", "Dominated")
  ) %>%
  dplyr::group_by(.data$Paper_id, .data$Final_Intervention, .data$Final_Comparator, .data$Time_Horizon) %>%
  dplyr::mutate(
    .has_hc = any(.data$.persp_norm == "Healthcare", na.rm = TRUE)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::filter(
    (.data$.has_hc & .data$.persp_norm == "Healthcare") | (!.data$.has_hc & .data$.persp_norm == "Payer"),
    .data$.has_complete_trio | .data$.is_dom_sub
  )
filtered_vc_tb <- filtered_vc_tb %>% dplyr::filter(!startsWith(Final_Intervention, "Neuromodulation"))
# 1. Exclude rows flagged as potential source data errors (e.g., DISAGREE, IMPLAUSIBLE, or non-OK conversion)
#    Adjust the pattern if you also want to exclude AMBIGUOUS_TIE or specific Paper_ids.
flagged_conv_keys <- if (!is.null(pipe_37_full$stage4_ls$conversion_audit_tb)) {
  pipe_37_full$stage4_ls$conversion_audit_tb %>%
    dplyr::filter(.data$Audit_Status %in% c("Implausible_Conversion", "Minor_Source_Diff")) %>%
    dplyr::distinct(.data$Paper_id, .data$Perspective, .data$Time_Horizon, .data$Outcome_Measure)
} else {
  tibble::tibble()
}

clean_filtered_vc_tb <- filtered_vc_tb %>%
  dplyr::filter(
    !stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "DISAGREE|IMPLAUSIBLE")
  )

if (nrow(flagged_conv_keys) > 0L) {
  clean_filtered_vc_tb <- clean_filtered_vc_tb %>%
    dplyr::anti_join(
      flagged_conv_keys,
      by = intersect(c("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure"), names(clean_filtered_vc_tb))
    )
}

# 2. Build the 9-column table + hidden CI-significance helper columns
# styled_input_tb <- clean_filtered_vc_tb %>%
#   dplyr::transmute(
#     Paper_id = .data$Paper_id,
#     Author = .data$.author_parsed,
#     Publication_Year = .data$.yr_parsed,
#     Intervention = .data$Final_Intervention,
#     Comparator = .data$Final_Comparator,
#     Time_Horizon = .data$Time_Horizon,
#     Cost = .data$Incremental_Cost,
#     Outcome = .data$Incremental_Outcome,
#     Cost_Effectiveness_Result = .data$.ce_result,
#     .cost_sig = dplyr::case_when(
#       !is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) &
#         .data$Cost_CI_Lower < 0 & .data$Cost_CI_Upper < 0 ~ "saving_sig",
#       !is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) &
#         .data$Cost_CI_Lower > 0 & .data$Cost_CI_Upper > 0 ~ "increase_sig",
#       TRUE ~ "ns"
#     ),
#     .out_sig = dplyr::case_when(
#       !is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) &
#         .data$Outcome_CI_Lower > 0 & .data$Outcome_CI_Upper > 0 ~ "positive_sig",
#       !is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) &
#         .data$Outcome_CI_Lower < 0 & .data$Outcome_CI_Upper < 0 ~ "negative_sig",
#       TRUE ~ "ns"
#     )
#   )
# 
# col_idx_cost_sig <- which(names(styled_input_tb) == ".cost_sig") - 1L
# col_idx_out_sig  <- which(names(styled_input_tb) == ".out_sig") - 1L

# dt_widget <- DT::datatable(
#   styled_input_tb,
#   filter = "top",
#   extensions = "Buttons",
#   options = list(
#     pageLength = 25,
#     dom = "Bfrtip",
#     buttons = list("copy", "csv", "excel", "colvis"),
#     scrollX = TRUE,
#     columnDefs = list(
#       list(visible = FALSE, targets = c(col_idx_cost_sig, col_idx_out_sig))
#     )
#   ),
#   rownames = FALSE
# ) %>%
#   DT::formatStyle(
#     "Cost",
#     valueColumns = ".cost_sig",
#     backgroundColor = DT::styleEqual(
#       c("saving_sig", "increase_sig", "ns"),
#       c("#dcfce7", "#fee2e2", NA)
#     ),
#     color = DT::styleEqual(
#       c("saving_sig", "increase_sig", "ns"),
#       c("#166534", "#991b1b", NA)
#     ),
#     fontWeight = DT::styleEqual(
#       c("saving_sig", "increase_sig", "ns"),
#       c("600", "600", "400")
#     )
#   ) %>%
#   DT::formatStyle(
#     "Outcome",
#     valueColumns = ".out_sig",
#     backgroundColor = DT::styleEqual(
#       c("positive_sig", "negative_sig", "ns"),
#       c("#dcfce7", "#fee2e2", NA)
#     ),
#     color = DT::styleEqual(
#       c("positive_sig", "negative_sig", "ns"),
#       c("#166534", "#991b1b", NA)
#     ),
#     fontWeight = DT::styleEqual(
#       c("positive_sig", "negative_sig", "ns"),
#       c("600", "600", "400")
#     )
#   )
# 
# # 3. Save as a standalone self-contained HTML file
# html_out_file <- file.path(out_dir, "value_catalogue_v0_5_filtered_interactive.html")
# htmlwidgets::saveWidget(
#   widget = dt_widget,
#   file = html_out_file,
#   selfcontained = TRUE
# )
# cat("Saved interactive HTML table to:", html_out_file, "\n")