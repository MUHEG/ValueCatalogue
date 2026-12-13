####
# 1. Confirm print_paper() signature for subsequent targeted calls
cat("print_paper() signature:\n")
print(args(print_paper))

# 2. Full Stage 4 conversion_audit_tb detail for all 5 Implausible_Conversion rows
flag_pids <- c("431", "436", "438", "549")

cat("\n=== STAGE 4 CONVERSION AUDIT (5 FLAGGED ROWS) ===\n")
pipe_ls$stage4_ls$conversion_audit_tb %>%
  dplyr::filter(.data$Audit_Status == "Implausible_Conversion") %>%
  print(n = Inf, width = Inf)

# 3. Side-by-side Stage 2 extracted values + raw summary vs repaired extended text
sum_ce_col <- grep("cost[- ]effectiveness|icer", names(raw_data_repaired_ls$summary), ignore.case = TRUE, value = TRUE)[1L]

for (pid in flag_pids) {
  cat("\n============================================================\n")
  cat("PAPER:", pid, "\n")
  
  cat("\n[STAGE 2/4 MASTER ROWS]\n")
  pipe_ls$stage4_ls$master_ci_tb %>%
    dplyr::filter(as.character(.data$Paper_id) == pid) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Final_Intervention", "Perspective", "Time_Horizon",
      "Outcome_Measure", "Statistic_Type",
      "Incremental_Cost", "Incremental_Outcome",
      "Cost_Effectiveness_Status", "Cost_Effectiveness_Value",
      "QA_Flags"
    ))) %>%
    print(n = Inf, width = Inf)
  
  s_rows <- dplyr::filter(raw_data_repaired_ls$summary,  as.character(.data$Paper_id) == pid)
  e_row  <- dplyr::filter(raw_data_repaired_ls$extended, as.character(.data$paper_id) == pid)
  
  cat("\n[SUMMARY CE TEXT]\n")
  for (k in seq_len(nrow(s_rows))) {
    cat(sprintf("  Row %d (%s | %s):\n    %s\n",
                k, s_rows$`Lead author (Year)`[[k]],
                s_rows$`Year of pricing & Discounting`[[k]],
                s_rows[[sum_ce_col]][[k]]))
  }
  
  cat("\n[REPAIRED EXTENDED RESULTS]\n")
  cat(e_row$Results[[1L]], "\n")
}

##############################
# 1. Inspect Stage 1 intervention linkage & failures for collapsed multi-arm papers (436, 549, 551)
s1_diag <- pipe_ls$review_gates$gate1_ontology_and_grain$stage1_diag_ls
collapse_ids <- c("436", "549", "551")

cat("\n=== 1. SUMMARY INTERVENTION DESCRIPTIONS (436, 549, 551) ===\n")
raw_data_repaired_ls$summary %>%
  dplyr::filter(as.character(.data$Paper_id) %in% collapse_ids) %>%
  dplyr::select("Paper_id", "Intervention description", "Comparator") %>%
  print(n = Inf, width = Inf)

cat("\n=== 2. STAGE 1 LINK FAILURES & INTERVENTION QA (436, 549, 551) ===\n")
s1_diag$link_failures_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% collapse_ids) %>%
  print(n = Inf, width = Inf)

# s1_diag$intervention_qa_tb %>%
#   dplyr::filter(as.character(.data$Paper_id) %in% collapse_ids) %>%
#   print(n = Inf, width = Inf)
# 
# # 2. Check ALL papers in Stage 1 that have a pipe-concatenated Final_Intervention (possible hidden collapses)
# cat("\n=== 3. ALL PAPERS WITH PIPE-CONCATENATED Final_Intervention ===\n")
# pipe_ls$stage1_ls$master_tb %>%
#   dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|")) %>%
#   dplyr::count(.data$Paper_id, .data$Final_Intervention, name = "Master_Rows") %>%
#   print(n = Inf, width = Inf)
# 
# # 3. Pinpoint where Paper 438's 3 costs rotated (Stage 1 master vs Stage 1 cost_final_tb vs Stage 2 qa_audit_tb)
# cat("\n=== 4. PAPER 438: STAGE 1 vs STAGE 2 COST MATCHING ===\n")
# print_paper("438", pipe_ls, raw_data_repaired_ls)
# 
# cat("\n--- Paper 438 Stage 1 cost_final_tb ---\n")
# s1_diag$cost_final_tb %>%
#   dplyr::filter(as.character(.data$Paper_id) == "438") %>%
#   print(n = Inf, width = Inf)
# 
# cat("\n--- Paper 438 Stage 2 qa_audit_tb (Cost columns) ---\n")
# pipe_ls$stage2_ls$qa_audit_tb %>%
#   dplyr::filter(as.character(.data$Paper_id) == "438") %>%
#   dplyr::select(dplyr::any_of(c(
#     "Paper_id", "Final_Intervention", "Final_Comparator", "Outcome_Measure",
#     "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
#     "Cost_Match_Score", "Cost_Match_Detail", "QA_Flags"
#   ))) %>%
#   print(n = Inf, width = Inf)
# 1. Inspect intervention_qa_tb schema & rows for 436, 549, 551
cat("\n=== 1. INTERVENTION_QA_TB ===\n")
print(names(s1_diag$intervention_qa_tb))
id_col <- intersect(c("Paper_id", "paper_id", "Study_ID"), names(s1_diag$intervention_qa_tb))[1L]
if (!is.na(id_col)) {
  s1_diag$intervention_qa_tb %>%
    dplyr::filter(as.character(.data[[id_col]]) %in% collapse_ids) %>%
    print(n = Inf, width = Inf)
} else {
  print(head(s1_diag$intervention_qa_tb, 10), width = Inf)
}

# 2. All papers in Stage 1 with pipe-concatenated Final_Intervention
cat("\n=== 2. ALL PAPERS WITH PIPE-CONCATENATED Final_Intervention ===\n")
pipe_ls$stage1_ls$master_tb %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|")) %>%
  dplyr::count(.data$Paper_id, .data$Final_Intervention, name = "Master_Rows") %>%
  print(n = Inf, width = Inf)

# 3. Paper 438: Stage 1 vs Stage 2 cost rotation check
cat("\n=== 3. PAPER 438: STAGE 1 vs STAGE 2 ===\n")
print_paper("438", pipe_ls, raw_data_repaired_ls)

cat("\n--- Paper 438 Stage 1 cost_final_tb ---\n")
s1_diag$cost_final_tb %>%
  dplyr::filter(as.character(.data$Paper_id) == "438") %>%
  print(n = Inf, width = Inf)

cat("\n--- Paper 438 Stage 2 qa_audit_tb ---\n")
pipe_ls$stage2_ls$qa_audit_tb %>%
  dplyr::filter(as.character(.data$Paper_id) == "438") %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Final_Comparator", "Outcome_Measure",
    "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
    "Cost_Match_Score", "Cost_Match_Detail", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

# 4. Locate Stage 1 linkage & entity extraction lines in R/functions.R
cat("\n=== 4. STAGE 1 LINKAGE LOCATOR ===\n")
fn_lines <- readLines("R/functions.R", warn = FALSE)
hits <- grep("link_failures_tb|Result_Entity_Label|Evaluation_Assembly_Mode|Final_Intervention\\s*=", fn_lines)
for (h in head(hits, 25)) {
  cat(sprintf("L%5d: %s\n", h, fn_lines[h]))
}
##########################################
fn_lines <- readLines("R/functions.R", warn = FALSE)

# 1. Check how many Gate 2 COST_MASTER_EXT_DISAGREE rows used Stage 1 Sequence_Linkage
cat("=== 1. COST_ATTACHMENT_METHOD vs GATE 2 COST DISAGREEMENTS ===\n")
pipe_ls$stage2_ls$qa_audit_tb %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "COST_MASTER_EXT_DISAGREE")) %>%
  dplyr::select("Paper_id", "Final_Intervention", "Final_Comparator",
                "Master_Orig_Cost", "Ext_Matched_Cost", "QA_Flags") %>%
  dplyr::left_join(
    pipe_ls$stage1_ls$master_tb %>%
      dplyr::select("Paper_id", "Final_Intervention", "Final_Comparator",
                    "Cost_Attachment_Method", "Incremental_Cost") %>%
      dplyr::distinct(),
    by = c("Paper_id", "Final_Intervention", "Final_Comparator",
           "Master_Orig_Cost" = "Incremental_Cost")
  ) %>%
  print(n = Inf, width = Inf)

# 2. Print Stage 1 linkage, Metadata_Interventions, and cost attachment (L8255-L8490)
cat("\n=== 2. STAGE 1 LINKAGE & COST ATTACHMENT (L8255-L8490) ===\n")
for (i in 8255:8490) {
  cat(sprintf("L%5d: %s\n", i, fn_lines[i]))
}

# 3. Print helper function definitions
show_fn <- function(name_chr, max_lines = 70L) {
  idx <- grep(paste0("^", name_chr, "\\s*<-\\s*function"), fn_lines)
  if (length(idx) == 0L) {
    cat(sprintf("\n[%s] NOT FOUND\n", name_chr))
    return(invisible(NULL))
  }
  s <- idx[1L]
  e <- min(length(fn_lines), s + max_lines - 1L)
  cat(sprintf("\n=== %s (L%d-L%d) ===\n", name_chr, s, e))
  for (i in s:e) cat(sprintf("L%5d: %s\n", i, fn_lines[i]))
}

show_fn("get_result_intervention_label", 45L)
show_fn("make_result_classification", 45L)
show_fn("get_ce_results_from_extended_tb", 80L)

##### Final check before fixing
fn_lines <- readLines("R/functions.R", warn = FALSE)

# 1. Rest of parse_ce_line_values() (why numeric ICERs returned "Other")
cat("=== 1. parse_ce_line_values (L518-L570) ===\n")
for (i in 518:570) cat(sprintf("L%5d: %s\n", i, fn_lines[i]))

# 2. How intervention_unit_tb / intervention_catalogue_tb & final_normalized_tb are built (L8195-L8260)
cat("\n=== 2. INTERVENTION CATALOGUE BUILD (L8195-L8260) ===\n")
for (i in 8195:8260) cat(sprintf("L%5d: %s\n", i, fn_lines[i]))

# 3. Check raw summary rows for the other two pipe-collapsed papers (440, 551)
cat("\n=== 3. RAW SUMMARY: PAPERS 440 & 551 ===\n")
sum_ce_col <- grep("cost[- ]effectiveness|icer", names(raw_data_repaired_ls$summary), ignore.case = TRUE, value = TRUE)[1L]
for (pid in c("440", "551")) {
  cat("\n--- Paper", pid, "---\n")
  sr <- dplyr::filter(raw_data_repaired_ls$summary, as.character(.data$Paper_id) == pid)
  for (k in seq_len(nrow(sr))) {
    cat(sprintf("Row %d | Intervention: %s\n       Comparator: %s\n       CE Text: %s\n",
                k, sr$`Intervention description`[[k]], sr$Comparator[[k]], sr[[sum_ce_col]][[k]]))
  }
}

# 4. Check Paper 432 raw summary/extended + Stage 2 cost match (confirm Sequence_Linkage fix helps 432 too)
cat("\n=== 4. PAPER 432 QUICK CHECK ===\n")
print_paper("432", pipe_ls, raw_data_repaired_ls)

# 5. Locate where Stage 2 checks comparator / arm text for Cost vs Outcome matching
cat("\n=== 5. STAGE 2 COST vs OUTCOME MATCHER LOCATOR ===\n")
s2_hits <- grep("Master_Orig_Cost|Ext_Matched_Cost|COST_MASTER_EXT_DISAGREE|score_ext_candidate", fn_lines)
for (h in head(s2_hits, 20)) cat(sprintf("L%5d: %s\n", h, fn_lines[h]))

#### Blast radius checker
# 1. Blast radius: ALL papers using Stage 1 Sequence_Linkage
cat("=== 1. PAPERS USING STAGE 1 Sequence_Linkage ===\n")
pipe_ls$stage1_ls$master_tb %>%
  dplyr::filter(.data$Cost_Attachment_Method == "Sequence_Linkage") %>%
  dplyr::count(.data$Paper_id, name = "Rows") %>%
  print(n = Inf, width = Inf)

# 2. Check where .summary_row_id is created inside make_stage1_master_ls()
fn_lines <- readLines("R/functions.R", warn = FALSE)
cat("\n=== 2. .summary_row_id IN make_stage1_master_ls ===\n")
hits <- grep("\\.summary_row_id", fn_lines)
hits <- hits[hits >= 8050 & hits <= 8400]
for (h in hits) cat(sprintf("L%5d: %s\n", h, fn_lines[h]))

# 3. Inspect Stage 2 cost matching for Paper 438 & 432 when Master_Orig_Cost is NA vs populated
#    (Check how Stage 2's cost extractor parses 438 & 432 raw candidates)
cat("\n=== 3. STAGE 2 PARSED COST CANDIDATES FOR 432 & 438 ===\n")
pipe_ls$stage2_ls$unmatched_ext_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("432", "438")) %>%
  print(n = Inf, width = Inf)

# 4. Check make_warning_flagged_candidates_tb() for Source_Comparison_Status.x/.y
cat("\n=== 4. WARNING QUEUE JOIN LOCATOR ===\n")
w_hits <- grep("Source_Comparison_Status", fn_lines)
for (h in w_hits) cat(sprintf("L%5d: %s\n", h, fn_lines[h]))

##### Final 1-shot check
fn_lines <- readLines("R/functions.R", warn = FALSE)

# 1. Inspect transform_to_attached_costs() so disabling multi-arm Sequence_Linkage doesn't fall back to slice(1L)
idx_atc <- grep("^transform_to_attached_costs\\s*<-\\s*function", fn_lines)[1L]
cat("=== 1. transform_to_attached_costs() ===\n")
for (i in idx_atc:min(length(fn_lines), idx_atc + 55L)) cat(sprintf("L%5d: %s\n", i, fn_lines[i]))

# 2. Check the other two Sequence_Linkage papers (499, 504)
cat("\n=== 2. PAPERS 499 & 504 (Stage 1 Master vs Stage 2 QA) ===\n")
for (pid in c("499", "504")) {
  cat("\n--- Paper", pid, "---\n")
  pipe_ls$stage2_ls$qa_audit_tb %>%
    dplyr::filter(as.character(.data$Paper_id) == pid) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "Final_Intervention", "Final_Comparator", "Perspective",
      "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
      "Cost_Match_Confidence", "QA_Flags"
    ))) %>%
    print(n = Inf, width = Inf)
}

# 3. Audit ALL "Intervention" labels across all 37 papers (check catch-all false positives)
cat("\n=== 3. ALL Result_Entity_Type == 'Intervention' LABELS ACROSS 37 PAPERS ===\n")
pipe_ls$stage1_ls$master_tb %>%
  dplyr::transmute(
    Paper_id = .data$Paper_id,
    Final_Result_Text = .data$Final_Result_Text,
    Has_Colon = stringr::str_detect(dplyr::coalesce(.data$Final_Result_Text, ""), ":"),
    Label = purrr::map_chr(.data$Final_Result_Text, get_result_intervention_label),
    Type  = purrr::map_chr(.data$Label, make_result_classification),
    Current_Intervention = stringr::str_sub(dplyr::coalesce(.data$Final_Intervention, ""), 1L, 50L)
  ) %>%
  dplyr::filter(.data$Type == "Intervention") %>%
  dplyr::distinct(.data$Paper_id, .data$Label, .data$Has_Colon, .data$Current_Intervention) %>%
  print(n = Inf, width = Inf)

# 4. Check top of make_stage1_master_ls() (.summary_row_id creation) & make_warning_flagged_candidates_tb() (L9510-L9545)
cat("\n=== 4. TOP OF make_stage1_master_ls() (L7825-L7875) ===\n")
for (i in 7825:7875) cat(sprintf("L%5d: %s\n", i, fn_lines[i]))

cat("\n=== 5. make_warning_flagged_candidates_tb() JOIN (L9505-L9545) ===\n")
for (i in 9505:9545) cat(sprintf("L%5d: %s\n", i, fn_lines[i]))

#### TIME TO PATCH - 3rd time!
patch_he_functions_v3 <- function(
    src_path = "R/functions.R",
    dst_path = "R/functions_v3.R"
) {
  lines <- readLines(src_path, warn = FALSE)
  
  replace_block <- function(lines_vec, after_pat, start_pat, end_pat, replacement_vec, label, end_exact_lgl = FALSE) {
    a <- grep(after_pat, lines_vec, fixed = TRUE)
    if (length(a) != 1L) stop(sprintf("[%s] Expected 1 anchor match for '%s', got %d", label, after_pat, length(a)), call. = FALSE)
    s_rel <- grep(start_pat, lines_vec[a:length(lines_vec)], fixed = TRUE)
    if (length(s_rel) == 0L) stop(sprintf("[%s] Start pattern not found after L%d", label, a), call. = FALSE)
    s <- a + s_rel[1L] - 1L
    tail_vec <- lines_vec[s:length(lines_vec)]
    e_rel <- if (isTRUE(end_exact_lgl)) which(tail_vec == end_pat) else grep(end_pat, tail_vec, fixed = TRUE)
    if (length(e_rel) == 0L) stop(sprintf("[%s] End pattern not found after L%d", label, s), call. = FALSE)
    e <- s + e_rel[1L] - 1L
    message(sprintf("[OK] %-38s (L%d-L%d -> %d lines)", label, s, e, length(replacement_vec)))
    c(lines_vec[seq_len(s - 1L)], replacement_vec, lines_vec[seq.int(e + 1L, length(lines_vec))])
  }
  
  # Patch 1: parse_ce_line_values() capture group + escaped [+\\-−] character class
  lines <- replace_block(
    lines,
    after_pat = '  parse_ce_line_values <- function(line_chr) {',
    start_pat = '    m_chr <- stringr::str_extract(',
    end_pat   = '    list(value = sign_dbl * val_dbl * mult_dbl, status = "Numeric")',
    replacement_vec = c(
      '    m_mat <- stringr::str_match(',
      '      lead_chr,',
      '      "(?i)(?:icer|cost[- ]effectiveness|ce)(?:\\\\s*[:=\\\\-–—]\\\\s*|\\\\s+)[^\\\\d+\\\\-−]*([+\\\\-−]?\\\\s*(?:(?:AU|US|NZ|CA|A)?\\\\$|£|€)?\\\\s*\\\\d[\\\\d,]*(?:\\\\.\\\\d+)?\\\\s*(?:billion|million|b|m|k)?\\\\b)"',
      '    )',
      '    m_chr <- if (!is.na(m_mat[1L, 2L])) m_mat[1L, 2L] else NA_character_',
      '    if (is.na(m_chr)) {',
      '      m_chr <- stringr::str_extract(',
      '        lead_chr,',
      '        "(?i)[+\\\\-−]?\\\\s*(?:(?:AU|US|NZ|CA|A)?\\\\$|£|€)\\\\s*\\\\d[\\\\d,]*(?:\\\\.\\\\d+)?\\\\s*(?:billion|million|b|m|k)?\\\\b"',
      '      )',
      '    }',
      '    if (is.na(m_chr)) {',
      '      return(list(value = NA_real_, status = "Other"))',
      '    }',
      '    ',
      '    scale_tok <- stringr::str_squish(stringr::str_extract(stringr::str_to_lower(m_chr), "(?:billion|million|b|m|k)\\\\s*$"))',
      '    mult_dbl <- dplyr::case_when(',
      '      scale_tok %in% c("billion", "b") ~ 1e9,',
      '      scale_tok %in% c("million", "m") ~ 1e6,',
      '      scale_tok == "k"                 ~ 1e3,',
      '      TRUE                             ~ 1',
      '    )',
      '    ',
      '    clean_num_chr <- stringr::str_replace_all(',
      '      m_chr,',
      '      "(?i)[+\\\\-−]|(?:au|us|nz|ca|a)?\\\\$|£|€|,|\\\\s|(?:billion|million|b|m|k)\\\\s*$",',
      '      ""',
      '    )',
      '    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))',
      '    if (is.na(val_dbl)) {',
      '      return(list(value = NA_real_, status = "Other"))',
      '    }',
      '    ',
      '    sign_dbl <- if (stringr::str_detect(m_chr, "^\\\\s*[\\\\-−]")) -1 else 1',
      '    list(value = sign_dbl * val_dbl * mult_dbl, status = "Numeric")'
    ),
    label = "Patch1_parse_ce_line_values"
  )
  
  # Patch 2: Ensure sum_tb carries .summary_row_id from the start of make_stage1_master_ls()
  lines <- replace_block(
    lines,
    after_pat = 'make_stage1_master_ls <- function(',
    start_pat = '  sum_tb  <- updated_inputs_ls$summary',
    end_pat   = '  sum_tb  <- updated_inputs_ls$summary',
    replacement_vec = c(
      '  sum_tb  <- updated_inputs_ls$summary',
      '  if (!".summary_row_id" %in% names(sum_tb)) {',
      '    sum_tb <- dplyr::mutate(sum_tb, .summary_row_id = dplyr::row_number())',
      '  }'
    ),
    label = "Patch2_sum_tb_row_id"
  )
  
  # Patch 3a: Preserve .summary_row_id in intervention_catalogue_tb
  lines <- replace_block(
    lines,
    after_pat = 'make_stage1_master_ls <- function(',
    start_pat = '    intervention_catalogue_tb <- intervention_unit_tb %>%',
    end_pat   = '      Intervention_Text = character(), Intervention_Label_Normalized = character()',
    replacement_vec = c(
      '    intervention_catalogue_tb <- intervention_unit_tb %>%',
      '      dplyr::group_by(.data$Paper_id) %>%',
      '      dplyr::mutate(Intervention_ID = dplyr::row_number()) %>%',
      '      dplyr::ungroup() %>%',
      '      dplyr::transmute(',
      '        Paper_id                      = .data$Paper_id,',
      '        .summary_row_id               = as.integer(.data$.summary_row_id),',
      '        Intervention_ID               = .data$Intervention_ID,',
      '        Intervention_Text             = stringr::str_squish(.data$Intervention_Text),',
      '        Intervention_Label_Normalized = stringr::str_squish(stringr::str_remove(stringr::str_to_lower(.data$Intervention_Text), ":$"))',
      '      ) %>%',
      '      dplyr::distinct()',
      '  } else {',
      '    intervention_unit_tb <- tibble::tibble(Paper_id = character(), .summary_row_id = integer(), Intervention_Text = character())',
      '    intervention_catalogue_tb <- tibble::tibble(',
      '      Paper_id = character(), .summary_row_id = integer(), Intervention_ID = integer(),',
      '      Intervention_Text = character(), Intervention_Label_Normalized = character()'
    ),
    label = "Patch3a_intervention_catalogue_row_id"
  )
  
  # Patch 3b: Row-scoped Metadata_Interventions + multi-arm Explicit_Intervention_Label
  lines <- replace_block(
    lines,
    after_pat = 'make_stage1_master_ls <- function(',
    start_pat = '  metadata_units_tb <- intervention_catalogue_tb %>%',
    end_pat   = '        TRUE ~ "Metadata_Linkage"',
    replacement_vec = c(
      '  intervention_link_tb <- result_label_tb %>%',
      '    dplyr::filter(',
      '      .data$Result_Entity_Type == "Intervention",',
      '      !is.na(.data$Result_Entity_Label),',
      '      stringr::str_detect(dplyr::coalesce(.data$Final_Result_Text, ""), ":"),',
      '      !stringr::str_detect(',
      '        stringr::str_to_lower(.data$Result_Entity_Label),',
      '        "^(?:compared\\\\s+to|versus|vs\\\\.?|relative\\\\s+to|against|base\\\\s*case|primary|sensitivity|scenario|model|overall|total)\\\\b"',
      '      )',
      '    ) %>%',
      '    dplyr::transmute(',
      '      Paper_id                    = .data$Paper_id,',
      '      Final_Result_Text           = .data$Final_Result_Text,',
      '      Explicit_Intervention_Label = .data$Result_Entity_Label',
      '    ) %>%',
      '    dplyr::distinct(.data$Paper_id, .data$Final_Result_Text, .keep_all = TRUE)',
      '  ',
      '  metadata_units_paper_tb <- intervention_catalogue_tb %>%',
      '    dplyr::group_by(.data$Paper_id) %>%',
      '    dplyr::summarise(',
      '      Paper_Metadata_Interventions = paste(sort(unique(.data$Intervention_Text)), collapse = " | "),',
      '      Paper_N_Interventions        = dplyr::n_distinct(.data$Intervention_Text),',
      '      .groups = "drop"',
      '    )',
      '  ',
      '  metadata_units_row_tb <- intervention_catalogue_tb %>%',
      '    dplyr::filter(!is.na(.data$.summary_row_id)) %>%',
      '    dplyr::group_by(.data$Paper_id, .data$.summary_row_id) %>%',
      '    dplyr::summarise(',
      '      Row_Metadata_Interventions = paste(sort(unique(.data$Intervention_Text)), collapse = " | "),',
      '      Row_N_Interventions        = dplyr::n_distinct(.data$Intervention_Text),',
      '      .groups = "drop"',
      '    )',
      '  ',
      '  comparator_metadata_tb <- if (!is.null(ext_tb) && "Comparator" %in% names(ext_tb)) {',
      '    ext_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Comparator_Metadata = as.character(.data$Comparator)) %>%',
      '      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)',
      '  } else if ("Comparator" %in% names(sum_tb)) {',
      '    sum_tb %>% dplyr::transmute(Paper_id = as.character(.data$Paper_id), Comparator_Metadata = as.character(.data$Comparator)) %>%',
      '      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)',
      '  } else {',
      '    tibble::tibble(Paper_id = character(), Comparator_Metadata = character())',
      '  }',
      '  ',
      '  # 7. Assemble & deduplicate economic evaluation units (preserving .summary_row_id)',
      '  has_sum_row_id <- ".summary_row_id" %in% names(final_normalized_tb)',
      '  ',
      '  economic_evaluation_unit_tb <- final_normalized_tb %>%',
      '    dplyr::filter(!is.na(.data$Statistic_Type)) %>%',
      '    dplyr::transmute(',
      '      .summary_row_id           = if (has_sum_row_id) as.integer(.data$.summary_row_id) else NA_integer_,',
      '      Paper_id                  = .data$Paper_id,',
      '      Evaluation_Method         = .data$`Evaluation methods`,',
      '      Perspective               = .data$Normalized_Perspective,',
      '      Time_Horizon              = .data$Time_Horizon,',
      '      Outcome_Measure           = .data$Result_Dimension,',
      '      Statistic_Type            = .data$Statistic_Type,',
      '      Cost_Effectiveness_Value  = .data$Final_Result_Value,',
      '      Cost_Effectiveness_Status = .data$Final_Result_Status,',
      '      CI_Lower_Value_Adjusted   = .data$CI_Lower_Value_Adjusted,',
      '      CI_Upper_Value_Adjusted   = .data$CI_Upper_Value_Adjusted,',
      '      CI_Lower_Status           = .data$CI_Lower_Status,',
      '      CI_Upper_Status           = .data$CI_Upper_Status,',
      '      Final_Result_Text         = .data$Final_Result_Text',
      '    ) %>%',
      '    dplyr::left_join(comparison_link_tb,      by = c("Paper_id", "Final_Result_Text")) %>%',
      '    dplyr::left_join(intervention_link_tb,    by = c("Paper_id", "Final_Result_Text")) %>%',
      '    dplyr::left_join(metadata_units_row_tb,   by = c("Paper_id", ".summary_row_id")) %>%',
      '    dplyr::left_join(metadata_units_paper_tb, by = "Paper_id") %>%',
      '    dplyr::left_join(comparator_metadata_tb,  by = "Paper_id") %>%',
      '    dplyr::mutate(',
      '      Metadata_Interventions = dplyr::coalesce(.data$Row_Metadata_Interventions, .data$Paper_Metadata_Interventions),',
      '      .n_row_int             = dplyr::coalesce(.data$Row_N_Interventions, .data$Paper_N_Interventions, 1L),',
      '      Final_Intervention = dplyr::case_when(',
      '        !is.na(.data$Comparison_Intervention_Label) ~ .data$Comparison_Intervention_Label,',
      '        .data$.n_row_int > 1L & !is.na(.data$Explicit_Intervention_Label) ~ .data$Explicit_Intervention_Label,',
      '        TRUE ~ .data$Metadata_Interventions',
      '      ),',
      '      Final_Comparator   = dplyr::coalesce(.data$Comparison_Comparator_Label,   .data$Comparator_Metadata),',
      '      Evaluation_Assembly_Mode = dplyr::case_when(',
      '        !is.na(.data$Comparison_Comparator_Label) ~ "Explicit_Comparison",',
      '        .data$.n_row_int > 1L & !is.na(.data$Explicit_Intervention_Label) ~ "Explicit_Intervention",',
      '        stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "^\\\\$|^Dominant|^Dominated") ~ "Result_Only",',
      '        TRUE ~ "Metadata_Linkage"'
    ),
    label = "Patch3b_multi_arm_linkage"
  )
  
  # Patch 4: Guard Sequence_Linkage to strict 1:1 (multi-arm costs defer to Stage 2 label-aware parser)
  lines <- replace_block(
    lines,
    after_pat = 'make_stage1_master_ls <- function(',
    start_pat = '      dplyr::mutate(Cost_Linkage_Method = dplyr::if_else(!is.na(.data$Costs) & .data$Comparisons == .data$Costs, "Sequence", "Default"))',
    end_pat   = '      dplyr::mutate(Cost_Linkage_Method = dplyr::if_else(!is.na(.data$Costs) & .data$Comparisons == .data$Costs, "Sequence", "Default"))',
    replacement_vec = c(
      '      dplyr::mutate(Cost_Linkage_Method = dplyr::if_else(!is.na(.data$Costs) & .data$Comparisons == 1L & .data$Costs == 1L, "Sequence", "Default"))'
    ),
    label = "Patch4_guard_sequence_linkage"
  )
  
  # Patch 5: Fix duplicate Source_Comparison_Status.x/.y in make_warning_flagged_candidates_tb()
  lines <- replace_block(
    lines,
    after_pat     = 'make_warning_flagged_candidates_tb <- function(',
    start_pat     = '  if (!is.null(ce_comparison_tb) && nrow(ce_comparison_tb) > 0L) {',
    end_pat       = '  queue_tb',
    end_exact_lgl = TRUE,
    replacement_vec = c(
      '  if (!is.null(ce_comparison_tb) && nrow(ce_comparison_tb) > 0L) {',
      '    join_keys <- intersect(',
      '      names(queue_tb),',
      '      c("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type", "Final_Intervention", "Final_Comparator")',
      '    )',
      '    join_keys <- intersect(join_keys, names(ce_comparison_tb))',
      '    add_cols <- setdiff(',
      '      intersect(c("Source_Comparison_Status", "Ext_CE_Value", "Ext_CE_Status", "Ext_CE_Text"), names(ce_comparison_tb)),',
      '      names(queue_tb)',
      '    )',
      '    if (length(add_cols) > 0L && length(join_keys) > 0L) {',
      '      queue_tb <- queue_tb %>%',
      '        dplyr::left_join(',
      '          ce_comparison_tb %>%',
      '            dplyr::select(dplyr::all_of(c(join_keys, add_cols))) %>%',
      '            dplyr::distinct(dplyr::across(dplyr::all_of(join_keys)), .keep_all = TRUE),',
      '          by = join_keys',
      '        )',
      '    }',
      '  }',
      '  ',
      '  queue_tb'
    ),
    label = "Patch5_warning_queue_join"
  )
  
  writeLines(lines, dst_path)
  parse(file = dst_path)
  message("Written and syntax-verified: ", dst_path)
  invisible(dst_path)
}

# 1. Build R/functions_v3.R and load into isolated v3_env
patch_he_functions_v3()
v3_env <- new.env(parent = parent.env(.GlobalEnv))
sys.source("R/functions_v3.R", envir = v3_env)

# 2. Run clean 37-paper baseline in v3_env
config_v3 <- v3_env$make_he_pipeline_config_ls(
  extraction_scope_chr    = "full",
  macro_cache_path_chr    = file.path(path_to_output_1L_chr, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls      = v3_env$make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb  = NULL,
  qa_overrides_tb         = NULL,
  study_meta_overrides_tb = NULL
)

pipe_v3 <- v3_env$make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = v3_env$make_stage1_master_ls,
  config_ls            = config_v3,
  stop_after_stage_chr = "stage4_harmonise"
)

# 3. Side-by-side comparison: v2 (pipe_ls) vs v3 (pipe_v3)
cat("\n=== KPI COMPARISON (v2 vs v3) ===\n")
print(dplyr::bind_rows(
  dplyr::mutate(pipe_ls$stage4_ls$kpi_tb, Version = "v2"),
  dplyr::mutate(pipe_v3$stage4_ls$kpi_tb, Version = "v3")
) %>% dplyr::relocate("Version"), width = Inf)

cat("\n=== STAGE 4 IMPLAUSIBLE CONVERSIONS (v3) ===\n")
pipe_v3$stage4_ls$conversion_audit_tb %>%
  dplyr::filter(.data$Audit_Status == "Implausible_Conversion") %>%
  print(n = Inf, width = Inf)

cat("\n=== RECOVERED ARMS: 436, 440, 549, 551 (v3) ===\n")
# pipe_v3$stage2_ls$qa_audit_tb %>%
#   dplyr::filter(as.character(.data$Paper_id) %in% c("436", "440", "549", "551")) %>%
#   dplyr::select("Paper_id", "Final_Intervention", "Perspective", "Outcome_Measure",
#                 "Statistic_Type", "Incremental_Cost", "Incremental_Outcome",
#                 "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "QA_Flags") %>%
#   print(n = Inf, width = Inf)
# 
# cat("\n=== SEQUENCE-LINKAGE PAPERS: 432, 438, 499, 504 (v3) ===\n")
# pipe_v3$stage2_ls$qa_audit_tb %>%
#   dplyr::filter(as.character(.data$Paper_id) %in% c("432", "438", "499", "504")) %>%
#   dplyr::select("Paper_id", "Final_Intervention", "Final_Comparator", "Outcome_Measure",
#                 "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
#                 "Cost_Match_Confidence", "QA_Flags") %>%
#   print(n = Inf, width = Inf)
# 
# cat("\n=== EXT_CE_STATUS CHECK (431, 438) & DUPLICATE COL CHECK ===\n")
# pipe_v3$stage1_ls$ce_comparison_tb %>%
#   dplyr::filter(as.character(.data$Paper_id) %in% c("431", "438")) %>%
#   dplyr::select("Paper_id", "Final_Intervention", "Perspective", "Time_Horizon",
#                 "Cost_Effectiveness_Value", "Ext_CE_Value", "Ext_CE_Status", "Source_Comparison_Status") %>%
#   print(n = Inf, width = Inf)
# 
# cat("Warning queue .x/.y columns:",
#     paste(grep("\\.[xy]$", names(pipe_v3$review_gates$gate1_ontology_and_grain$warning_queue_tb), value = TRUE), collapse = ", "), "\n")
# 
# ######
# 1. Recovered arms (436, 440, 549, 551) + check for any remaining pipe-concatenated Final_Intervention
cat("\n=== 1. RECOVERED ARMS: 436, 440, 549, 551 (v3) ===\n")
pipe_v3$stage2_ls$qa_audit_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("436", "440", "549", "551")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Perspective", "Time_Horizon", "Outcome_Measure",
    "Incremental_Cost", "Incremental_Outcome",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

cat("\n=== 1b. REMAINING PIPE-CONCATENATED Final_Intervention (v3) ===\n")
pipe_v3$stage1_ls$master_tb %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|")) %>%
  dplyr::count(.data$Paper_id, .data$Final_Intervention, name = "Master_Rows") %>%
  print(n = Inf, width = Inf)

# 2. Sequence-linkage papers (432, 438, 499, 504): verify fixes & zero regressions
cat("\n=== 2. SEQUENCE-LINKAGE PAPERS: 432, 438, 499, 504 (v3) ===\n")
pipe_v3$stage2_ls$qa_audit_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("432", "438", "499", "504")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Final_Comparator", "Outcome_Measure",
    "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
    "Cost_Match_Confidence", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

# 3. Gate 2 QA flag comparison (v2 vs v3) & full v3 flagged list
cat("\n=== 3. GATE 2 QA SUMMARY (v2 vs v3) ===\n")
dplyr::full_join(
  dplyr::rename(pipe_ls$review_gates$gate2_extraction_qa$qa_summary_tb, v2_n = "n"),
  dplyr::rename(pipe_v3$review_gates$gate2_extraction_qa$qa_summary_tb, v3_n = "n"),
  by = "QA_Flags"
) %>%
  print(n = Inf, width = Inf)

cat("\n=== 3b. ALL FLAGGED ROWS IN v3 (Stage 2 + Stage 4) ===\n")
pipe_v3$stage4_ls$master_ci_tb %>%
  dplyr::filter(!is.na(.data$QA_Flags)) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Perspective", "Time_Horizon",
    "Outcome_Measure", "Statistic_Type", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

# 4. Ext_CE_Status fix (corpus-wide + 431/438) & duplicate .x/.y column check
cat("\n=== 4. EXT_CE_STATUS CORPUS-WIDE (v2 vs v3) ===\n")
dplyr::full_join(
  dplyr::count(pipe_ls$stage1_ls$ce_comparison_tb, .data$Ext_CE_Status, name = "v2_n"),
  dplyr::count(pipe_v3$stage1_ls$ce_comparison_tb, .data$Ext_CE_Status, name = "v3_n"),
  by = "Ext_CE_Status"
) %>%
  print(n = Inf, width = Inf)

cat("\n--- 431 & 438 ce_comparison_tb (v3) ---\n")
pipe_v3$stage1_ls$ce_comparison_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("431", "438")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Perspective", "Time_Horizon",
    "Cost_Effectiveness_Value", "Ext_CE_Value", "Ext_CE_Status", "Source_Comparison_Status"
  ))) %>%
  print(n = Inf, width = Inf)

cat("\nWarning queue .x/.y columns:",
    paste(grep("\\.[xy]$", names(pipe_v3$review_gates$gate1_ontology_and_grain$warning_queue_tb), value = TRUE), collapse = ", "), "\n")
##### MORE CHECKS
# 1. Recovered arms for 436 & 440 + remaining pipe-concatenated rows
cat("\n=== 1. RECOVERED ARMS: 436 & 440 (v3) ===\n")
pipe_v3$stage2_ls$qa_audit_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("436", "440")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Perspective", "Outcome_Measure",
    "Incremental_Cost", "Incremental_Outcome",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

cat("\n=== 1b. REMAINING PIPE-CONCATENATED Final_Intervention (v3) ===\n")
pipe_v3$stage1_ls$master_tb %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$Final_Intervention, ""), "\\|")) %>%
  dplyr::count(.data$Paper_id, .data$Final_Intervention, name = "Master_Rows") %>%
  print(n = Inf, width = Inf)

# 2. Check Paper 549 INMB point vs CI values (confirm unscaled million CI hypothesis)
cat("\n=== 2. PAPER 549 CE_POINT_OUTSIDE_CI VALUES ===\n")
pipe_v3$stage4_ls$master_ci_tb %>%
  dplyr::filter(as.character(.data$Paper_id) == "549", .data$Statistic_Type == "INMB") %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Final_Intervention", "Perspective",
    "Cost_Effectiveness_Value", "CE_CI_Lower", "CE_CI_Upper", "Final_Result_Text", "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

# 3. Inspect remaining 5 non-549/551 Gate 2 flagged papers (435, 462, 491, 571, 660)
cat("\n=== 3. REMAINING GATE 2 PAPERS: 435, 462, 491, 571, 660 ===\n")
pipe_v3$stage2_ls$qa_audit_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("435", "462", "491", "571", "660"),
                !is.na(.data$QA_Flags)) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure", "QA_Flags",
    "Master_Orig_Cost", "Ext_Matched_Cost", "Matched_Cost_Ext_Text",
    "Master_Orig_Outcome", "Ext_Matched_Outcome", "Matched_Outcome_Ext_Text",
    "Master_Orig_CE", "Ext_Matched_CE", "Matched_CE_Ext_Text"
  ))) %>%
  print(n = Inf, width = Inf)
####
fn_v3 <- readLines("R/functions_v3.R", warn = FALSE)

# 1. Inspect transform_to_scaled_final_results() for the unscaled CI bug
idx_sc <- grep("^transform_to_scaled_final_results\\s*<-\\s*function", fn_v3)[1L]
cat("=== 1. transform_to_scaled_final_results() ===\n")
for (i in idx_sc:min(length(fn_v3), idx_sc + 55L)) cat(sprintf("L%5d: %s\n", i, fn_v3[i]))

# 2. Inspect Stage 1 cost extraction for 491, 571, 660
cat("\n=== 2. STAGE 1 cost_final_tb FOR 491, 571, 660 ===\n")
pipe_v3$review_gates$gate1_ontology_and_grain$stage1_diag_ls$cost_final_tb %>%
  dplyr::filter(as.character(.data$Paper_id) %in% c("491", "571", "660")) %>%
  print(n = Inf, width = Inf)

# 3. Raw summary & extended text for the 5 remaining Gate 2 papers
sum_ce_col <- grep("cost[- ]effectiveness|icer", names(raw_data_repaired_ls$summary), ignore.case = TRUE, value = TRUE)[1L]
for (pid in c("435", "462", "491", "571", "660")) {
  cat("\n============================================================\n")
  cat("PAPER:", pid, "\n")
  sr <- dplyr::filter(raw_data_repaired_ls$summary,  as.character(.data$Paper_id) == pid)
  er <- dplyr::filter(raw_data_repaired_ls$extended, as.character(.data$paper_id) == pid)
  cat("[SUMMARY CE]\n")
  for (k in seq_len(nrow(sr))) cat(sprintf("  Row %d: %s\n", k, sr[[sum_ce_col]][[k]]))
  cat("[EXTENDED RESULTS]\n", er$Results[[1L]], "\n", sep = "")
}
#### Patch 6
# 1. Patch 6: Propagate point-estimate scale (e.g. "million") to unscaled CI bounds in R/functions_v3.R
add_patch6_ci_scale <- function(path = "R/functions_v3.R") {
  lines <- readLines(path, warn = FALSE)
  a <- grep('^transform_to_scaled_final_results <- function\\(', lines)
  if (length(a) != 1L) stop("Expected 1 transform_to_scaled_final_results() definition.", call. = FALSE)
  s <- a + grep('      CI_Lower_Value_Adjusted = make_scaled_numeric_values\\(', lines[a:length(lines)])[1L] - 1L
  e <- s + grep('^\\}$', lines[s:length(lines)])[1L] - 1L
  
  replacement <- c(
    '      .pt_mult_tmp = dplyr::coalesce(unname(scale_multipliers_dbl[Final_Result_Value_Scale]), 1),',
    '      .ci_lo_scale_eff = dplyr::if_else(',
    '        (is.na(CI_Lower_Value_Scale) | !nzchar(CI_Lower_Value_Scale)) &',
    '          !is.na(Final_Result_Value_Scale) & nzchar(Final_Result_Value_Scale) &',
    '          .pt_mult_tmp > 1 & !is.na(CI_Lower_Value) & abs(CI_Lower_Value) < .pt_mult_tmp,',
    '        Final_Result_Value_Scale,',
    '        CI_Lower_Value_Scale',
    '      ),',
    '      .ci_hi_scale_eff = dplyr::if_else(',
    '        (is.na(CI_Upper_Value_Scale) | !nzchar(CI_Upper_Value_Scale)) &',
    '          !is.na(Final_Result_Value_Scale) & nzchar(Final_Result_Value_Scale) &',
    '          .pt_mult_tmp > 1 & !is.na(CI_Upper_Value) & abs(CI_Upper_Value) < .pt_mult_tmp,',
    '        Final_Result_Value_Scale,',
    '        CI_Upper_Value_Scale',
    '      ),',
    '      CI_Lower_Value_Adjusted = make_scaled_numeric_values(',
    '        values_dbl = CI_Lower_Value,',
    '        scales_chr = .ci_lo_scale_eff,',
    '        scale_multipliers_dbl = scale_multipliers_dbl',
    '      ),',
    '      CI_Upper_Value_Adjusted = make_scaled_numeric_values(',
    '        values_dbl = CI_Upper_Value,',
    '        scales_chr = .ci_hi_scale_eff,',
    '        scale_multipliers_dbl = scale_multipliers_dbl',
    '      ),',
    '      Final_Result_Text = dplyr::coalesce(',
    '        Expanded_Dimension_Text,',
    '        Categorical_Result_Text,',
    '        Point_Estimate_Text',
    '      )',
    '    ) %>%',
    '    dplyr::select(-".pt_mult_tmp", -".ci_lo_scale_eff", -".ci_hi_scale_eff")',
    '}'
  )
  
  lines <- c(lines[seq_len(s - 1L)], replacement, lines[seq.int(e + 1L, length(lines))])
  writeLines(lines, path)
  parse(file = path)
  message(sprintf("[OK] Patch6_ci_scale_propagation (L%d-L%d) syntax-verified: %s", s, e, path))
}

add_patch6_ci_scale()

# 2. Reload v3_env and re-run pipe_v3
v3_env <- new.env(parent = parent.env(.GlobalEnv))
sys.source("R/functions_v3.R", envir = v3_env)

config_v3 <- v3_env$make_he_pipeline_config_ls(
  extraction_scope_chr    = "full",
  macro_cache_path_chr    = file.path(path_to_output_1L_chr, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls      = v3_env$make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb  = NULL,
  qa_overrides_tb         = NULL,
  study_meta_overrides_tb = NULL
)

pipe_v3 <- v3_env$make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = v3_env$make_stage1_master_ls,
  config_ls            = config_v3,
  stop_after_stage_chr = "stage4_harmonise"
)

cat("\n=== KPI COMPARISON (v2 vs v3+Patch6) ===\n")
print(dplyr::bind_rows(
  dplyr::mutate(pipe_ls$stage4_ls$kpi_tb, Version = "v2"),
  dplyr::mutate(pipe_v3$stage4_ls$kpi_tb, Version = "v3+p6")
) %>% dplyr::relocate("Version"), width = Inf)

cat("\n=== GATE 2 QA SUMMARY (v3+Patch6) ===\n")
print(pipe_v3$review_gates$gate2_extraction_qa$qa_summary_tb, n = Inf, width = Inf)

cat("\n=== PAPER 549 INMB VERIFICATION ===\n")
pipe_v3$stage4_ls$master_ci_tb %>%
  dplyr::filter(as.character(.data$Paper_id) == "549", .data$Statistic_Type == "INMB", !is.na(.data$Cost_Effectiveness_Value)) %>%
  dplyr::select("Final_Intervention", "Perspective", "Cost_Effectiveness_Value", "CE_CI_Lower", "CE_CI_Upper", "QA_Flags") %>%
  print(n = Inf, width = Inf)

# 3. Quick 15-line locator for Stage 1 Cost_Saving / Intervention_Cost sign assignment (571, 660)
cat("\n=== STAGE 1 COST SIGN LOGIC LOCATOR ===\n")
fn_v3 <- readLines("R/functions_v3.R", warn = FALSE)
for (h in grep("Cost_Saving|Intervention_Cost", fn_v3)) {
  cat(sprintf("L%5d: %s\n", h, fn_v3[h]))
}

############### NEXT BIT
###
fn_v3 <- readLines("R/functions_v3.R", warn = FALSE)

# 1. Locate where cost_final_tb is built inside make_stage1_master_ls()
cat("=== 1. cost_final_tb BUILD LOCATOR ===\n")
c_hits <- grep("cost_final_tb\\s*<-", fn_v3)
for (h in c_hits) {
  for (i in max(1L, h - 10L):min(length(fn_v3), h + 45L)) {
    cat(sprintf("L%5d: %s\n", i, fn_v3[i]))
  }
}

# 2. Locate any sign-extraction helper used for extended costs (why 571 became -240 and 660 stayed +46M)
cat("\n=== 2. COST VALUE / SIGN HELPER LOCATOR ===\n")
for (h in grep("extract_cost|get_cost|Cost_Value|cost_saving|Cost_Saving", fn_v3, ignore.case = FALSE)) {
  if (h < 8700) cat(sprintf("L%5d: %s\n", h, fn_v3[h]))
}

# 3. Print exact override function signatures/expected columns (for finalizing 431, 432, 435, 462, 491, 571, 660)
cat("\n=== 3. OVERRIDE SCHEMAS ===\n")
idx_qa <- grep("^transform_with_he_qa_overrides\\s*<-\\s*function", fn_v3)[1L]
cat("--- transform_with_he_qa_overrides (L", idx_qa, ") ---\n", sep = "")
for (i in idx_qa:min(length(fn_v3), idx_qa + 55L)) cat(sprintf("L%5d: %s\n", i, fn_v3[i]))

idx_ce <- grep("ce_source_overrides_tb", fn_v3)
cat("\n--- ce_source_overrides_tb usage ---\n")
for (h in head(idx_ce, 15)) cat(sprintf("L%5d: %s\n", h, fn_v3[h]))

####
####
####
fn_v3 <- readLines("R/functions_v3.R", warn = FALSE)

cat("=== 1. transform_with_he_qa_overrides() MATCH & APPLY (L9724-L9775) ===\n")
for (i in 9724:min(length(fn_v3), 9775L)) cat(sprintf("L%5d: %s\n", i, fn_v3[i]))

cat("\n=== 2. get_cost_direction() (L1283-L1308) ===\n")
for (i in 1283:min(length(fn_v3), 1308L)) cat(sprintf("L%5d: %s\n", i, fn_v3[i]))

####
#### Promotion Time
####
# 1. Back up R/functions.R and promote validated R/functions_v3.R
stopifnot(file.exists("R/functions_v3.R"))
parse(file = "R/functions_v3.R")
backup_path <- sprintf("R/functions_v2_backup_%s.R", format(Sys.time(), "%Y%m%d_%H%M%S"))
file.copy("R/functions.R", backup_path, overwrite = TRUE)
file.copy("R/functions_v3.R", "R/functions.R", overwrite = TRUE)
message("Promoted R/functions_v3.R -> R/functions.R (backup: ", backup_path, ")")

# Reload R/functions.R cleanly
sys.source("R/functions.R", envir = .GlobalEnv)

# 2. Construct qa_overrides_tb for verified discrepancies across the 37-paper cut
#    - 431 (Societal, 1-year, QALY): Summary copy-pasted $278,867 onto Societal 1-yr; Extended reports Dominant
#    - 432 (Psy vs Psy+CBT, QALY & MADRS): Extended reports Group 3 vs Group 2 (+7,798 -> reversed -7,798 for Psy vs Psy+CBT)
#    - 435 (Societal, 1-year, K10): Master $1,431 (1.176x of A$1,217) is accurate; Stage 2 matched 6mth $1,478
#    - 462 (Societal, PSP): Stage 2 matched Societal 0.489 (CI -3.707 to 4.624) vs Master 0.504
#    - 491 (Healthcare, QALY): Master -407.3 Total_Cost (CI -475.0 to -338.6) vs Stage 2 healthcare utilisation -772.1
#    - 571 (Healthcare): Stage 1 negated AU$240 intervention cost to -240; restore +240
#    - 660 (Societal, QALY & ROI): Stage 1 kept A$46.0M cost savings positive (+46M); Stage 2 matched -46M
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
  "660", "contains:CBT", NA_character_, "Societal", NA_character_, "ROI", "Incremental_Cost", "-46000000"
)

# Optional: persist CSV alongside your other override files if you load overrides from disk
# readr::write_csv(qa_overrides_tb, file.path(path_to_output_1L_chr, "qa_overrides_v3_37papers.csv"))

# 3. Re-run pipeline with promoted R/functions.R and qa_overrides_tb
config_final <- make_he_pipeline_config_ls(
  extraction_scope_chr    = "full",
  macro_cache_path_chr    = file.path(path_to_output_1L_chr, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls      = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb  = NULL,
  qa_overrides_tb         = qa_overrides_tb,
  study_meta_overrides_tb = NULL
)

pipe_final <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = config_final,
  stop_after_stage_chr = "stage4_harmonise"
)

cat("\n=== FINAL KPI TABLE (37 PAPERS) ===\n")
print(pipe_final$stage4_ls$kpi_tb, width = Inf)

cat("\n=== REMAINING STAGE 4 IMPLAUSIBLE CONVERSIONS ===\n")
pipe_final$stage4_ls$conversion_audit_tb %>%
  dplyr::filter(.data$Audit_Status == "Implausible_Conversion") %>%
  print(n = Inf, width = Inf)

cat("\n=== REMAINING DISAGREE / IMPLAUSIBLE FLAGS ===\n")
pipe_final$stage4_ls$master_ci_tb %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "DISAGREE|IMPLAUSIBLE")) %>%
  dplyr::select("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type", "QA_Flags") %>%
  print(n = Inf, width = Inf)

###
### Diagnostic
###
# 1. Inspect the 7 DISAGREE/IMPLAUSIBLE rows in master_ci_tb after qa_overrides_tb
pipe_final$stage4_ls$master_ci_tb %>%
  dplyr::filter(stringr::str_detect(dplyr::coalesce(.data$QA_Flags, ""), "DISAGREE|IMPLAUSIBLE")) %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type",
    "Incremental_Cost", "Cost_Point_Source",
    "Incremental_Outcome", "Outcome_Point_Source",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "CE_Point_Source",
    "QA_Flags"
  ))) %>%
  print(n = Inf, width = Inf)

# 2. Inspect make_he_qa_audit_tb() to see how QA_Flags and QA_Override are evaluated
fn_lines <- readLines("R/functions.R", warn = FALSE)
idx_qa_aud <- grep("^make_he_qa_audit_tb\\s*<-\\s*function", fn_lines)[1L]
if (!is.na(idx_qa_aud)) {
  for (i in idx_qa_aud:min(length(fn_lines), idx_qa_aud + 95L)) {
    cat(sprintf("L%5d: %s\n", i, fn_lines[i]))
  }
} else {
  for (h in grep("QA_Override|DISAGREE|IMPLAUSIBLE", fn_lines)) {
    cat(sprintf("L%5d: %s\n", h, fn_lines[h]))
  }
}
###
### Fix test
###
# 1. Check row match counts per rule in qa_overrides_tb against master_ci_tb
out_tb <- pipe_final$stage4_ls$master_ci_tb
has_comp_col <- "Final_Comparator" %in% names(qa_overrides_tb)

match_counts <- purrr::map_int(seq_len(nrow(qa_overrides_tb)), function(i) {
  ov <- qa_overrides_tb[i, ]
  int_ok <- if (!"Final_Intervention" %in% names(ov) || is.na(ov$Final_Intervention)) {
    rep(TRUE, nrow(out_tb))
  } else if (stringr::str_starts(ov$Final_Intervention, "contains:")) {
    stringr::str_detect(dplyr::coalesce(out_tb$Final_Intervention, ""),
                        stringr::fixed(stringr::str_remove(ov$Final_Intervention, "^contains:")))
  } else {
    dplyr::coalesce(out_tb$Final_Intervention, "") == ov$Final_Intervention
  }
  comp_ok <- if (!has_comp_col || is.na(ov$Final_Comparator)) {
    rep(TRUE, nrow(out_tb))
  } else if (stringr::str_starts(ov$Final_Comparator, "contains:")) {
    stringr::str_detect(dplyr::coalesce(out_tb$Final_Comparator, ""),
                        stringr::fixed(stringr::str_remove(ov$Final_Comparator, "^contains:")))
  } else {
    dplyr::coalesce(out_tb$Final_Comparator, "") == ov$Final_Comparator
  }
  sum(
    as.character(out_tb$Paper_id) == as.character(ov$Paper_id) &
      (!"Perspective" %in% names(ov) || is.na(ov$Perspective) | dplyr::coalesce(out_tb$Perspective, "") == ov$Perspective) &
      (!"Time_Horizon" %in% names(ov) || is.na(ov$Time_Horizon) | dplyr::coalesce(out_tb$Time_Horizon, "") == ov$Time_Horizon) &
      (!"Outcome_Measure" %in% names(ov) || is.na(ov$Outcome_Measure) | dplyr::coalesce(out_tb$Outcome_Measure, "") == ov$Outcome_Measure) &
      int_ok & comp_ok
  )
})

print(dplyr::mutate(qa_overrides_tb, Matched_Rows = match_counts), n = Inf, width = Inf)

# 2. Run through stage5_export and inspect exported Value Catalogue structure
pipe_stage5 <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = config_final,
  stop_after_stage_chr = "stage5_export"
)

str(pipe_stage5$stage5_ls, max.level = 2)
###
###
###
# 1. Inspect pipe_stage5 structure & names
cat("=== 1. NAMES IN pipe_stage5 ===\n")
print(names(pipe_stage5))
print(str(pipe_stage5, max.level = 2))

# 2. Locate stage5 / export / value_catalogue functions & stop_after_stage_chr handling in R/functions.R
fn_lines <- readLines("R/functions.R", warn = FALSE)
cat("\n=== 2. STAGE 5 / EXPORT / CATALOGUE LOCATOR ===\n")
s5_hits <- grep("stage5|value_catalogue|Value Catalogue|stop_after_stage_chr", fn_lines, ignore.case = TRUE)
for (h in head(s5_hits, 40)) {
  cat(sprintf("L%5d: %s\n", h, fn_lines[h]))
}

# 3. Fix rule 14 (660 ROI has Outcome_Measure = NA in master_ci_tb)
qa_overrides_tb$Outcome_Measure[14L] <- NA_character_

###
### More diagnostics
###
fn_lines <- readLines("R/functions.R", warn = FALSE)
for (i in 5380:min(length(fn_lines), 5405L)) cat(sprintf("L%5d: %s\n", i, fn_lines[i]))

# Re-run with fixed rule 14 (660 ROI Outcome_Measure = NA) and inspect harmonised Value Catalogue rows
qa_overrides_tb$Outcome_Measure[14L] <- NA_character_
config_v3_clean <- make_he_pipeline_config_ls(
  extraction_scope_chr    = "full",
  macro_cache_path_chr    = file.path(path_to_output_1L_chr, "macro_index_2024_snapshot.rds"),
  stage1_ontology_ls      = make_stage1_ontology_ls(outcome_grammar_paper_ids_ls = list()),
  ce_source_overrides_tb  = NULL,
  qa_overrides_tb         = qa_overrides_tb,
  study_meta_overrides_tb = NULL
)

pipe_v3_clean <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = config_v3_clean,
  stop_after_stage_chr = "stage4_harmonise"
)

value_catalogue_baseline_tb <- pipe_v3_clean$stage4_ls$master_ci_tb %>%
  dplyr::select(dplyr::any_of(c(
    "Paper_id", "Author_Year", "Final_Intervention", "Final_Comparator",
    "Perspective", "Time_Horizon", "Outcome_Measure", "Statistic_Type",
    "Incremental_Cost", "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source",
    "Incremental_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "CE_CI_Lower", "CE_CI_Upper", "CE_Point_Source",
    "QA_Flags"
  )))

cat("Value Catalogue baseline rows:", nrow(value_catalogue_baseline_tb),
    "| Papers:", dplyr::n_distinct(value_catalogue_baseline_tb$Paper_id), "\n")
#
# Make UPDATED QA table
#
# 1. Save validated baseline artifacts
out_dir <- path_to_output_1L_chr
saveRDS(value_catalogue_baseline_tb, file.path(out_dir, "value_catalogue_baseline_37papers.rds"))
readr::write_csv(value_catalogue_baseline_tb, file.path(out_dir, "value_catalogue_baseline_37papers.csv"))
readr::write_csv(qa_overrides_tb, file.path(out_dir, "qa_overrides_v3_37papers.csv"))

# 2. Optional: run full pipeline through Stage 5 visual compare & HTML report
pipe_stage5_full <- make_he_pipeline_results_ls(
  raw_data_ls          = raw_data_repaired_ls,
  assemble_master_fn   = make_stage1_master_ls,
  config_ls            = config_v3_clean,
  stop_after_stage_chr = "stage5_export",
  html_out_path_chr    = file.path(out_dir, "qa_visual_compare_37papers.html"),
  open_browser_lgl     = FALSE
)

cat("Exported rows:", nrow(pipe_stage5_full$visual_compare_tb),
    "| Papers:", dplyr::n_distinct(pipe_stage5_full$visual_compare_tb$Paper_id), "\n")
