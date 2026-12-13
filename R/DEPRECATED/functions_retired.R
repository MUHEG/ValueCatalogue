# =============================================================================
# Archived / Retired Functions (extracted 2026-12-13 13:56)
# Source: functions.R
# Count:  37 function(s)
# =============================================================================

# [Retired from functions.R: lines 58-77]
get_assembly_strategy <- function(
    result_entity_grammar_chr
) {
  
  dplyr::case_when(
    
    result_entity_grammar_chr ==
      "Comparison" ~
      "Comparison_Driven",
    
    result_entity_grammar_chr ==
      "Intervention" ~
      "Intervention_Driven",
    
    TRUE ~
      "Metadata_Driven"
    
  )
  
}

# [Retired from functions.R: lines 1731-1743]
get_cost_value <- function(
    cost_text_chr
) {
  
  parsed_ls <-
    
    get_numeric_result(
      cost_text_chr
    )
  
  parsed_ls$value
  
}

# [Retired from functions.R: lines 1924-1950]
get_dimension_clause <- function(
    text_chr,
    dimension_chr
) {
  
  parts_chr <-
    
    stringr::str_split(
      text_chr,
      "\\s+(?:and|&)\\s+"
    )[[1]]
  
  hit_chr <-
    
    parts_chr[
      stringr::str_detect(
        parts_chr,
        dimension_chr
      )
    ]
  
  if (length(hit_chr))
    hit_chr[1]
  else
    NA_character_
  
}

# [Retired from functions.R: lines 2217-2380]
get_entity_short_label <- function(
    entity_label_chr,
    category_prefixes_chr = c(
      "Psychotherapy"
    )
) {
  
  if (is.na(entity_label_chr)) {
    return(NA_character_)
  }
  
  entity_label_chr <-
    stringr::str_squish(
      entity_label_chr
    )
  
  # Rule 1 ---------------------------------------------------------
  # Acronym in brackets
  # Family-based treatment (FBT)
  # --> FBT
  
  acronym_chr <-
    
    stringr::str_extract(
      entity_label_chr,
      "(?<=\\()[A-Z][A-Z0-9\\-+ ]{1,20}(?=\\))"
    )
  
  if (!is.na(acronym_chr)) {
    
    return(
      
      stringr::str_squish(
        acronym_chr
      )
      
    )
    
  }
  
  # Rule 2 ---------------------------------------------------------
  # Category-prefixed intervention labels
  #
  # Psychotherapy: TF-CBT (...)
  # --> TF-CBT
  
  if (
    stringr::str_detect(
      entity_label_chr,
      ":"
    )
  ) {
    
    prefix_chr <-
      
      stringr::str_extract(
        entity_label_chr,
        "^[^:]+"
      ) %>%
      
      stringr::str_squish()
    
    if (
      prefix_chr %in%
      category_prefixes_chr
    ) {
      
      after_colon_chr <-
        
        stringr::str_extract(
          entity_label_chr,
          "(?<=:\\s).*"
        ) %>%
        
        stringr::str_remove(
          "\\s*\\(.*$"
        ) %>%
        
        stringr::str_remove(
          "\\s*;.*$"
        ) %>%
        
        stringr::str_squish()
      
      if (
        !is.na(after_colon_chr) &&
        nzchar(after_colon_chr)
      ) {
        
        return(
          after_colon_chr
        )
        
      }
      
    }
    
  }
  
  # Rule 3 ---------------------------------------------------------
  # Non-category labels with colon
  #
  # HYPE + CAT: early specialist services...
  # --> HYPE + CAT
  
  if (
    stringr::str_detect(
      entity_label_chr,
      ":"
    )
  ) {
    
    before_colon_chr <-
      
      stringr::str_extract(
        entity_label_chr,
        "^[^:]+"
      ) %>%
      
      stringr::str_squish()
    
    if (
      !is.na(before_colon_chr) &&
      nzchar(before_colon_chr)
    ) {
      
      return(
        before_colon_chr
      )
      
    }
    
  }
  
  # Rule 4 ---------------------------------------------------------
  # Active intervention (details...)
  # --> Active intervention
  
  before_bracket_chr <-
    
    entity_label_chr %>%
    
    stringr::str_remove(
      "\\s*\\(.*$"
    ) %>%
    
    stringr::str_squish()
  
  if (
    !is.na(before_bracket_chr) &&
    nzchar(before_bracket_chr)
  ) {
    
    return(
      before_bracket_chr
    )
    
  }
  
  # Fallback -------------------------------------------------------
  
  entity_label_chr
  
}

# [Retired from functions.R: lines 2381-2420]
get_evaluation_unit_coverage <- function(
    economic_evaluation_unit_tb
) {
  
  economic_evaluation_unit_tb %>%
    
    dplyr::group_by(
      Paper_id
    ) %>%
    
    dplyr::summarise(
      
      Extracted_Evaluation_Units =
        dplyr::n(),
      
      Distinct_Interventions =
        dplyr::n_distinct(
          Final_Intervention
        ),
      
      Distinct_Comparators =
        dplyr::n_distinct(
          Final_Comparator
        ),
      
      Distinct_Outcomes =
        dplyr::n_distinct(
          Outcome_Measure
        ),
      
      Distinct_Perspectives =
        dplyr::n_distinct(
          Perspective
        ),
      
      .groups = "drop"
      
    )
  
}

# [Retired from functions.R: lines 2478-2490]
get_intervention_label <- function(intervention_text_chr) {
  
  label_chr <-
    
    intervention_text_chr %>%
    
    stringr::str_remove("^[^:]+:\\s*") %>%
    
    stringr::str_extract("^[^;]+")
  
  stringr::str_squish(label_chr)
  
}

# [Retired from functions.R: lines 3479-3516]
get_nested_patterns <- function(
    patterns_chr
) {
  
  expand.grid(
    
    Parent = patterns_chr,
    Child = patterns_chr,
    
    stringsAsFactors = FALSE
    
  ) %>%
    
    dplyr::filter(
      Parent != Child
    ) %>%
    
    dplyr::filter(
      
      stringr::str_detect(
        
        string =
          stringr::str_to_lower(
            Parent
          ),
        
        pattern =
          stringr::fixed(
            stringr::str_to_lower(
              Child
            )
          )
        
      )
      
    )
  
}

# [Retired from functions.R: lines 3819-3844]
get_pipeline_row_counts <- function(
    tb,
    ids_chr = "432",
    stage_chr
) {
  
  tb %>%
    
    dplyr::filter(
      Paper_id %in% ids_chr
    ) %>%
    
    dplyr::summarise(
      Rows = dplyr::n()
    ) %>%
    
    dplyr::mutate(
      Stage = stage_chr
    ) %>%
    
    dplyr::select(
      Stage,
      Rows
    )
  
}

# [Retired from functions.R: lines 3940-3962]
get_result_entity_grammar <- function(
    final_result_text_chr
) {
  
  dplyr::case_when(
    
    validate_has_explicit_comparison(
      final_result_text_chr
    ) ~
      "Comparison",
    
    stringr::str_detect(
      final_result_text_chr,
      ":"
    ) ~
      "Intervention",
    
    TRUE ~
      "None"
    
  )
  
}

# [Retired from functions.R: lines 4925-5239]
get_variant_segment <- function(
    text_chr,
    category_chr,
    variants_ls,
    delimiter_chr = ":",
    end_patterns_chr = NULL,
    continuation_patterns_chr = NULL,
    fallback_to_end_patterns_lgl = TRUE) {
  
  make_return_ls <- function(segment_chr,
                             remainder_chr = NA_character_,
                             matched_start_pattern_chr = NA_character_,
                             matched_terminal_pattern_chr = NA_character_,
                             used_fallback_lgl = FALSE) {
    
    list(
      segment_chr = segment_chr,
      remainder_chr = remainder_chr,
      matched_start_pattern_chr = matched_start_pattern_chr,
      matched_terminal_pattern_chr = matched_terminal_pattern_chr,
      used_fallback_lgl = used_fallback_lgl
    )
    
  }
  
  if (is.na(text_chr) ||
      is.na(category_chr) ||
      !category_chr %in% names(variants_ls)) {
    
    return(
      make_return_ls(
        segment_chr = text_chr
      )
    )
    
  }
  
  start_patterns_chr <- paste0(
    variants_ls[[category_chr]],
    delimiter_chr
  )
  
  start_positions_tb <- purrr::map_dfr(
    
    start_patterns_chr,
    
    function(pattern_chr) {
      
      loc_int <- stringr::str_locate(
        string = stringr::str_to_lower(text_chr),
        pattern = stringr::fixed(
          stringr::str_to_lower(pattern_chr)
        )
      )[1]
      
      tibble::tibble(
        pattern_chr = pattern_chr,
        start_int = loc_int
      )
      
    }
    
  ) %>%
    dplyr::filter(
      !is.na(start_int)
    )
  
  if (nrow(start_positions_tb) == 0) {
    
    if (isTRUE(
      fallback_to_end_patterns_lgl
    ) &&
    !is.null(
      end_patterns_chr
    )) {
      
      end_positions_tb <- purrr::map_dfr(
        
        end_patterns_chr,
        
        function(pattern_chr) {
          
          loc_int <- stringr::str_locate(
            string = stringr::str_to_lower(
              text_chr
            ),
            pattern = stringr::fixed(
              stringr::str_to_lower(
                pattern_chr
              )
            )
          )[1]
          
          tibble::tibble(
            pattern_chr = pattern_chr,
            start_int = loc_int
          )
          
        }
        
      ) %>%
        dplyr::filter(
          !is.na(start_int)
        )
      
      if (nrow(end_positions_tb) > 0) {
        
        first_end_tb <- end_positions_tb %>%
          dplyr::arrange(start_int) %>%
          dplyr::slice(1)
        
        segment_chr <- stringr::str_squish(
          substr(
            text_chr,
            1,
            first_end_tb$start_int - 1
          )
        )
        
        remainder_chr <- stringr::str_squish(
          substr(
            text_chr,
            first_end_tb$start_int,
            nchar(text_chr)
          )
        )
        
        return(
          
          make_return_ls(
            segment_chr = segment_chr,
            remainder_chr = dplyr::if_else(
              remainder_chr == "",
              NA_character_,
              remainder_chr
            ),
            matched_terminal_pattern_chr =
              first_end_tb$pattern_chr,
            used_fallback_lgl = TRUE
          )
          
        )
        
      }
      
    }
    
    return(
      make_return_ls(
        segment_chr = text_chr
      )
    )
    
  }
  
  first_start_tb <- start_positions_tb %>%
    dplyr::arrange(start_int) %>%
    dplyr::slice(1)
  
  working_chr <- substr(
    text_chr,
    first_start_tb$start_int +
      nchar(first_start_tb$pattern_chr),
    nchar(text_chr)
  )
  
  terminal_patterns_chr <- paste0(
    unlist(
      variants_ls[
        names(variants_ls) != category_chr
      ],
      use.names = FALSE
    ),
    delimiter_chr
  )
  
  if (!is.null(end_patterns_chr)) {
    
    terminal_patterns_chr <- c(
      terminal_patterns_chr,
      end_patterns_chr
    )
    
  }
  
  terminal_positions_tb <- purrr::map_dfr(
    
    terminal_patterns_chr,
    
    function(pattern_chr) {
      
      locs_mtx <- stringr::str_locate_all(
        string = stringr::str_to_lower(
          working_chr
        ),
        pattern = stringr::fixed(
          stringr::str_to_lower(
            pattern_chr
          )
        )
      )[[1]]
      
      if (nrow(locs_mtx) == 0) {
        
        return(
          tibble::tibble(
            pattern_chr = character(),
            start_int = integer()
          )
        )
        
      }
      
      valid_lgl <- rep(
        TRUE,
        nrow(locs_mtx)
      )
      
      if (!is.null(
        continuation_patterns_chr
      )) {
        
        for (i in seq_len(
          nrow(locs_mtx)
        )) {
          
          following_chr <- substr(
            working_chr,
            locs_mtx[i, 2] + 1,
            nchar(working_chr)
          )
          
          valid_lgl[i] <- !stringr::str_detect(
            following_chr,
            paste0(
              "^\\s*(",
              paste(
                continuation_patterns_chr,
                collapse = "|"
              ),
              ")"
            )
          )
          
        }
        
      }
      
      tibble::tibble(
        pattern_chr = pattern_chr,
        start_int = locs_mtx[
          valid_lgl,
          1
        ]
      )
      
    }
    
  ) %>%
    dplyr::filter(
      !is.na(start_int)
    )
  
  if (nrow(
    terminal_positions_tb
  ) == 0) {
    
    return(
      
      make_return_ls(
        segment_chr = stringr::str_squish(
          working_chr
        ),
        matched_start_pattern_chr =
          first_start_tb$pattern_chr
      )
      
    )
    
  }
  
  first_terminal_tb <- terminal_positions_tb %>%
    dplyr::arrange(start_int) %>%
    dplyr::slice(1)
  
  segment_chr <- stringr::str_squish(
    substr(
      working_chr,
      1,
      first_terminal_tb$start_int - 1
    )
  )
  
  remainder_chr <- stringr::str_squish(
    substr(
      working_chr,
      first_terminal_tb$start_int,
      nchar(working_chr)
    )
  )
  
  make_return_ls(
    segment_chr = segment_chr,
    remainder_chr = dplyr::if_else(
      remainder_chr == "",
      NA_character_,
      remainder_chr
    ),
    matched_start_pattern_chr =
      first_start_tb$pattern_chr,
    matched_terminal_pattern_chr =
      first_terminal_tb$pattern_chr
  )
  
}

# [Retired from functions.R: lines 5240-5330]
make_batched_extraction_ls <- function(
    master_tb,
    extended_tb,
    summary_tb = NULL,
    ontology_ls = make_he_extraction_ontology_ls(),
    overrides_csv_chr = NULL,
    out_dir_chr = "he_qa_outputs",
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first")
) {
  if (is.null(ontology_ls)) {
    ontology_ls <- make_he_extraction_ontology_ls()
  }
  if (missing(cost_priority_chr) && !is.null(ontology_ls$cost_priority_chr)) {
    cost_priority_chr <- ontology_ls$cost_priority_chr
  }
  cost_priority_chr <- match.arg(
    cost_priority_chr,
    choices = c("total_first", "healthcare_first", "any")
  )
  tie_policy_chr <- match.arg(
    tie_policy_chr,
    choices = c("flag_and_leave_na", "flag_and_take_first")
  )
  ontology_ls$cost_priority_chr <- cost_priority_chr
  
  overrides_tb <- if (!is.null(overrides_csv_chr) && file.exists(overrides_csv_chr)) {
    readr::read_csv(
      overrides_csv_chr,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE
    )
  } else {
    NULL
  }
  
  pipe_ls <- make_extraction_results_ls(
    master_tb                    = master_tb,
    extended_tb                  = extended_tb,
    summary_tb                   = summary_tb,
    cost_priority_chr            = cost_priority_chr,
    backfill_point_estimates_lgl = backfill_point_estimates_lgl,
    tie_policy_chr               = tie_policy_chr,
    overrides_tb                 = overrides_tb,
    ontology_ls                  = ontology_ls
  )
  
  unmatched_ext_tb <- make_unmatched_ext_audit_tb(
    master_ci_tb    = pipe_ls$master_ci_tb,
    ext_cost_out_tb = pipe_ls$ext_cost_out_tb
  )
  
  flagged_qa_tb <- pipe_ls$qa_audit_tb %>%
    dplyr::filter(!is.na(.data$QA_Flags) & nzchar(.data$QA_Flags))
  
  if (!is.null(out_dir_chr)) {
    dir.create(out_dir_chr, recursive = TRUE, showWarnings = FALSE)
    readr::write_csv(flagged_qa_tb, file.path(out_dir_chr, "qa_flagged_rows.csv"))
    readr::write_csv(unmatched_ext_tb, file.path(out_dir_chr, "unmatched_extended_items.csv"))
    readr::write_csv(pipe_ls$master_ci_tb, file.path(out_dir_chr, "master_ci_enriched.csv"))
    readr::write_csv(pipe_ls$visual_review_tb, file.path(out_dir_chr, "visual_review.csv"))
  }
  
  m_tb <- pipe_ls$master_ci_tb
  has_ce_pt <- !is.na(m_tb$Cost_Effectiveness_Value) |
    dplyr::coalesce(m_tb$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated")
  ce_backfilled_n <- if ("CE_CI_Source" %in% names(m_tb)) {
    sum(dplyr::coalesce(m_tb$CE_CI_Source, "") == "Extended_Backfill", na.rm = TRUE)
  } else {
    0L
  }
  
  kpi_tb <- tibble::tibble(
    Total_Rows             = nrow(m_tb),
    Total_Papers           = dplyr::n_distinct(m_tb$Paper_id),
    Cost_Point_Coverage    = round(100 * mean(!is.na(m_tb$Incremental_Cost)), 1),
    Cost_CI_Coverage       = round(100 * mean(!is.na(m_tb$Cost_CI_Lower_Status)), 1),
    Outcome_Point_Coverage = round(100 * mean(!is.na(m_tb$Incremental_Outcome)), 1),
    Outcome_CI_Coverage    = round(100 * mean(!is.na(m_tb$Outcome_CI_Lower_Status)), 1),
    CE_Point_Coverage      = round(100 * mean(has_ce_pt), 1),
    CE_CI_Coverage         = round(100 * mean(!is.na(m_tb$CE_CI_Lower_Status)), 1),
    CE_CI_Backfilled_N     = ce_backfilled_n,
    Flagged_Rows           = nrow(flagged_qa_tb),
    Unmatched_Ext_Items    = nrow(unmatched_ext_tb)
  )
  
  pipe_ls$unmatched_ext_tb <- unmatched_ext_tb
  pipe_ls$kpi_tb           <- kpi_tb
  pipe_ls
}

# [Retired from functions.R: lines 5456-5562]
make_ci_qa_audit_tb <- function(
    master_ci_tb,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  combine_flags_vec <- function(...) {
    cols_ls <- list(...)
    out_chr <- character(length(cols_ls[[1L]]))
    for (vals in cols_ls) {
      has_val <- !is.na(vals) & nzchar(vals)
      out_chr[has_val] <- ifelse(
        nzchar(out_chr[has_val]),
        paste(out_chr[has_val], vals[has_val], sep = "; "),
        vals[has_val]
      )
    }
    dplyr::na_if(out_chr, "")
  }
  
  v_cost <- ontology_ls$valid_status_ls$cost
  v_out  <- ontology_ls$valid_status_ls$outcome
  v_ce   <- ontology_ls$valid_status_ls$ce
  
  master_ci_tb %>%
    dplyr::mutate(
      cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      ce_num   = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      
      f_cost_asym = dplyr::if_else(
        xor(is.na(.data$Cost_CI_Lower_Status), is.na(.data$Cost_CI_Upper_Status)),
        "COST_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_cost_inv = dplyr::if_else(
        !is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) & (.data$Cost_CI_Lower > .data$Cost_CI_Upper),
        "COST_LOWER_GT_UPPER", NA_character_
      ),
      f_cost_oob = dplyr::if_else(
        !is.na(.data$cost_num) & !is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) &
          (.data$cost_num < (.data$Cost_CI_Lower - 1e-6) | .data$cost_num > (.data$Cost_CI_Upper + 1e-6)),
        "COST_POINT_OUTSIDE_CI", NA_character_
      ),
      f_cost_disagree = dplyr::if_else(
        !is.na(.data$Master_Orig_Cost) & !is.na(.data$Ext_Matched_Cost) &
          abs(.data$Master_Orig_Cost - .data$Ext_Matched_Cost) > pmax(1, 0.02 * abs(.data$Master_Orig_Cost)),
        "COST_MASTER_EXT_DISAGREE", NA_character_
      ),
      f_cost_tie = dplyr::if_else(
        .data$Cost_Match_Confidence == "Ambiguous_Tie",
        "COST_AMBIGUOUS_TIE", NA_character_
      ),
      
      f_out_asym = dplyr::if_else(
        xor(is.na(.data$Outcome_CI_Lower_Status), is.na(.data$Outcome_CI_Upper_Status)),
        "OUTCOME_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_out_inv = dplyr::if_else(
        !is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) & (.data$Outcome_CI_Lower > .data$Outcome_CI_Upper),
        "OUTCOME_LOWER_GT_UPPER", NA_character_
      ),
      f_out_oob = dplyr::if_else(
        !is.na(.data$out_num) & !is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) &
          (.data$out_num < (.data$Outcome_CI_Lower - 1e-6) | .data$out_num > (.data$Outcome_CI_Upper + 1e-6)),
        "OUTCOME_POINT_OUTSIDE_CI", NA_character_
      ),
      f_out_disagree = dplyr::if_else(
        !is.na(.data$Master_Orig_Outcome) & !is.na(.data$Ext_Matched_Outcome) &
          abs(.data$Master_Orig_Outcome - .data$Ext_Matched_Outcome) > pmax(1e-3, 0.02 * abs(.data$Master_Orig_Outcome)),
        "OUTCOME_MASTER_EXT_DISAGREE", NA_character_
      ),
      f_out_tie = dplyr::if_else(
        .data$Outcome_Match_Confidence == "Ambiguous_Tie",
        "OUTCOME_AMBIGUOUS_TIE", NA_character_
      ),
      
      f_ce_asym = dplyr::if_else(
        xor(is.na(.data$CE_CI_Lower_Status), is.na(.data$CE_CI_Upper_Status)),
        "CE_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_ce_inv = dplyr::if_else(
        !is.na(.data$CE_CI_Lower) & !is.na(.data$CE_CI_Upper) & (.data$CE_CI_Lower > .data$CE_CI_Upper),
        "CE_LOWER_GT_UPPER", NA_character_
      ),
      
      f_vocab = dplyr::if_else(
        (!is.na(.data$Cost_CI_Lower_Status) & !(.data$Cost_CI_Lower_Status %in% v_cost)) |
          (!is.na(.data$Cost_CI_Upper_Status) & !(.data$Cost_CI_Upper_Status %in% v_cost)) |
          (!is.na(.data$Outcome_CI_Lower_Status) & !(.data$Outcome_CI_Lower_Status %in% v_out)) |
          (!is.na(.data$Outcome_CI_Upper_Status) & !(.data$Outcome_CI_Upper_Status %in% v_out)) |
          (!is.na(.data$CE_CI_Lower_Status) & !(.data$CE_CI_Lower_Status %in% v_ce)) |
          (!is.na(.data$CE_CI_Upper_Status) & !(.data$CE_CI_Upper_Status %in% v_ce)),
        "STATUS_VOCAB_VIOLATION", NA_character_
      ),
      
      QA_Flags = combine_flags_vec(
        .data$f_cost_asym, .data$f_cost_inv, .data$f_cost_oob, .data$f_cost_disagree, .data$f_cost_tie,
        .data$f_out_asym,  .data$f_out_inv,  .data$f_out_oob,  .data$f_out_disagree,  .data$f_out_tie,
        .data$f_ce_asym,   .data$f_ce_inv,   .data$f_vocab
      )
    ) %>%
    dplyr::select(
      "Paper_id", "QA_Flags",
      dplyr::any_of(c("Perspective", "Time_Horizon", "Outcome_Measure", "Final_Intervention", "Final_Comparator")),
      "Incremental_Cost", "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source", "Cost_Match_Confidence", "Matched_Cost_Ext_Text",
      "Incremental_Outcome", "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source", "Outcome_Match_Confidence", "Matched_Outcome_Ext_Text",
      "Cost_Effectiveness_Value", "Cost_Effectiveness_Status", "CE_CI_Lower", "CE_CI_Upper", "Final_Result_Text"
    )
}

# [Retired from functions.R: lines 5563-5828]
make_cpi_harmonised_ls <- function(
    he_pipe_ls,
    paper_cpi_tb = NULL,
    adjust_costs_lgl = TRUE,
    adjust_ce_ci_backfill_lgl = TRUE,
    min_cpi_dbl = 1.015,
    max_cpi_dbl = 1.80,
    max_paper_spread_dbl = 0.02,
    same_scale_tol_dbl = 0.03
) {
  m_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id)
    )
  
  # 1. Run inflation audit to obtain native Extended ratios per row
  infl_ls   <- make_inflation_audit_ls(he_pipe_ls, ratio_tol_dbl = same_scale_tol_dbl)
  detail_tb <- infl_ls$detail_tb
  
  res_col <- intersect(c("Final_Result_Text", "Result_Text", "CE_Result_Text"), names(m_tb))[1L]
  res_txt <- if (!is.na(res_col)) as.character(m_tb[[res_col]]) else rep(NA_character_, nrow(m_tb))
  
  is_dimensionless_ce <- function(x) {
    stringr::str_detect(
      stringr::str_to_lower(dplyr::coalesce(as.character(x), "")),
      "\\b(?:roi|bcr|return\\s+on\\s+investment|benefit[-\\s]?cost\\s+ratio|probability\\s+of\\s+cost)\\b"
    )
  }
  
  # 2. Derive safe paper-level empirical CPI factors from monetary AUD CE rows
  ce_emp_tb <- detail_tb %>%
    dplyr::filter(
      .data$Metric == "CE",
      !is.na(.data$Pt_Ratio),
      .data$Pt_Ratio >= min_cpi_dbl,
      .data$Pt_Ratio <= max_cpi_dbl,
      !is_dimensionless_ce(.data$Ext_Metric_Text),
      !validate_non_aud_currency(.data$Ext_Currency)
    ) %>%
    dplyr::group_by(.data$Paper_id) %>%
    dplyr::summarise(
      N_CE_Pairs         = dplyr::n(),
      Emp_CPI_Factor     = stats::median(.data$Pt_Ratio, na.rm = TRUE),
      Emp_CPI_Spread     = max(.data$Pt_Ratio, na.rm = TRUE) - min(.data$Pt_Ratio, na.rm = TRUE),
      Any_CI_Disagrees   = any(.data$Inflation_Status %in% c("Point_Adjusted_CI_Unadjusted", "Adjusted_But_CI_Ratio_Differs")),
      Emp_Factor_Safe    = (.data$Emp_CPI_Spread <= max_paper_spread_dbl) & !.data$Any_CI_Disagrees,
      .groups            = "drop"
    )
  
  # Combine optional official price-year factors (Tier 1) with empirical factors (Tier 2)
  all_pids <- tibble::tibble(Paper_id = unique(m_tb$Paper_id))
  
  if (!is.null(paper_cpi_tb) && all(c("Paper_id", "CPI_Factor") %in% names(paper_cpi_tb))) {
    off_tb <- paper_cpi_tb %>%
      dplyr::transmute(
        Paper_id       = as.character(.data$Paper_id),
        Off_CPI_Factor = suppressWarnings(as.numeric(.data$CPI_Factor))
      ) %>%
      dplyr::distinct(.data$Paper_id, .keep_all = TRUE)
  } else {
    off_tb <- tibble::tibble(Paper_id = character(), Off_CPI_Factor = numeric())
  }
  
  paper_factors_tb <- all_pids %>%
    dplyr::left_join(off_tb, by = "Paper_id") %>%
    dplyr::left_join(ce_emp_tb, by = "Paper_id") %>%
    dplyr::mutate(
      CPI_Factor_Source = dplyr::case_when(
        !is.na(.data$Off_CPI_Factor) & .data$Off_CPI_Factor >= min_cpi_dbl & .data$Off_CPI_Factor <= max_cpi_dbl ~ "Official_Price_Year",
        !is.na(.data$Emp_CPI_Factor) & dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Empirical_Paper_CE_Ratio",
        !is.na(.data$Emp_CPI_Factor) & !dplyr::coalesce(.data$Emp_Factor_Safe, FALSE) ~ "Inconsistent_Skipped",
        TRUE ~ "None"
      ),
      Safe_CPI_Factor = dplyr::case_when(
        .data$CPI_Factor_Source == "Official_Price_Year"      ~ .data$Off_CPI_Factor,
        .data$CPI_Factor_Source == "Empirical_Paper_CE_Ratio" ~ .data$Emp_CPI_Factor,
        TRUE                                                  ~ NA_real_
      )
    )
  
  fac_map <- stats::setNames(paper_factors_tb$Safe_CPI_Factor, paper_factors_tb$Paper_id)
  src_map <- stats::setNames(paper_factors_tb$CPI_Factor_Source, paper_factors_tb$Paper_id)
  
  # 3. Snapshot pre-adjusted values BEFORE modifying any numeric columns
  n_rows <- nrow(m_tb)
  m_tb <- m_tb %>%
    dplyr::mutate(
      Cost_Pre_CPI          = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      Cost_CI_Lower_Pre_CPI = suppressWarnings(as.numeric(.data$Cost_CI_Lower)),
      Cost_CI_Upper_Pre_CPI = suppressWarnings(as.numeric(.data$Cost_CI_Upper)),
      CE_Pre_CPI            = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      CE_CI_Lower_Pre_CPI   = suppressWarnings(as.numeric(.data$CE_CI_Lower)),
      CE_CI_Upper_Pre_CPI   = suppressWarnings(as.numeric(.data$CE_CI_Upper)),
      CPI_Factor_Applied    = NA_real_,
      CPI_Factor_Source     = unname(src_map[.data$Paper_id]),
      Cost_CPI_Adjusted_Lgl = FALSE,
      CE_CI_CPI_Adjusted_Lgl = FALSE,
      CPI_Adjustment_Flag   = NA_character_
    )
  
  qa_vec <- if ("QA_Flags" %in% names(m_tb)) as.character(m_tb$QA_Flags) else rep(NA_character_, n_rows)
  skipped_ls <- list()
  
  append_flag <- function(existing, new_flag) {
    if (is.na(existing) || !nzchar(existing)) return(new_flag)
    parts <- unique(c(unlist(stringr::str_split(existing, ";\\s*")), new_flag))
    paste(parts[nzchar(parts)], collapse = "; ")
  }
  
  # 4. Apply safe CPI harmonisation row-by-row
  for (i in seq_len(n_rows)) {
    pid      <- m_tb$Paper_id[i]
    fac      <- unname(fac_map[[pid]])
    fac_src  <- unname(src_map[[pid]])
    row_qa   <- dplyr::coalesce(qa_vec[i], "")
    row_flgs <- character()
    
    ext_cost_txt <- if ("Matched_Cost_Ext_Text" %in% names(m_tb)) as.character(m_tb$Matched_Cost_Ext_Text[i]) else NA_character_
    ext_ce_txt   <- if ("Matched_CE_Ext_Text" %in% names(m_tb))   as.character(m_tb$Matched_CE_Ext_Text[i])   else NA_character_
    
    is_non_aud <- stringr::str_detect(row_qa, "NON_AUD_CURRENCY") ||
      validate_non_aud_currency(get_currency_code(ext_cost_txt)) ||
      validate_non_aud_currency(get_currency_code(ext_ce_txt)) ||
      validate_non_aud_currency(get_currency_code(res_txt[i]))
    
    if (is_non_aud) next
    
    # --- A. Adjust unadjusted Incremental_Cost & Cost CIs to common price year ---
    if (adjust_costs_lgl && !is.na(m_tb$Cost_Pre_CPI[i])) {
      cost_pt_src <- if ("Cost_Point_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$Cost_Point_Source[i]), "") else ""
      cost_ci_src <- if ("Cost_CI_Source" %in% names(m_tb))    dplyr::coalesce(as.character(m_tb$Cost_CI_Source[i]), "")    else ""
      ext_c_pt    <- if ("Ext_Matched_Cost" %in% names(m_tb))  suppressWarnings(as.numeric(m_tb$Ext_Matched_Cost[i]))       else NA_real_
      
      # Check whether Cost is still on original study-year scale (not sign-flipped or already adjusted)
      cost_sign_ok <- is.na(ext_c_pt) || (m_tb$Cost_Pre_CPI[i] * ext_c_pt >= 0)
      cost_on_study_year <- (cost_pt_src == "Extended_Backfill") ||
        (!is.na(ext_c_pt) && abs(ext_c_pt) > 1e-6 &&
           abs((m_tb$Cost_Pre_CPI[i] / ext_c_pt) - 1) <= same_scale_tol_dbl) ||
        (fac_src == "Official_Price_Year" && !stringr::str_detect(row_qa, "COST_MASTER_EXT_DISAGREE"))
      
      cost_blocked <- stringr::str_detect(row_qa, "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI") || !cost_sign_ok
      
      if (!is.na(fac) && cost_on_study_year && !cost_blocked) {
        m_tb$Incremental_Cost[i]      <- round(m_tb$Cost_Pre_CPI[i] * fac, 2L)
        m_tb$Cost_CPI_Adjusted_Lgl[i] <- TRUE
        m_tb$CPI_Factor_Applied[i]    <- round(fac, 4L)
        row_flgs <- c(row_flgs, "COST_PT_CPI_ADJUSTED")
        
        if (identical(as.character(m_tb$Cost_CI_Lower_Status[i]), "Numeric") && !is.na(m_tb$Cost_CI_Lower_Pre_CPI[i])) {
          m_tb$Cost_CI_Lower[i] <- round(m_tb$Cost_CI_Lower_Pre_CPI[i] * fac, 2L)
        }
        if (identical(as.character(m_tb$Cost_CI_Upper_Status[i]), "Numeric") && !is.na(m_tb$Cost_CI_Upper_Pre_CPI[i])) {
          m_tb$Cost_CI_Upper[i] <- round(m_tb$Cost_CI_Upper_Pre_CPI[i] * fac, 2L)
        }
        if (identical(as.character(m_tb$Cost_CI_Lower_Status[i]), "Numeric") ||
            identical(as.character(m_tb$Cost_CI_Upper_Status[i]), "Numeric")) {
          row_flgs <- c(row_flgs, "COST_CI_CPI_ADJUSTED")
        }
      } else if (fac_src == "Inconsistent_Skipped" && cost_on_study_year && !cost_blocked) {
        skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
          Paper_id = pid, Metric = "Cost",
          Reason = "Inconsistent empirical CPI factor across paper CE rows",
          Pre_CPI_Pt = m_tb$Cost_Pre_CPI[i]
        )
      } else if (!is.na(fac) && !cost_sign_ok) {
        skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
          Paper_id = pid, Metric = "Cost",
          Reason = "Sign mismatch between Master and Extended cost",
          Pre_CPI_Pt = m_tb$Cost_Pre_CPI[i]
        )
      }
    }
    
    # --- B. Adjust numeric CE CI bounds backfilled from unadjusted Extended ---
    ce_ci_src <- if ("CE_CI_Source" %in% names(m_tb)) dplyr::coalesce(as.character(m_tb$CE_CI_Source[i]), "") else ""
    ce_is_dimless <- is_dimensionless_ce(ext_ce_txt) || is_dimensionless_ce(res_txt[i])
    has_num_ce_ci <- identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") ||
      identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric")
    
    if (adjust_ce_ci_backfill_lgl && ce_ci_src == "Extended_Backfill" && has_num_ce_ci && !ce_is_dimless) {
      # Only scale when the backfilled text actually came from native Extended (not already-adjusted Summary)
      ext_ce_pt <- if ("Ext_Matched_CE" %in% names(m_tb)) suppressWarnings(as.numeric(m_tb$Ext_Matched_CE[i])) else NA_real_
      m_ce_pt   <- m_tb$CE_Pre_CPI[i]
      row_ce_ratio <- if (!is.na(m_ce_pt) && !is.na(ext_ce_pt) && abs(ext_ce_pt) > 1e-6) m_ce_pt / ext_ce_pt else NA_real_
      
      ce_needs_scaling <- !is.na(row_ce_ratio) && row_ce_ratio >= min_cpi_dbl && row_ce_ratio <= max_cpi_dbl
      
      if (ce_needs_scaling && !is.na(fac)) {
        new_lo <- if (identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Lower_Pre_CPI[i])) {
          round(m_tb$CE_CI_Lower_Pre_CPI[i] * fac, 2L)
        } else {
          m_tb$CE_CI_Lower[i]
        }
        new_hi <- if (identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric") && !is.na(m_tb$CE_CI_Upper_Pre_CPI[i])) {
          round(m_tb$CE_CI_Upper_Pre_CPI[i] * fac, 2L)
        } else {
          m_tb$CE_CI_Upper[i]
        }
        
        # Verify scaled bounds still bracket the Master CE point estimate
        pt_brackets <- TRUE
        if (!is.na(m_ce_pt) && identical(as.character(m_tb$CE_CI_Lower_Status[i]), "Numeric") && !is.na(new_lo)) {
          pt_brackets <- pt_brackets && (m_ce_pt >= new_lo - max(1, 0.01 * abs(m_ce_pt)))
        }
        if (!is.na(m_ce_pt) && identical(as.character(m_tb$CE_CI_Upper_Status[i]), "Numeric") && !is.na(new_hi)) {
          pt_brackets <- pt_brackets && (m_ce_pt <= new_hi + max(1, 0.01 * abs(m_ce_pt)))
        }
        
        if (pt_brackets) {
          m_tb$CE_CI_Lower[i]            <- new_lo
          m_tb$CE_CI_Upper[i]            <- new_hi
          m_tb$CE_CI_Source[i]           <- "Extended_Backfill_CPI_Adjusted"
          m_tb$CE_CI_CPI_Adjusted_Lgl[i] <- TRUE
          m_tb$CPI_Factor_Applied[i]     <- round(fac, 4L)
          row_flgs <- c(row_flgs, "CE_CI_CPI_ADJUSTED")
        } else {
          qa_vec[i] <- append_flag(qa_vec[i], "CE_CI_CPI_SCALING_FAILED_BRACKET")
          skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
            Paper_id = pid, Metric = "CE_CI",
            Reason = "Scaled CI failed point-inside-CI bracket test",
            Pre_CPI_Pt = m_ce_pt
          )
        }
      } else if (ce_needs_scaling && is.na(fac)) {
        qa_vec[i] <- append_flag(qa_vec[i], "CE_BACKFILL_CPI_SKIPPED_INCONSISTENT")
        skipped_ls[[length(skipped_ls) + 1L]] <- tibble::tibble(
          Paper_id = pid, Metric = "CE_CI",
          Reason = "Backfilled CE CI appears unadjusted but paper CPI factor is inconsistent",
          Pre_CPI_Pt = m_ce_pt
        )
      }
    }
    
    if (length(row_flgs) > 0L) {
      m_tb$CPI_Adjustment_Flag[i] <- paste(unique(row_flgs), collapse = "; ")
    }
  }
  
  m_tb$QA_Flags <- qa_vec
  
  cpi_changes_tb <- m_tb %>%
    dplyr::filter(.data$Cost_CPI_Adjusted_Lgl | .data$CE_CI_CPI_Adjusted_Lgl) %>%
    dplyr::select(
      dplyr::any_of(c(
        "Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure",
        "CPI_Factor_Applied", "CPI_Factor_Source", "CPI_Adjustment_Flag",
        "Cost_Pre_CPI", "Incremental_Cost",
        "Cost_CI_Lower_Pre_CPI", "Cost_CI_Upper_Pre_CPI", "Cost_CI_Lower", "Cost_CI_Upper",
        "CE_Pre_CPI", "CE_CI_Lower_Pre_CPI", "CE_CI_Upper_Pre_CPI", "CE_CI_Lower", "CE_CI_Upper"
      ))
    )
  
  cpi_skipped_tb <- if (length(skipped_ls) > 0L) {
    dplyr::bind_rows(skipped_ls)
  } else {
    tibble::tibble(Paper_id = character(), Metric = character(), Reason = character(), Pre_CPI_Pt = numeric())
  }
  
  out_ls <- he_pipe_ls
  out_ls$master_ci_tb         <- dplyr::select(m_tb, -".master_row_id")
  out_ls$cpi_paper_factors_tb <- paper_factors_tb
  out_ls$cpi_changes_tb       <- cpi_changes_tb
  out_ls$cpi_skipped_tb       <- cpi_skipped_tb
  out_ls
}

# [Retired from functions.R: lines 5829-5915]
make_currency_audit_ls <- function(he_pipe_ls) {
  qa_vec <- if ("QA_Flags" %in% names(he_pipe_ls$master_ci_tb)) {
    as.character(he_pipe_ls$master_ci_tb$QA_Flags)
  } else if (!is.null(he_pipe_ls$qa_audit_tb) && "QA_Flags" %in% names(he_pipe_ls$qa_audit_tb)) {
    as.character(he_pipe_ls$qa_audit_tb$QA_Flags)
  } else {
    rep(NA_character_, nrow(he_pipe_ls$master_ci_tb))
  }
  
  master_tb <- he_pipe_ls$master_ci_tb %>%
    dplyr::mutate(
      .master_row_id = dplyr::row_number(),
      Paper_id       = as.character(.data$Paper_id),
      QA_Flags       = dplyr::coalesce(qa_vec, "")
    )
  
  vis_tb <- he_pipe_ls$visual_review_tb %>%
    dplyr::mutate(
      .master_row_id = ceiling(dplyr::row_number() / 3),
      Paper_id       = as.character(.data$Paper_id)
    )
  
  if (!"Raw_Summary_CE_Text" %in% names(vis_tb)) vis_tb$Raw_Summary_CE_Text <- NA_character_
  if (!"Raw_Extended_Text" %in% names(vis_tb))   vis_tb$Raw_Extended_Text   <- NA_character_
  
  # 1. Rows containing any genuine non-AUD currency token (USD, GBP, EUR, NZD, CAD, etc.)
  non_aud_tb <- vis_tb %>%
    dplyr::left_join(
      dplyr::select(master_tb, ".master_row_id", "QA_Flags"),
      by = ".master_row_id"
    ) %>%
    dplyr::mutate(
      Extracted_Curr = get_currency_code(.data$Source_Text),
      Summary_Curr   = get_currency_code(.data$Raw_Summary_CE_Text),
      Extended_Curr  = get_currency_code(.data$Raw_Extended_Text),
      Has_Non_AUD    = validate_non_aud_currency(.data$Extracted_Curr) |
        validate_non_aud_currency(.data$Summary_Curr) |
        validate_non_aud_currency(.data$Extended_Curr)
    ) %>%
    dplyr::filter(.data$Has_Non_AUD) %>%
    dplyr::select(
      "Paper_id",
      "Metric",
      "Context",
      "Extracted",
      "Extracted_Curr",
      "Summary_Curr",
      "Extended_Curr",
      "QA_Flags",
      "Source_Text"
    )
  
  # 2. Cost rows flagged for Master vs Extended disagreement or point outside CI
  cost_vis_tb <- vis_tb %>%
    dplyr::filter(.data$Metric == "1_Cost") %>%
    dplyr::select(".master_row_id", "Context", "Comparison", "Vis_Cost_Extracted" = "Extracted")
  
  cost_disagree_tb <- master_tb %>%
    dplyr::filter(
      stringr::str_detect(.data$QA_Flags, "COST_MASTER_EXT_DISAGREE|COST_POINT_OUTSIDE_CI")
    ) %>%
    dplyr::left_join(cost_vis_tb, by = ".master_row_id") %>%
    dplyr::mutate(
      Master_Cost = suppressWarnings(as.numeric(.data$Master_Orig_Cost)),
      Ext_Cost    = suppressWarnings(as.numeric(.data$Ext_Matched_Cost)),
      Ratio       = dplyr::if_else(
        !is.na(.data$Master_Cost) & !is.na(.data$Ext_Cost) & .data$Ext_Cost != 0,
        round(.data$Master_Cost / .data$Ext_Cost, 3L),
        NA_real_
      )
    ) %>%
    dplyr::select(
      "Paper_id",
      "Context",
      "Master_Cost",
      "Ext_Cost",
      "Ratio",
      "Ext_Cost_Extracted" = "Vis_Cost_Extracted",
      "QA_Flags",
      "Matched_Cost_Ext_Text"
    )
  
  list(
    non_aud_currency_tb = non_aud_tb,
    cost_disagree_tb    = cost_disagree_tb
  )
}

# [Retired from functions.R: lines 5916-5936]
make_expected_class <- function(
    cost_value,
    outcome_value
) {
  
  dplyr::case_when(
    
    cost_value < 0 &
      outcome_value > 0 ~
      "Dominant",
    
    cost_value > 0 &
      outcome_value < 0 ~
      "Dominated",
    
    TRUE ~
      "Numeric"
    
  )
  
}

# [Retired from functions.R: lines 9080-9152]
make_source_conflict_audit_tb <- function(
    source_candidates_tb,
    id_col_chr = "Paper_id",
    source_col_chr = "Source_Type",
    metric_col_chr = "Metric_Name",
    value_col_chr = "Extracted_Value",
    text_col_chr = "Extracted_Text",
    rel_tol_dbl = 0.01
) {
  id_sym     <- rlang::sym(id_col_chr)
  src_sym    <- rlang::sym(source_col_chr)
  metric_sym <- rlang::sym(metric_col_chr)
  val_sym    <- rlang::sym(value_col_chr)
  txt_sym    <- rlang::sym(text_col_chr)
  
  paired_tb <- source_candidates_tb %>%
    dplyr::filter(!!src_sym %in% c("summary", "extended")) %>%
    dplyr::group_by(!!id_sym, !!metric_sym, !!src_sym) %>%
    dplyr::summarise(
      n_records_int = dplyr::n(),
      val_summary_chr = paste(sort(unique(stats::na.omit(round(!!val_sym, 6)))), collapse = " | "),
      txt_summary_chr = paste(sort(unique(stats::na.omit(stringr::str_squish(!!txt_sym)))), collapse = " | "),
      first_val_dbl = dplyr::first(stats::na.omit(!!val_sym), default = NA_real_),
      .groups = "drop"
    )
  
  summary_tb <- paired_tb %>%
    dplyr::filter(!!src_sym == "summary") %>%
    dplyr::select(
      !!id_sym,
      !!metric_sym,
      summary_val_dbl = first_val_dbl,
      summary_vals_chr = val_summary_chr,
      summary_txt_chr = txt_summary_chr,
      summary_n_int = n_records_int
    )
  
  extended_tb <- paired_tb %>%
    dplyr::filter(!!src_sym == "extended") %>%
    dplyr::select(
      !!id_sym,
      !!metric_sym,
      extended_val_dbl = first_val_dbl,
      extended_vals_chr = val_summary_chr,
      extended_txt_chr = txt_summary_chr,
      extended_n_int = n_records_int
    )
  
  dplyr::full_join(summary_tb, extended_tb, by = c(id_col_chr, metric_col_chr)) %>%
    dplyr::mutate(
      both_sources_lgl = !is.na(summary_n_int) & !is.na(extended_n_int),
      rel_diff_dbl = dplyr::if_else(
        !is.na(summary_val_dbl) & !is.na(extended_val_dbl) &
          pmax(abs(summary_val_dbl), abs(extended_val_dbl), na.rm = TRUE) > 0,
        abs(summary_val_dbl - extended_val_dbl) /
          pmax(abs(summary_val_dbl), abs(extended_val_dbl), na.rm = TRUE),
        NA_real_
      ),
      conflict_status_chr = dplyr::case_when(
        !both_sources_lgl ~ "Single_Source_Only",
        summary_vals_chr != extended_vals_chr &
          (is.na(rel_diff_dbl) | rel_diff_dbl > rel_tol_dbl) ~ "Numeric_Conflict",
        summary_txt_chr != extended_txt_chr ~ "Text_Discrepancy",
        TRUE ~ "Aligned"
      )
    ) %>%
    dplyr::arrange(
      dplyr::desc(conflict_status_chr == "Numeric_Conflict"),
      dplyr::desc(conflict_status_chr == "Text_Discrepancy"),
      !!id_sym,
      !!metric_sym
    )
}

# [Retired from functions.R: lines 9154-9241]
make_split_cases <- function(x) {
  
  if (length(x) == 0L ||
      is.na(x) ||
      !nzchar(trimws(x))) {
    return(
      tibble::tibble(
        value_chr = character(0),
        split_pattern_chr = character(0)
      )
    )
  }
  
  marker_pattern <- "\\([0-9]+\\)"
  
  markers <- gregexpr(
    marker_pattern,
    x,
    perl = TRUE
  )[[1]]
  
  # No numbered items
  if (markers[1] == -1) {
    
    return(
      tibble::tibble(
        value_chr = x,
        split_pattern_chr = NA_character_
      )
    )
    
  }
  
  marker_lengths <- attr(
    markers,
    "match.length"
  )
  
  split_patterns_chr <- regmatches(
    x,
    gregexpr(
      marker_pattern,
      x,
      perl = TRUE
    )
  )[[1]]
  
  prefix <- trimws(
    substr(
      x,
      1,
      markers[1] - 1
    )
  )
  
  items_chr <- vapply(
    seq_along(markers),
    function(i) {
      
      start <- markers[i] + marker_lengths[i]
      
      end <- if (i < length(markers)) {
        markers[i + 1] - 1
      } else {
        nchar(x)
      }
      
      trimws(
        substr(
          x,
          start,
          end
        )
      )
      
    },
    FUN.VALUE = character(1)
  )
  
  tibble::tibble(
    value_chr = paste(
      prefix,
      items_chr
    ),
    split_pattern_chr = split_patterns_chr
  )
  
}

# [Retired from functions.R: lines 10799-10945]
make_warning_guided_overrides_tb <- function(
    master_tb,
    validation_tb,
    source_overrides_tb = NULL,
    default_override_source_chr = "extended"
) {
  active_warnings_tb <- validation_tb %>%
    dplyr::filter(.data$Severity == "Warning", .data$Count > 0L)
  
  if (is.null(source_overrides_tb) || nrow(source_overrides_tb) == 0L) {
    return(
      tibble::tibble(
        Paper_id           = character(),
        Perspective        = character(),
        Time_Horizon       = character(),
        Final_Intervention = character(),
        Final_Comparator   = character(),
        Chosen_Source      = character(),
        Warning_Triggers   = character()
      )
    )
  }
  
  flagged_rows_ls <- list()
  
  if ("Identical CE Value Across Perspectives" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Identical CE Value Across Perspectives"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Cost_Effectiveness_Value)) %>%
      dplyr::group_by(.data$Paper_id, .data$Statistic_Type, .data$Cost_Effectiveness_Value) %>%
      dplyr::filter(dplyr::n_distinct(.data$Perspective) > 1L) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id           = .data$Paper_id,
        Perspective        = .data$Perspective,
        Time_Horizon       = .data$Time_Horizon,
        Final_Intervention = .data$Final_Intervention,
        Final_Comparator   = .data$Final_Comparator,
        Warning_Check      = "Identical CE Value Across Perspectives"
      )
  }
  
  if ("Shared Cost Across Perspective/Horizon" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Shared Cost Across Perspective/Horizon"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Incremental_Cost)) %>%
      dplyr::group_by(.data$Paper_id, .data$Incremental_Cost) %>%
      dplyr::filter(
        dplyr::n_distinct(.data$Perspective) > 1L |
          dplyr::n_distinct(.data$Time_Horizon) > 1L
      ) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id           = .data$Paper_id,
        Perspective        = .data$Perspective,
        Time_Horizon       = .data$Time_Horizon,
        Final_Intervention = .data$Final_Intervention,
        Final_Comparator   = .data$Final_Comparator,
        Warning_Check      = "Shared Cost Across Perspective/Horizon"
      )
  }
  
  if ("Shared Outcome Across Comparison/Horizon" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Shared Outcome Across Comparison/Horizon"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Incremental_Outcome)) %>%
      dplyr::group_by(.data$Paper_id, .data$Outcome_Measure, .data$Incremental_Outcome) %>%
      dplyr::filter(
        dplyr::n_distinct(paste(.data$Final_Intervention, .data$Final_Comparator)) > 1L |
          dplyr::n_distinct(.data$Time_Horizon) > 1L
      ) %>%
      dplyr::ungroup() %>%
      dplyr::transmute(
        Paper_id           = .data$Paper_id,
        Perspective        = .data$Perspective,
        Time_Horizon       = .data$Time_Horizon,
        Final_Intervention = .data$Final_Intervention,
        Final_Comparator   = .data$Final_Comparator,
        Warning_Check      = "Shared Outcome Across Comparison/Horizon"
      )
  }
  
  if (length(flagged_rows_ls) == 0L) {
    return(
      source_overrides_tb %>%
        dplyr::slice(0L) %>%
        dplyr::mutate(Warning_Triggers = character())
    )
  }
  
  flagged_master_tb <- dplyr::bind_rows(flagged_rows_ls) %>%
    dplyr::group_by(
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon,
      .data$Final_Intervention,
      .data$Final_Comparator
    ) %>%
    dplyr::summarise(
      Warning_Triggers = paste(unique(.data$Warning_Check), collapse = "; "),
      .groups = "drop"
    )
  
  ov_norm_tb <- source_overrides_tb %>%
    dplyr::mutate(
      ov_persp      = if ("Perspective" %in% names(.)) .data$Perspective else NA_character_,
      ov_horiz      = if ("Time_Horizon" %in% names(.)) .data$Time_Horizon else NA_character_,
      ov_int        = if ("Final_Intervention" %in% names(.)) .data$Final_Intervention else NA_character_,
      ov_comp       = if ("Final_Comparator" %in% names(.)) .data$Final_Comparator else NA_character_,
      Chosen_Source = dplyr::coalesce(.data$Chosen_Source, default_override_source_chr)
    ) %>%
    dplyr::select(
      "Paper_id",
      "ov_persp",
      "ov_horiz",
      "ov_int",
      "ov_comp",
      "Chosen_Source"
    )
  
  ov_norm_tb %>%
    dplyr::inner_join(flagged_master_tb, by = "Paper_id", relationship = "many-to-many") %>%
    dplyr::filter(
      (is.na(.data$ov_persp) | dplyr::coalesce(.data$Perspective, "") == dplyr::coalesce(.data$ov_persp, "")) &
        (is.na(.data$ov_horiz) | dplyr::coalesce(.data$Time_Horizon, "") == dplyr::coalesce(.data$ov_horiz, "")) &
        (is.na(.data$ov_int)   | dplyr::coalesce(.data$Final_Intervention, "") == dplyr::coalesce(.data$ov_int, "")) &
        (is.na(.data$ov_comp)  | dplyr::coalesce(.data$Final_Comparator, "") == dplyr::coalesce(.data$ov_comp, ""))
    ) %>%
    dplyr::group_by(
      .data$Paper_id,
      .data$ov_persp,
      .data$ov_horiz,
      .data$ov_int,
      .data$ov_comp,
      .data$Chosen_Source
    ) %>%
    dplyr::summarise(
      Warning_Triggers = paste(unique(.data$Warning_Triggers), collapse = "; "),
      .groups = "drop"
    ) %>%
    dplyr::transmute(
      Paper_id           = .data$Paper_id,
      Perspective        = .data$ov_persp,
      Time_Horizon       = .data$ov_horiz,
      Final_Intervention = .data$ov_int,
      Final_Comparator   = .data$ov_comp,
      Chosen_Source      = .data$Chosen_Source,
      Warning_Triggers   = .data$Warning_Triggers
    )
}

# [Retired from functions.R: lines 11630-11906]
transform_to_clean_text <- function(
    .data,
    source_col,
    original_value_col = NULL,
    keep_after_patterns_chr = NULL,
    except_if_contains_patterns_chr = NULL,
    remove_trailing_patterns_chr = NULL,
    remove_keep_after_pattern_lgl = TRUE) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  if (!is.null(
    original_value_col
  )) {
    
    original_value_col <- rlang::ensym(
      original_value_col
    )
    
  }
  
  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .cleaned_chr =
        as.character(
          !!source_col
        )
      
    )
  
  if (!is.null(
    original_value_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_value_col :=
          .cleaned_chr
        
      )
    
  }
  
  if (!is.null(
    keep_after_patterns_chr
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::rowwise() %>%
      
      dplyr::mutate(
        
        .cleaned_chr = {
          
          x_chr <- .cleaned_chr
          
          exception_found_lgl <- FALSE
          
          if (!is.null(
            except_if_contains_patterns_chr
          )) {
            
            exception_found_lgl <- any(
              
              purrr::map_lgl(
                
                except_if_contains_patterns_chr,
                
                function(pattern_chr) {
                  
                  stringr::str_detect(
                    
                    string =
                      stringr::str_to_lower(
                        x_chr
                      ),
                    
                    pattern =
                      stringr::fixed(
                        stringr::str_to_lower(
                          pattern_chr
                        )
                      )
                    
                  )
                  
                }
                
              )
              
            )
            
          }
          
          if (!exception_found_lgl) {
            
            positions_tb <- purrr::map_dfr(
              
              keep_after_patterns_chr,
              
              function(pattern_chr) {
                
                loc_mtx <- stringr::str_locate(
                  
                  string =
                    stringr::str_to_lower(
                      x_chr
                    ),
                  
                  pattern =
                    stringr::fixed(
                      stringr::str_to_lower(
                        pattern_chr
                      )
                    )
                  
                )
                
                tibble::tibble(
                  
                  pattern_chr =
                    pattern_chr,
                  
                  start_int =
                    loc_mtx[1],
                  
                  end_int =
                    loc_mtx[2]
                  
                )
                
              }
              
            ) %>%
              
              dplyr::filter(
                !is.na(start_int)
              )
            
            if (nrow(
              positions_tb
            ) > 0) {
              
              first_match_tb <-
                positions_tb %>%
                dplyr::arrange(
                  start_int
                ) %>%
                dplyr::slice(1)
              
              if (isTRUE(
                remove_keep_after_pattern_lgl
              )) {
                
                x_chr <- substr(
                  
                  x_chr,
                  
                  first_match_tb$end_int + 1,
                  
                  nchar(x_chr)
                  
                )
                
              } else {
                
                x_chr <- substr(
                  
                  x_chr,
                  
                  first_match_tb$start_int,
                  
                  nchar(x_chr)
                  
                )
                
              }
              
            }
            
          }
          
          stringr::str_squish(
            x_chr
          )
          
        }
        
      ) %>%
      
      dplyr::ungroup()
    
  }
  
  if (!is.null(
    remove_trailing_patterns_chr
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        .cleaned_chr = purrr::map_chr(
          
          .cleaned_chr,
          
          function(x_chr) {
            
            if (is.na(x_chr))
              return(
                NA_character_
              )
            
            for (pattern_chr in
                 remove_trailing_patterns_chr) {
              
              if (stringr::str_ends(
                
                string = x_chr,
                
                pattern =
                stringr::fixed(
                  pattern_chr
                )
                
              )) {
                
                x_chr <- substr(
                  
                  x_chr,
                  
                  1,
                  
                  nchar(x_chr) -
                    nchar(
                      pattern_chr
                    )
                  
                )
                
              }
              
            }
            
            stringr::str_squish(
              x_chr
            )
            
          }
          
        )
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::mutate(
      
      !!source_col :=
        .cleaned_chr
      
    ) %>%
    
    dplyr::select(
      -.cleaned_chr
    )
  
}

# [Retired from functions.R: lines 12192-12371]
transform_to_expand_distress_subgroups <- function(
    .data,
    source_col,
    subgroup_col = "Subgroup",
    patterns_chr = c(
      "high distress",
      "low distress"
    )) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  subgroup_col <- rlang::sym(
    subgroup_col
  )
  
  expand_subgroups <- function(
    text_chr,
    patterns_chr) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          Subgroup = NA_character_,
          
          Expanded_Text = text_chr
          
        )
        
      )
      
    }
    
    if (
      
      !stringr::str_detect(
        
        text_chr,
        
        stringr::regex(
          "high distress.*low distress|low distress.*high distress",
          ignore_case = TRUE
        )
        
      )
      
    ) {
      
      return(
        
        tibble::tibble(
          
          Subgroup = NA_character_,
          
          Expanded_Text = text_chr
          
        )
        
      )
      
    }
    
    high_hit_chr <-
      
      stringr::str_extract(
        
        text_chr,
        
        stringr::regex(
          "Dominant\\s*\\(high distress\\)",
          ignore_case = TRUE
        )
        
      )
    
    low_hit_chr <-
      
      stringr::str_extract(
        
        text_chr,
        
        stringr::regex(
          "\\$[0-9,]+(?:\\.[0-9]+)?\\s*\\(low distress\\)",
          ignore_case = TRUE
        )
        
      )
    
    dplyr::bind_rows(
      
      tibble::tibble(
        
        Subgroup =
          "High distress",
        
        Expanded_Text =
          
          ifelse(
            
            is.na(high_hit_chr),
            
            text_chr,
            
            "Dominant"
            
          )
        
      ),
      
      tibble::tibble(
        
        Subgroup =
          "Low distress",
        
        Expanded_Text =
          
          ifelse(
            
            is.na(low_hit_chr),
            
            text_chr,
            
            stringr::str_remove(
              low_hit_chr,
              "\\s*\\(low distress\\)"
            )
            
          )
        
      )
      
    )
    
  }
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .subgroup_ls = list(
        
        expand_subgroups(
          
          text_chr =
            
            as.character(
              !!source_col
            ),
          
          patterns_chr =
            patterns_chr
          
        )
        
      )
      
    ) %>%
    
    tidyr::unnest(
      .subgroup_ls
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::rename(
      
      !!subgroup_col :=
        Subgroup
      
    )
  
}

# [Retired from functions.R: lines 12372-12669]
transform_to_expand_horizons <- function(
    .data,
    source_col,
    horizon_patterns_chr = c(
      "1-year",
      "31-year",
      "1 year",
      "3-month",
      "6mth",
      "1yr"
    ),
    horizon_col = "Horizon_Label",
    horizon_text_col = "Horizon_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  horizon_col <- rlang::sym(
    horizon_col
  )
  
  horizon_text_col <- rlang::sym(
    horizon_text_col
  )
  
  extract_horizons <- function(
    text_chr,
    horizon_patterns_chr) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          Horizon_Label =
            NA_character_,
          
          Horizon_Text =
            text_chr
          
        )
        
      )
      
    }
    
    detected_chr <-
      
      horizon_patterns_chr[
        
        purrr::map_lgl(
          
          horizon_patterns_chr,
          
          ~ stringr::str_detect(
            
            text_chr,
            
            stringr::fixed(
              .x,
              ignore_case = TRUE
            )
            
          )
          
        )
        
      ]
    
    if (
      length(
        detected_chr
      ) <= 1
    ) {
      
      return(
        
        tibble::tibble(
          
          Horizon_Label =
            detected_chr %||%
            NA_character_,
          
          Horizon_Text =
            text_chr
          
        )
        
      )
      
    }
    
    starts_int <-
      
      purrr::map_int(
        
        detected_chr,
        
        function(pattern_chr) {
          
          stringr::str_locate(
            
            stringr::str_to_lower(
              text_chr
            ),
            
            stringr::fixed(
              stringr::str_to_lower(
                pattern_chr
              )
            )
            
          )[1]
          
        }
        
      )
    
    ord_int <-
      
      order(
        starts_int
      )
    
    detected_chr <-
      
      detected_chr[
        ord_int
      ]
    
    starts_int <-
      
      starts_int[
        ord_int
      ]
    
    out_ls <- vector(
      "list",
      length(
        detected_chr
      )
    )
    
    for (
      i in seq_along(
        detected_chr
      )
    ) {
      
      start_pos <-
        
        starts_int[i]
      
      end_pos <-
        
        if (
          i <
          length(
            starts_int
          )
        ) {
          
          starts_int[
            i + 1
          ] - 1
          
        } else {
          
          nchar(
            text_chr
          )
          
        }
      
      segment_chr <-
        
        substr(
          
          text_chr,
          
          start_pos,
          
          end_pos
          
        )
      
      prefix_chr <-
        
        stringr::str_extract(
          
          text_chr,
          
          "^[^:]+:"
          
        )
      
      if (
        
        !is.na(
          prefix_chr
        ) &&
        
        !stringr::str_starts(
          
          stringr::str_trim(
            segment_chr
          ),
          
          stringr::fixed(
            prefix_chr
          )
          
        )
        
      ) {
        
        segment_chr <-
          
          paste(
            
            prefix_chr,
            
            stringr::str_trim(
              segment_chr
            )
            
          )
        
      }
      
      out_ls[[i]] <-
        
        tibble::tibble(
          
          Horizon_Label =
            detected_chr[i],
          
          Horizon_Text =
            
            stringr::str_squish(
              segment_chr
            )
          
        )
      
    }
    
    dplyr::bind_rows(
      out_ls
    )
    
  }
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .horizon_ls = list(
        
        extract_horizons(
          
          text_chr =
            as.character(
              !!source_col
            ),
          
          horizon_patterns_chr =
            horizon_patterns_chr
          
        )
        
      )
      
    ) %>%
    
    tidyr::unnest(
      .horizon_ls
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::rename(
      
      !!horizon_col :=
        Horizon_Label,
      
      !!horizon_text_col :=
        Horizon_Text
      
    )
  
}

# [Retired from functions.R: lines 12670-12731]
transform_to_expand_multiple_matches <- function(
    .data,
    source_col,
    multiple_matches_col,
    separator_chr = ";") {
  
  source_col <- rlang::ensym(source_col)
  multiple_matches_col <- rlang::ensym(
    multiple_matches_col
  )
  
  source_col_nm_chr <- rlang::as_name(
    source_col
  )
  
  multiple_matches_col_nm_chr <- rlang::as_name(
    multiple_matches_col
  )
  
  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      
      .expanded_values_chr = list(
        
        if (is.na(
          .data[[multiple_matches_col_nm_chr]]
        )) {
          
          as.character(
            .data[[source_col_nm_chr]]
          )
          
        } else {
          
          trimws(
            unlist(
              strsplit(
                .data[[multiple_matches_col_nm_chr]],
                separator_chr,
                fixed = TRUE
              )
            )
          )
          
        }
        
      )
      
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest_longer(
      .expanded_values_chr
    ) %>%
    dplyr::mutate(
      !!source_col := .expanded_values_chr
    ) %>%
    dplyr::select(
      -.expanded_values_chr
    )
  
}

# [Retired from functions.R: lines 13244-13364]
transform_to_expand_study_perspectives <- function(
    .data,
    perspective_col = "Result_Perspective",
    source_perspective_col =
      "Study_Perspective",
    perspective_normalization_ls
) {
  
  perspective_col <-
    rlang::ensym(
      perspective_col
    )
  
  source_perspective_col <-
    rlang::ensym(
      source_perspective_col
    )
  
  rows_to_expand_tb <-
    
    .data %>%
    
    dplyr::filter(
      
      is.na(
        !!perspective_col
      )
      
    ) %>%
    
    dplyr::filter(
      
      !is.na(
        !!source_perspective_col
      )
      
    ) %>%
    
    dplyr::filter(
      
      stringr::str_detect(
        
        as.character(
          !!source_perspective_col
        ),
        
        "\\r\\n|\\n|;"
        
      )
      
    )
  
  rows_not_to_expand_tb <-
    
    dplyr::anti_join(
      
      .data,
      
      rows_to_expand_tb,
      
      by = names(.data)
      
    )
  
  rows_to_expand_tb <-
    
    rows_to_expand_tb %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .expanded_perspectives =
        
        list(
          
          get_study_perspective_blocks(
            
            perspective_chr =
              
              as.character(
                !!source_perspective_col
              ),
            
            perspective_normalization_ls =
              
              perspective_normalization_ls
            
          )
          
        )
      
    ) %>%
    
    tidyr::unnest(
      .expanded_perspectives
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::mutate(
      
      !!perspective_col :=
        
        Expanded_Perspective
      
    ) %>%
    
    dplyr::select(
      -Expanded_Perspective
    )
  
  dplyr::bind_rows(
    
    rows_not_to_expand_tb,
    
    rows_to_expand_tb
    
  )
  
}

# [Retired from functions.R: lines 14701-14921]
transform_to_extract_split_segment <- function(
    .data,
    split_pattern_col,
    target_col,
    end_patterns_chr = NULL,
    remainder_col = NULL) {
  
  split_pattern_col <- rlang::ensym(
    split_pattern_col
  )
  
  target_col <- rlang::ensym(
    target_col
  )
  
  if (!is.null(remainder_col)) {
    remainder_col <- rlang::ensym(
      remainder_col
    )
  }
  
  target_col_nm_chr <- rlang::as_name(
    target_col
  )
  
  outp_tb <- .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      
      .segment_chr = {
        
        text_chr <- as.character(
          !!target_col
        )
        
        split_pattern_chr <- as.character(
          !!split_pattern_col
        )
        
        if (is.na(split_pattern_chr)) {
          
          text_chr
          
        } else {
          
          split_num_int <- as.integer(
            gsub(
              "[()]",
              "",
              split_pattern_chr
            )
          )
          
          next_pattern_chr <- paste0(
            "\\(",
            split_num_int + 1,
            "\\)"
          )
          
          start_loc_int <- stringr::str_locate(
            text_chr,
            stringr::fixed(
              split_pattern_chr
            )
          )[2]
          
          if (is.na(start_loc_int)) {
            
            text_chr
            
          } else {
            
            remaining_chr <- trimws(
              substr(
                text_chr,
                start_loc_int + 1,
                nchar(text_chr)
              )
            )
            
            next_loc_mtx <- stringr::str_locate(
              remaining_chr,
              next_pattern_chr
            )
            
            if (!is.na(next_loc_mtx[1])) {
              
              trimws(
                substr(
                  remaining_chr,
                  1,
                  next_loc_mtx[1] - 1
                )
              )
              
            } else {
              
              remaining_chr
              
            }
            
          }
          
        }
        
      },
      
      .remainder_chr = {
        
        if (is.null(end_patterns_chr)) {
          
          NA_character_
          
        } else {
          
          terminal_pattern_chr <- end_patterns_chr[
            purrr::detect_index(
              end_patterns_chr,
              ~ stringr::str_detect(
                .segment_chr,
                stringr::fixed(.x)
              )
            )
          ]
          
          if (length(terminal_pattern_chr) == 0 ||
              identical(
                terminal_pattern_chr,
                character(0)
              )) {
            
            NA_character_
            
          } else {
            
            split_mtx <- stringr::str_split_fixed(
              .segment_chr,
              stringr::fixed(
                terminal_pattern_chr
              ),
              n = 2
            )
            
            trimws(
              split_mtx[1, 2]
            )
            
          }
          
        }
        
      },
      
      .segment_chr = {
        
        if (is.null(end_patterns_chr)) {
          
          .segment_chr
          
        } else {
          
          terminal_pattern_chr <- end_patterns_chr[
            purrr::detect_index(
              end_patterns_chr,
              ~ stringr::str_detect(
                .segment_chr,
                stringr::fixed(.x)
              )
            )
          ]
          
          if (length(terminal_pattern_chr) == 0 ||
              identical(
                terminal_pattern_chr,
                character(0)
              )) {
            
            .segment_chr
            
          } else {
            
            trimws(
              stringr::str_split_fixed(
                .segment_chr,
                stringr::fixed(
                  terminal_pattern_chr
                ),
                n = 2
              )[1, 1]
            )
            
          }
          
        }
        
      }
      
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      !!target_col := .segment_chr
    ) %>%
    dplyr::select(
      -.segment_chr
    )
  
  if (!is.null(remainder_col)) {
    
    outp_tb <- outp_tb %>%
      dplyr::mutate(
        !!remainder_col := .remainder_chr
      )
    
  }
  
  outp_tb %>%
    dplyr::select(
      -dplyr::any_of(".remainder_chr")
    )
  
}

# [Retired from functions.R: lines 15097-15270]
transform_to_extract_variant_segment <- function(
    .data,
    source_col,
    text_col,
    multiple_matches_col,
    variants_ls,
    delimiter_chr = ":",
    end_patterns_chr = NULL,
    continuation_patterns_chr = NULL,
    fallback_to_end_patterns_lgl = TRUE,
    remainder_col = NULL,
    original_text_col = NULL,
    debug_lgl = FALSE) {
  
  source_col <- rlang::ensym(source_col)
  
  text_col <- rlang::ensym(text_col)
  
  multiple_matches_col <- rlang::ensym(
    multiple_matches_col
  )
  
  if (!is.null(remainder_col)) {
    
    remainder_col <- rlang::ensym(
      remainder_col
    )
    
  }
  
  if (!is.null(original_text_col)) {
    
    original_text_col <- rlang::ensym(
      original_text_col
    )
    
  }
  
  outp_tb <- .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .original_text_chr =
        as.character(
          !!text_col
        ),
      
      .result_ls = list(
        
        if (is.na(
          !!multiple_matches_col
        )) {
          
          list(
            segment_chr = as.character(
              !!text_col
            ),
            remainder_chr = NA_character_,
            matched_start_pattern_chr = NA_character_,
            matched_terminal_pattern_chr = NA_character_,
            used_fallback_lgl = FALSE
          )
          
        } else {
          
          get_variant_segment(
            
            text_chr = as.character(
              !!text_col
            ),
            
            category_chr = as.character(
              !!source_col
            ),
            
            variants_ls = variants_ls,
            
            delimiter_chr = delimiter_chr,
            
            end_patterns_chr =
              end_patterns_chr,
            
            continuation_patterns_chr =
              continuation_patterns_chr,
            
            fallback_to_end_patterns_lgl =
              fallback_to_end_patterns_lgl
            
          )
          
        }
        
      )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::mutate(
      
      !!text_col := purrr::map_chr(
        .result_ls,
        "segment_chr"
      )
      
    )
  
  if (!is.null(remainder_col)) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!remainder_col :=
          purrr::map_chr(
            .result_ls,
            "remainder_chr"
          )
        
      )
    
  }
  
  if (!is.null(original_text_col)) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          .original_text_chr
        
      )
    
  }
  
  if (isTRUE(debug_lgl)) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        matched_start_pattern_chr =
          purrr::map_chr(
            .result_ls,
            "matched_start_pattern_chr"
          ),
        
        matched_terminal_pattern_chr =
          purrr::map_chr(
            .result_ls,
            "matched_terminal_pattern_chr"
          ),
        
        used_fallback_lgl =
          purrr::map_lgl(
            .result_ls,
            "used_fallback_lgl"
          )
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      -.result_ls,
      -.original_text_chr
    )
  
}

# [Retired from functions.R: lines 15369-15441]
transform_to_filtered_patterns <- function(
    .data,
    col,
    allowable_patterns_chr = NULL,
    banned_patterns_chr = NULL) {
  
  col <- rlang::ensym(col)
  
  .data %>%
    dplyr::filter(
      
      purrr::map_lgl(
        
        as.character(!!col),
        
        function(x) {
          
          if (is.na(x))
            return(FALSE)
          
          x_lower_chr <- stringr::str_to_lower(x)
          
          allowable_lgl <- if (is.null(
            allowable_patterns_chr
          )) {
            
            TRUE
            
          } else {
            
            any(
              stringr::str_detect(
                string = x_lower_chr,
                pattern = stringr::fixed(
                  stringr::str_to_lower(
                    allowable_patterns_chr
                  )
                )
              )
            )
            
          }
          
          banned_lgl <- if (is.null(
            banned_patterns_chr
          )) {
            
            FALSE
            
          } else {
            
            any(
              stringr::str_detect(
                string = x_lower_chr,
                pattern = stringr::fixed(
                  stringr::str_to_lower(
                    banned_patterns_chr
                  )
                )
              )
            )
            
          }
          
          allowable_lgl & !banned_lgl
          
        }
        
      )
      
    )
  
}

# [Retired from functions.R: lines 15649-15884]
transform_to_permissible_values <- function(.data,
                                            source_col,
                                            permissible_values_chr,
                                            original_value_col,
                                            multiple_matches_col,
                                            residual_value_col = NULL,
                                            unmatched_action_chr = c(
                                              "error",
                                              "leave",
                                              "set_na"
                                            )) {
  
  unmatched_action_chr <- match.arg(
    unmatched_action_chr
  )
  
  source_col <- rlang::ensym(source_col)
  original_value_col <- rlang::ensym(original_value_col)
  multiple_matches_col <- rlang::ensym(multiple_matches_col)
  
  if (!is.null(residual_value_col)) {
    residual_value_col <- rlang::ensym(
      residual_value_col
    )
  }
  
  source_col_nm_chr <- rlang::as_name(
    source_col
  )
  
  outp_tb <- .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      
      .matches_chr = list({
        
        value_chr <- as.character(
          !!source_col
        )
        
        exact_idx <- match(
          tolower(value_chr),
          tolower(permissible_values_chr)
        )
        
        if (!is.na(exact_idx)) {
          
          permissible_values_chr[
            exact_idx
          ]
          
        } else {
          
          permissible_values_chr[
            stringr::str_detect(
              string = stringr::str_to_lower(
                value_chr
              ),
              pattern = stringr::fixed(
                stringr::str_to_lower(
                  permissible_values_chr
                )
              )
            )
          ]
          
        }
        
      }),
      
      .n_matches_int = length(
        .matches_chr
      ),
      
      .replacement_chr = {
        
        if (.n_matches_int == 1) {
          .matches_chr[[1]]
        } else {
          NA_character_
        }
        
      },
      
      !!original_value_col := dplyr::case_when(
        !is.na(.replacement_chr) &
          .replacement_chr != as.character(
            !!source_col
          ) ~ as.character(
            !!source_col
          ),
        TRUE ~ NA_character_
      ),
      
      !!multiple_matches_col := dplyr::case_when(
        .n_matches_int > 1 ~ paste(
          sort(.matches_chr),
          collapse = "; "
        ),
        TRUE ~ NA_character_
      ),
      
      !!source_col := dplyr::coalesce(
        .replacement_chr,
        as.character(
          !!source_col
        )
      )
      
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -.matches_chr,
      -.n_matches_int,
      -.replacement_chr
    )
  
  original_col_nm_chr <- rlang::as_name(
    original_value_col
  )
  
  multiple_matches_col_nm_chr <- rlang::as_name(
    multiple_matches_col
  )
  
  unmatched_lgl <- is.na(
    outp_tb[[original_col_nm_chr]]
  ) &
    is.na(
      outp_tb[[multiple_matches_col_nm_chr]]
    ) &
    !(
      tolower(
        outp_tb[[source_col_nm_chr]]
      ) %in%
        tolower(
          permissible_values_chr
        )
    )
  
  if (unmatched_action_chr == "error") {
    
    unmatched_chr <- unique(
      outp_tb[[source_col_nm_chr]][
        unmatched_lgl
      ]
    )
    
    if (length(unmatched_chr) > 0) {
      
      stop(
        paste0(
          "No permissible value found for: ",
          paste(
            unmatched_chr,
            collapse = "; "
          )
        ),
        call. = FALSE
      )
      
    }
    
  }
  
  if (unmatched_action_chr == "set_na") {
    
    outp_tb <- outp_tb %>%
      dplyr::mutate(
        
        !!original_value_col := dplyr::if_else(
          unmatched_lgl &
            is.na(.data[[original_col_nm_chr]]),
          as.character(.data[[source_col_nm_chr]]),
          .data[[original_col_nm_chr]]
        ),
        
        !!source_col := dplyr::if_else(
          unmatched_lgl,
          NA_character_,
          as.character(.data[[source_col_nm_chr]])
        )
        
      )
    
  }
  
  if (!is.null(
    residual_value_col
  )) {
    
    outp_tb <- outp_tb %>%
      dplyr::mutate(
        
        !!residual_value_col := dplyr::if_else(
          
          !is.na(
            .data[[original_col_nm_chr]]
          ),
          
          {
            residual_chr <- stringr::str_remove_all(
              string = .data[[
                original_col_nm_chr
              ]],
              pattern = stringr::regex(
                .data[[
                  source_col_nm_chr
                ]],
                ignore_case = TRUE
              )
            )
            
            residual_chr <- stringr::str_squish(
              residual_chr
            )
            
            dplyr::if_else(
              residual_chr == "",
              NA_character_,
              residual_chr
            )
            
          },
          
          NA_character_
          
        )
        
      )
    
  }
  
  outp_tb
  
}

# [Retired from functions.R: lines 15885-15966]
transform_to_resolved_source_conflicts <- function(
    .data,
    source_preference_chr = c("extended", "summary"),
    source_overrides_tb = NULL,
    id_col_chr = "Paper_id",
    source_col_chr = "Source_Type",
    metric_col_chr = "Metric_Name",
    conflict_audit_tb = NULL
) {
  id_sym     <- rlang::sym(id_col_chr)
  src_sym    <- rlang::sym(source_col_chr)
  metric_sym <- rlang::sym(metric_col_chr)
  
  pref_rank_int <- seq_along(source_preference_chr)
  names(pref_rank_int) <- source_preference_chr
  
  out_tb <- .data %>%
    dplyr::mutate(
      .pref_rank_int = dplyr::coalesce(pref_rank_int[as.character(!!src_sym)], length(pref_rank_int) + 1L)
    )
  
  if (!is.null(source_overrides_tb) && nrow(source_overrides_tb) > 0L) {
    join_cols_chr <- intersect(names(source_overrides_tb), c(id_col_chr, metric_col_chr))
    out_tb <- out_tb %>%
      dplyr::left_join(
        source_overrides_tb %>%
          dplyr::select(dplyr::all_of(c(join_cols_chr, "Preferred_Source"))),
        by = join_cols_chr
      ) %>%
      dplyr::mutate(
        .chosen_source_chr = dplyr::coalesce(Preferred_Source, source_preference_chr[1L]),
        .override_match_lgl = !is.na(Preferred_Source) & as.character(!!src_sym) == Preferred_Source
      )
  } else {
    out_tb <- out_tb %>%
      dplyr::mutate(
        .chosen_source_chr = source_preference_chr[1L],
        .override_match_lgl = FALSE
      )
  }
  
  if (!is.null(conflict_audit_tb) && nrow(conflict_audit_tb) > 0L) {
    conflict_keys_tb <- conflict_audit_tb %>%
      dplyr::select(dplyr::all_of(c(id_col_chr, metric_col_chr, "conflict_status_chr"))) %>%
      dplyr::distinct()
    
    out_tb <- out_tb %>%
      dplyr::left_join(conflict_keys_tb, by = c(id_col_chr, metric_col_chr)) %>%
      dplyr::mutate(
        Source_Conflict_Flag = dplyr::coalesce(conflict_status_chr, "Unchecked")
      ) %>%
      dplyr::select(-conflict_status_chr)
  } else {
    out_tb <- out_tb %>%
      dplyr::mutate(Source_Conflict_Flag = "Unchecked")
  }
  
  out_tb %>%
    dplyr::group_by(!!id_sym, !!metric_sym) %>%
    dplyr::mutate(
      .has_chosen_lgl = any(as.character(!!src_sym) == .chosen_source_chr)
    ) %>%
    dplyr::filter(
      dplyr::n() == 1L |
        (.has_chosen_lgl & as.character(!!src_sym) == .chosen_source_chr) |
        (!.has_chosen_lgl & .pref_rank_int == min(.pref_rank_int))
    ) %>%
    dplyr::slice(1L) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      Resolved_Source = as.character(!!src_sym),
      Source_Resolution_Rule = dplyr::case_when(
        .override_match_lgl ~ "Manual_Override",
        dplyr::n() == 0L ~ "Fallback",
        TRUE ~ "Priority_Order"
      )
    ) %>%
    dplyr::select(
      -.pref_rank_int,
      -dplyr::any_of(c("Preferred_Source", ".chosen_source_chr", ".override_match_lgl", ".has_chosen_lgl"))
    )
}

# [Retired from functions.R: lines 16038-16086]
transform_to_split_cases <- function(.data,
                                     col,
                                     split_pattern_col = NULL) {
  
  col <- rlang::ensym(col)
  
  if (!is.null(split_pattern_col)) {
    split_pattern_col <- rlang::ensym(
      split_pattern_col
    )
  }
  
  outp_tb <- .data %>%
    dplyr::mutate(
      .split = purrr::map(
        !!col,
        make_split_cases
      )
    ) %>%
    tidyr::unnest(
      .split
    ) %>%
    dplyr::mutate(
      !!col := value_chr
    ) %>%
    dplyr::select(
      -value_chr
    )
  
  if (!is.null(split_pattern_col)) {
    
    outp_tb <- outp_tb %>%
      dplyr::rename(
        !!split_pattern_col :=
          split_pattern_chr
      )
    
  } else {
    
    outp_tb <- outp_tb %>%
      dplyr::select(
        -split_pattern_chr
      )
    
  }
  
  outp_tb
  
}

# [Retired from functions.R: lines 16087-16121]
transform_to_split_cols <- function(.data,
                                    source_col,
                                    before_col,
                                    after_col,
                                    split_pattern_chr = ":") {
  
  source_col <- rlang::ensym(source_col)
  before_col <- rlang::ensym(before_col)
  after_col <- rlang::ensym(after_col)
  
  .data %>%
    dplyr::mutate(
      .split = stringr::str_split_fixed(
        string = as.character(!!source_col),
        pattern = stringr::fixed(split_pattern_chr),
        n = 2
      ),
      !!before_col := trimws(
        dplyr::if_else(
          .split[, 2] == "",
          as.character(!!source_col),
          .split[, 1]
        )
      ),
      !!after_col := trimws(
        dplyr::if_else(
          .split[, 2] == "",
          as.character(!!source_col),
          .split[, 2]
        )
      )
    ) %>%
    dplyr::select(-.split)
  
}

# [Retired from functions.R: lines 16447-16482]
validate_assembly_strategy <- function(
    comparison_result_candidate_tb
) {
  
  expected_strategy_chr <-
    
    dplyr::case_when(
      
      comparison_result_candidate_tb$
        Result_Entity_Grammar ==
        "Comparison" ~
        "Comparison_Driven",
      
      comparison_result_candidate_tb$
        Result_Entity_Grammar ==
        "Intervention" ~
        "Intervention_Driven",
      
      TRUE ~
        "Metadata_Driven"
      
    )
  
  stopifnot(
    
    all(
      
      comparison_result_candidate_tb$
        Assembly_Strategy ==
        expected_strategy_chr
      
    )
    
  )
  
}

# [Retired from functions.R: lines 16483-16495]
validate_has_explicit_comparison <- function(
    text_chr,
    comparison_pattern_chr = "\\b(vs|versus)\\b"
) {
  
  stringr::str_detect(
    stringr::str_to_lower(
      text_chr
    ),
    comparison_pattern_chr
  )
  
}

# [Retired from functions.R: lines 16707-16726]
validate_no_self_loop_comparisons <- function(
    comparison_network_enriched_tb
) {
  
  stopifnot(
    
    nrow(
      
      comparison_network_enriched_tb %>%
        
        dplyr::filter(
          Final_Intervention ==
            Final_Comparator
        )
      
    ) == 0
    
  )
  
}

# [Retired from functions.R: lines 16728-16731]
# Backwards-compatible wrapper for existing AUD-pilot code
validate_non_aud_currency <- function(curr_code_chr) {
  validate_non_target_currency(curr_code_chr, target_currency_chr = "AUD")
}

# [Retired from functions.R: lines 16741-16771]
validate_paper_statistic_blocks <- function(
    final_normalized_tb,
    target_values_chr = c(
      "QALY",
      "MADRS"),
    target_papers_chr = c("432")
) {
  
  paper_tb <-
    
    final_normalized_tb %>%
    
    dplyr::filter(
      Paper_id %in% target_papers_chr
    )
  
  stopifnot(
    
    all(
      
      target_values_chr %in%
        
        unique(
          paper_tb$Result_Dimension
        )
      
    )
    
  )
  
}

# [Retired from functions.R: lines 16772-16802]
validate_pattern_list <- function(
    patterns_ls
) {
  
  purrr::imap_dfr(
    
    patterns_ls,
    
    function(
    patterns_chr,
    group_chr
    ) {
      
      get_nested_patterns(
        patterns_chr
      ) %>%
        
        dplyr::mutate(
          
          Pattern_Group =
            group_chr,
          
          .before = 1
          
        )
      
    }
    
  )
  
}

# [Retired from functions.R: lines 16847-16870]
validate_result_entity_grammar <- function(
    comparison_result_candidate_tb
) {
  
  allowed_values_chr <- c(
    "Comparison",
    "Intervention",
    "None"
  )
  
  stopifnot(
    
    all(
      
      comparison_result_candidate_tb$
        Result_Entity_Grammar %in%
        
        allowed_values_chr
      
    )
    
  )
  
}

