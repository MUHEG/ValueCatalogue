# Functions go here prior to export to libraries
add_prefix_text <- function(
    extracted_chr,
    prefix_chr
) {
  
  if (
    is.na(extracted_chr) ||
    extracted_chr == ""
  ) {
    
    return(
      extracted_chr
    )
    
  }
  
  if (
    is.na(prefix_chr)
  ) {
    
    return(
      extracted_chr
    )
    
  }
  
  if (
    
    stringr::str_starts(
      
      extracted_chr,
      
      stringr::fixed(
        prefix_chr
      )
      
    )
    
  ) {
    
    return(
      extracted_chr
    )
    
  }
  
  stringr::str_squish(
    
    paste(
      prefix_chr,
      extracted_chr
    )
    
  )
  
}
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
get_clean_cost_text <- function(
    text_chr,
    cost_terminator_patterns_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  cutoff_pos_int <-
    
    purrr::map_dbl(
      
      cost_terminator_patterns_chr,
      
      function(pattern_chr) {
        
        loc_int <-
          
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
        
        if (
          is.na(loc_int)
        ) {
          
          return(
            Inf
          )
          
        }
        
        loc_int
        
      }
      
    ) %>%
    
    min()
  
  if (
    is.finite(
      cutoff_pos_int
    )
  ) {
    
    text_chr <-
      
      substr(
        
        text_chr,
        
        1,
        
        cutoff_pos_int - 1
        
      )
    
  }
  
  stringr::str_squish(
    text_chr
  )
  
}
get_ce_results_from_extended_tb <- function(
    extended_tb,
    id_col_chr = "paper_id",
    results_col_chr = "Results"
) {
  id_sym  <- rlang::sym(id_col_chr)
  res_sym <- rlang::sym(results_col_chr)
  
  clean_label_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    x_chr %>%
      stringr::str_remove(":\\s*$") %>%
      stringr::str_remove("\\s*\\([^)]*\\)\\s*$") %>%
      stringr::str_squish()
  }
  
  normalize_comp_key_chr <- function(int_chr, comp_chr) {
    if (is.na(int_chr) || is.na(comp_chr) ||
        stringr::str_squish(int_chr) == "" || stringr::str_squish(comp_chr) == "") {
      return(NA_character_)
    }
    paste(
      stringr::str_squish(stringr::str_to_lower(int_chr)),
      "vs",
      stringr::str_squish(stringr::str_to_lower(comp_chr))
    )
  }
  
  normalize_horizon_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    low_chr <- stringr::str_to_lower(x_chr)
    
    m_months <- suppressWarnings(
      as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?months?\\b")[, 2])
    )
    m_years <- suppressWarnings(
      as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?years?\\b")[, 2])
    )
    
    dplyr::case_when(
      stringr::str_detect(low_chr, "\\blifetime\\b") ~ "Lifetime",
      !is.na(m_years) ~ paste0(m_years, "-year"),
      !is.na(m_months) & (m_months %% 12L == 0L) ~ paste0(m_months %/% 12L, "-year"),
      !is.na(m_months) ~ paste0(m_months, "-month"),
      TRUE ~ stringr::str_squish(x_chr)
    )
  }
  
  normalize_perspective_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    low_chr <- stringr::str_to_lower(x_chr)
    
    dplyr::case_when(
      stringr::str_detect(low_chr, "societal") ~ "Societal",
      stringr::str_detect(low_chr, "payer|third[- ]party|government|medicare|nhs") ~ "Payer",
      stringr::str_detect(low_chr, "health\\s*(sector|system|care)|clinical") ~ "Healthcare",
      TRUE ~ stringr::str_squish(x_chr)
    )
  }
  
  parse_ce_line_values <- function(line_chr) {
    lead_chr <- stringr::str_remove_all(line_chr, "\\([^)]*\\)")
    lead_chr <- stringr::str_remove(
      lead_chr,
      "(?i)\\b(wtp|probability cost-effective|ce plane|efficiency frontier)\\b.*$"
    )
    low_lead_chr <- stringr::str_to_lower(lead_chr)
    
    if (stringr::str_detect(low_lead_chr, "\\bdominant\\b|cost[- ]saving")) {
      return(list(value = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(low_lead_chr, "\\bdominated\\b")) {
      return(list(value = NA_real_, status = "Dominated"))
    }
    
    m_chr <- stringr::str_extract(
      lead_chr,
      "(?i)(?:icer|ce|cost-effectiveness)[^\\d+-−]*([+-−]?\\s*(?:A?\\$)?\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?)"
    )
    if (is.na(m_chr)) {
      m_chr <- stringr::str_extract(
        lead_chr,
        "(?i)(?:A?\\$)\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?"
      )
    }
    if (is.na(m_chr)) {
      return(list(value = NA_real_, status = "Other"))
    }
    
    mult_dbl <- dplyr::case_when(
      stringr::str_detect(stringr::str_to_lower(m_chr), "billion|\\bb\\b") ~ 1e9,
      stringr::str_detect(stringr::str_to_lower(m_chr), "million|\\bm\\b") ~ 1e6,
      stringr::str_detect(stringr::str_to_lower(m_chr), "\\bk\\b") ~ 1e3,
      TRUE ~ 1
    )
    
    clean_num_chr <- stringr::str_replace_all(
      m_chr,
      "(?i)[+-−]|A?\\$|,|\\s|billion|million|b|m|k",
      ""
    )
    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))
    if (is.na(val_dbl)) {
      return(list(value = NA_real_, status = "Other"))
    }
    
    sign_dbl <- if (stringr::str_detect(m_chr, "(?i)(?:^|[^a-z])[-−]")) -1 else 1
    list(value = sign_dbl * val_dbl * mult_dbl, status = "Numeric")
  }
  
  extract_lines_with_context <- function(raw_txt) {
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[lines_chr != ""]
    
    cur_horizon_chr <- NA_character_
    cur_perspective_chr <- NA_character_
    cur_int_chr <- NA_character_
    cur_comp_chr <- NA_character_
    rows_ls <- list()
    
    for (ln in lines_chr) {
      low_ln <- stringr::str_to_lower(ln)
      
      has_horizon_hdr <- stringr::str_detect(
        low_ln,
        "\\b\\d+\\s*[- ]?(months?|years?)\\b.*\\b(follow[- ]?up|horizon|effect)\\b|^\\d+\\s*[- ]?(months?|years?)\\b|\\blifetime\\b"
      ) && !stringr::str_detect(low_ln, "\\bicer\\b|incremental\\s+(cost|qaly|daly)")
      
      has_persp_hdr <- stringr::str_detect(
        low_ln,
        "^(health\\s*(sector|system|care)|societal|payer|third[- ]party)\\b.*:?$"
      ) && stringr::str_length(ln) <= 80L
      
      if (has_horizon_hdr) {
        cur_horizon_chr <- normalize_horizon_chr(ln)
      }
      if (has_persp_hdr) {
        cur_perspective_chr <- normalize_perspective_chr(ln)
      }
      
      if (stringr::str_detect(low_ln, "\\s+(?:vs\\.?|versus)\\s+")) {
        vs_parts_chr <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus)\\s+", n = 2L)[[1L]]
        if (length(vs_parts_chr) == 2L) {
          cur_int_chr <- clean_label_chr(vs_parts_chr[1L])
          cur_comp_chr <- clean_label_chr(vs_parts_chr[2L])
        }
      }
      
      lead_no_paren_chr <- stringr::str_to_lower(stringr::str_remove_all(ln, "\\([^)]*\\)"))
      inline_horizon_chr <- normalize_horizon_chr(
        stringr::str_extract(lead_no_paren_chr, "\\b\\d+\\s*[- ]?(months?|years?)\\b|\\blifetime\\b")
      )
      inline_persp_chr <- normalize_perspective_chr(
        stringr::str_extract(lead_no_paren_chr, "\\b(health\\s*(sector|system|care)|societal|payer)\\b")
      )
      
      eff_horizon_chr <- dplyr::coalesce(inline_horizon_chr, cur_horizon_chr)
      eff_persp_chr <- dplyr::coalesce(inline_persp_chr, cur_perspective_chr)
      
      is_non_icer_summary_line <- stringr::str_detect(
        low_ln,
        "^(probability cost-effective|ce plane|wtp)\\b"
      )
      
      if (!is_non_icer_summary_line && stringr::str_detect(
        low_ln,
        "\\bicer\\b|\\bdominant\\b|\\bdominated\\b|cost[- ]effectiveness|cost[- ]saving"
      )) {
        parsed_ce_ls <- parse_ce_line_values(ln)
        ci_ls <- get_uncertainty_bounds_from_text(ln)
        
        rows_ls[[length(rows_ls) + 1L]] <- tibble::tibble(
          Ext_Perspective = eff_persp_chr,
          Ext_Time_Horizon = eff_horizon_chr,
          Ext_Intervention = cur_int_chr,
          Ext_Comparator = cur_comp_chr,
          Ext_Comp_Key = normalize_comp_key_chr(cur_int_chr, cur_comp_chr),
          Ext_CE_Value = parsed_ce_ls$value,
          Ext_CE_Status = parsed_ce_ls$status,
          Ext_CI_Lower = ci_ls$CI_Lower,
          Ext_CI_Upper = ci_ls$CI_Upper,
          Ext_CI_Lower_Status = ci_ls$CI_Lower_Status,
          Ext_CI_Upper_Status = ci_ls$CI_Upper_Status,
          Ext_CE_Text = ln
        )
      }
    }
    
    if (length(rows_ls) == 0L) {
      return(tibble::tibble(
        Ext_Perspective = character(),
        Ext_Time_Horizon = character(),
        Ext_Intervention = character(),
        Ext_Comparator = character(),
        Ext_Comp_Key = character(),
        Ext_CE_Value = numeric(),
        Ext_CE_Status = character(),
        Ext_CI_Lower = numeric(),
        Ext_CI_Upper = numeric(),
        Ext_CI_Lower_Status = character(),
        Ext_CI_Upper_Status = character(),
        Ext_CE_Text = character()
      ))
    }
    
    dplyr::bind_rows(rows_ls)
  }
  
  extended_tb %>%
    dplyr::transmute(
      Paper_id = as.character(!!id_sym),
      Raw_Results = as.character(!!res_sym)
    ) %>%
    dplyr::filter(!is.na(.data$Raw_Results) & stringr::str_squish(.data$Raw_Results) != "") %>%
    dplyr::mutate(Parsed_ls = purrr::map(.data$Raw_Results, extract_lines_with_context)) %>%
    dplyr::select(-"Raw_Results") %>%
    tidyr::unnest("Parsed_ls") %>%
    dplyr::group_by(
      .data$Paper_id,
      .persp_key = tidyr::replace_na(.data$Ext_Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Ext_Time_Horizon, "__NA__")
    ) %>%
    dplyr::mutate(
      Ext_Slice_Seq_Int = dplyr::row_number(),
      Ext_Slice_N_Int = dplyr::n()
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-".persp_key", -".horiz_key")
}


get_clean_outcome_text <- function(
    text_chr,
    outcome_terminator_patterns_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  cutoff_pos_int <-
    
    purrr::map_dbl(
      
      outcome_terminator_patterns_chr,
      
      function(pattern_chr) {
        
        loc_int <-
          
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
        
        if (
          is.na(loc_int)
        ) {
          
          return(
            Inf
          )
          
        }
        
        loc_int
        
      }
      
    ) %>%
    
    min()
  
  if (
    is.finite(
      cutoff_pos_int
    )
  ) {
    
    text_chr <-
      
      substr(
        
        text_chr,
        
        1,
        
        cutoff_pos_int - 1
        
      )
    
  }
  
  text_chr %>%
    
    stringr::str_remove(
      "^\\s*:\\s*"
    ) %>%
    
    stringr::str_squish()
  
}
get_clean_temporal_segment <- function(
    text_chr
) {
  
  out_chr <-
    
    text_chr %>%
    
    stringr::str_remove(
      ";\\s*$"
    ) %>%
    
    stringr::str_squish()
  
  out_chr[
    is.na(text_chr)
  ] <- NA_character_
  
  out_chr
  
}
get_comparison_components <- function(comparison_label_chr) {
  
  split_chr <-
    
    comparison_label_chr %>%
    
    stringr::str_split(
      "\\s+vs\\s+",
      n = 2
    ) %>%
    
    purrr::pluck(1)
  
  list(
    
    Comparison_Intervention_Label =
      split_chr[1] %||% NA_character_,
    
    Comparison_Comparator_Label =
      split_chr[2] %||% NA_character_
    
  )
  
}
get_confidence_interval <- function(
    text_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      list(
        
        lower =
          NA_character_,
        
        upper =
          NA_character_
        
      )
      
    )
    
  }
  
  ci_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      stringr::regex(
        
        "\\((95\\s*%?\\s*(CI|UI).*?)\\)",
        
        ignore_case = TRUE
        
      )
      
    )
  
  if (
    is.na(ci_chr)
  ) {
    
    return(
      
      list(
        
        lower =
          NA_character_,
        
        upper =
          NA_character_
        
      )
      
    )
    
  }
  
  ci_chr <-
    
    stringr::str_remove_all(
      ci_chr,
      "^\\(|\\)$"
    )
  
  ci_chr <-
    
    stringr::str_remove(
      
      ci_chr,
      
      stringr::regex(
        "^95\\s*%?\\s*(CI|UI)\\s*:?\\s*",
        ignore_case = TRUE
      )
      
    )
  
  bounds_chr <-
    
    stringr::str_split(
      
      ci_chr,
      
      stringr::regex(
        "\\s+to\\s+",
        ignore_case = TRUE
      )
      
    )[[1]]
  
  if (
    length(bounds_chr) != 2
  ) {
    
    return(
      
      list(
        
        lower =
          NA_character_,
        
        upper =
          NA_character_
        
      )
      
    )
    
  }
  
  list(
    
    lower =
      
      stringr::str_squish(
        bounds_chr[1]
      ),
    
    upper =
      
      stringr::str_squish(
        bounds_chr[2]
      )
    
  )
  
}
get_cost_blocks <- function(
    text_chr,
    cost_terminator_patterns_chr,
    cost_type_patterns_ls,
    keep_unmatched_rows_lgl = TRUE
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Cost_Type =
          NA_character_,
        
        Cost_Text =
          NA_character_
        
      )
      
    )
    
  }
  cost_type_patterns_ls <-
    
    update_to_normalized_list(
      cost_type_patterns_ls
    )
  matches_tb <- purrr::imap_dfr(
    
    cost_type_patterns_ls,
    
    function(
    patterns_chr,
    cost_type_chr
    ) {
      
      purrr::map_dfr(
        
        patterns_chr,
        
        function(pattern_chr) {
          
          locs_mtx <-
            
            stringr::str_locate_all(
              
              string =
                stringr::str_to_lower(
                  text_chr
                ),
              
              pattern =
                stringr::fixed(
                  stringr::str_to_lower(
                    pattern_chr
                  )
                )
              
            )[[1]]
          
          if (
            nrow(locs_mtx) == 0
          ) {
            
            return(
              tibble::tibble()
            )
            
          }
          
          tibble::tibble(
            
            Cost_Type =
              cost_type_chr,
            
            pattern_chr =
              pattern_chr,
            
            start_int =
              locs_mtx[,1],
            
            end_int =
              locs_mtx[,2]
            
          )
          
        }
        
      )
      
    }
    
  )
  
  if (
    nrow(matches_tb) == 0
  ) {
    
    if (
      keep_unmatched_rows_lgl
    ) {
      
      return(
        
        tibble::tibble(
          
          Cost_Type =
            NA_character_,
          
          Cost_Text =
            stringr::str_squish(
              text_chr
            )
          
        )
        
      )
      
    }
    
    return(
      tibble::tibble()
    )
    
  }
  
  matches_tb <-
    
    matches_tb %>%
    
    dplyr::mutate(
      
      match_width =
        end_int - start_int
      
    ) %>%
    
    dplyr::group_by(
      start_int
    ) %>%
    
    dplyr::slice_max(
      match_width,
      n = 1,
      with_ties = FALSE
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::arrange(
      start_int
    )
  
  out_ls <- vector(
    "list",
    nrow(matches_tb)
  )
  
  for (
    i in seq_len(
      nrow(matches_tb)
    )
  ) {
    
    start_pos <-
      
      matches_tb$end_int[i] + 1
    
    end_pos <-
      
      if (
        i < nrow(matches_tb)
      ) {
        
        matches_tb$start_int[
          i + 1
        ] - 1
        
      } else {
        
        nchar(
          text_chr
        )
        
      }
    
    out_ls[[i]] <-
      
      tibble::tibble(
        
        Cost_Type =
          
          matches_tb$
          Cost_Type[i],
        
        Cost_Text =
          
          get_clean_cost_text(
            
            substr(
              
              text_chr,
              
              start_pos,
              
              end_pos
              
            ),
            cost_terminator_patterns_chr =
              cost_terminator_patterns_chr
            
          )
        
      )
    
  }
  
  dplyr::bind_rows(
    out_ls
  )
  
}
# get_cost_details <- function(
#     cost_text_chr
# ) {
#   
#   parsed_ls <-
#     
#     get_numeric_result(
#       cost_text_chr
#     )
#   
#   tibble::tibble(
#     
#     Cost_Status =
#       parsed_ls$status,
#     
#     Cost_Value =
#       parsed_ls$value,
#     
#     Cost_Scale =
#       parsed_ls$scale
#     
#   )
#   
# }
get_cost_details <- function(
    cost_text_chr,
    cost_direction_patterns_ls,
    scale_multipliers_dbl
) {
  parsed_ls <- get_numeric_result(cost_text_chr)
  ci_ls     <- get_confidence_interval(cost_text_chr)
  ci_low_ls <- get_numeric_result(ci_ls$lower)
  ci_hi_ls  <- get_numeric_result(ci_ls$upper)
  
  val_dbl <- make_scaled_numeric_values(
    values_dbl = parsed_ls$value,
    scales_chr = parsed_ls$scale,
    scale_multipliers_dbl = scale_multipliers_dbl
  )
  
  cost_dir_chr <- get_cost_direction(
    cost_text_chr = cost_text_chr,
    cost_direction_patterns_ls = cost_direction_patterns_ls
  )
  
  val_signed_dbl <- dplyr::case_when(
    cost_dir_chr == "Negative" ~ -abs(val_dbl),
    cost_dir_chr == "Positive" ~  abs(val_dbl),
    TRUE ~ val_dbl
  )
  
  tibble::tibble(
    Cost_Status   = parsed_ls$status,
    Cost_Value    = val_signed_dbl,
    Cost_Scale    = parsed_ls$scale,
    Cost_CI_Lower = make_scaled_numeric_values(ci_low_ls$value, ci_low_ls$scale, scale_multipliers_dbl),
    Cost_CI_Upper = make_scaled_numeric_values(ci_hi_ls$value,  ci_hi_ls$scale,  scale_multipliers_dbl)
  )
}
get_cost_direction <- function(
    cost_text_chr,
    cost_direction_patterns_ls
) {
  if (is.na(cost_text_chr)) {
    return("Explicit_Sign")
  }
  
  text_lower_chr <- stringr::str_to_lower(cost_text_chr)
  
  for (direction_chr in names(cost_direction_patterns_ls)) {
    pattern_chr <- paste(
      cost_direction_patterns_ls[[direction_chr]],
      collapse = "|"
    )
    if (stringr::str_detect(text_lower_chr, pattern_chr)) {
      return(direction_chr)
    }
  }
  
  "Explicit_Sign"
}
get_cost_outcome_results_from_extended_tb <- function(
    extended_tb,
    id_col_chr = "paper_id",
    results_col_chr = "Results",
    ontology_ls = make_he_extraction_ontology_ls()
) {
  id_sym  <- rlang::sym(id_col_chr)
  res_sym <- rlang::sym(results_col_chr)
  
  cost_priority_chr <- ontology_ls$cost_priority_chr
  curr_re_chr       <- ontology_ls$currency_re_chr
  scale_re_chr      <- ontology_ls$scale_names_re_chr
  ci_prefix_re_chr  <- ontology_ls$headers_ls$ci_pref_re_chr
  ce_clause_re_chr  <- ontology_ls$headers_ls$ce_excl_re_chr
  cost_hdr_re_chr   <- ontology_ls$headers_ls$cost_re_chr
  out_hdr_re_chr    <- ontology_ls$headers_ls$outcome_re_chr
  hc_util_re_chr    <- ontology_ls$headers_ls$hc_util_re_chr
  
  match_ontology_first <- function(txt_chr, map_tb) {
    if (is.na(txt_chr) || !nzchar(txt_chr)) return(NA_character_)
    low_chr <- stringr::str_to_lower(txt_chr)
    for (i in seq_len(nrow(map_tb))) {
      if (stringr::str_detect(low_chr, map_tb$pattern[i])) {
        return(map_tb$label[i])
      }
    }
    NA_character_
  }
  
  detect_multiplier_num <- function(txt_chr) {
    if (is.na(txt_chr) || !nzchar(txt_chr)) return(1)
    m_tb <- ontology_ls$multipliers_tb
    for (i in seq_len(nrow(m_tb))) {
      if (stringr::str_detect(txt_chr, m_tb$pattern[i])) {
        return(m_tb$factor[i])
      }
    }
    1
  }
  
  normalize_text_for_bounds <- function(x_chr) {
    x_chr %>%
      stringr::str_replace_all("[\\u2212\\u2013\\u2014]", "-") %>%
      stringr::str_replace_all(paste0("-\\s*", curr_re_chr, "\\s*"), "-") %>%
      stringr::str_replace_all(paste0(curr_re_chr, "\\s*(?=\\d)"), "") %>%
      stringr::str_replace_all(ci_prefix_re_chr, "95% CI: ") %>%
      stringr::str_replace_all("(?<=\\d[mMbBkK]?)-\\s*(?=-?\\d)", " to ") %>%
      stringr::str_squish()
  }
  
  extract_point_estimate_num <- function(seg_chr, negate_savings_lgl = FALSE) {
    no_ci_chr <- seg_chr %>%
      stringr::str_remove_all("\\([^)]*\\)") %>%
      stringr::str_remove("^[^:]+:\\s*") %>%
      stringr::str_remove_all(scale_re_chr) %>%
      normalize_text_for_bounds()
    
    if (stringr::str_detect(stringr::str_to_lower(no_ci_chr), "^(nr|not\\s+reported)\\b")) {
      return(NA_real_)
    }
    
    no_horiz_chr <- stringr::str_remove(no_ci_chr, "(?i)^(?:at\\s+)?\\d+\\s*[- ]?(?:months?|years?)\\s+")
    
    m_chr <- stringr::str_match(
      no_horiz_chr,
      "(?i)([+-]?\\d[\\d,]*(?:\\.\\d+)?)(\\s*(?:billion|bn|million|mn|thousand)|[bmk])?\\b"
    )
    if (is.na(m_chr[1, 2])) return(NA_real_)
    
    raw_num <- suppressWarnings(as.numeric(stringr::str_remove_all(m_chr[1, 2], ",")))
    val_num <- raw_num * detect_multiplier_num(m_chr[1, 1])
    
    if (!is.na(val_num) && val_num > 0 &&
        stringr::str_detect(stringr::str_to_lower(no_horiz_chr), "\\b(lower|saving|savings|less|reduction)\\b")) {
      val_num <- -val_num
    }
    if (negate_savings_lgl && !is.na(val_num)) {
      val_num <- -abs(val_num)
    }
    val_num
  }
  
  normalize_horizon_chr <- function(x_chr) {
    if (is.na(x_chr) || !nzchar(stringr::str_squish(x_chr))) return(NA_character_)
    low_chr <- stringr::str_to_lower(x_chr)
    m_months <- suppressWarnings(as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?months?\\b")[, 2]))
    m_years  <- suppressWarnings(as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?years?\\b")[, 2]))
    
    dplyr::case_when(
      stringr::str_detect(low_chr, "\\blifetime\\b") ~ "Lifetime",
      !is.na(m_years) ~ paste0(m_years, "-year"),
      !is.na(m_months) & (m_months %% 12L == 0L) ~ paste0(m_months %/% 12L, "-year"),
      !is.na(m_months) ~ paste0(m_months, "-month"),
      TRUE ~ NA_character_
    )
  }
  
  clean_header_chr <- function(x_chr) {
    if (is.na(x_chr) || !nzchar(stringr::str_squish(x_chr))) return(NA_character_)
    stringr::str_squish(stringr::str_remove(x_chr, ":\\s*$"))
  }
  
  prioritize_cost_segments <- function(segs_chr) {
    if (length(segs_chr) <= 1L || cost_priority_chr == "any") return(segs_chr)
    low_segs <- stringr::str_to_lower(segs_chr)
    is_total <- stringr::str_detect(low_segs, "\\btotal\\b")
    is_hc    <- stringr::str_detect(low_segs, hc_util_re_chr)
    
    if (cost_priority_chr == "total_first") {
      if (any(is_total)) return(segs_chr[is_total])
      if (any(!is_hc))   return(segs_chr[!is_hc])
    } else if (cost_priority_chr == "healthcare_first") {
      if (any(is_hc))    return(segs_chr[is_hc])
      if (any(is_total)) return(segs_chr[is_total])
    }
    segs_chr
  }
  
  parse_segment_ci <- function(seg_chr, metric_role_chr, negate_savings_lgl = FALSE) {
    norm_seg_chr <- normalize_text_for_bounds(seg_chr)
    
    ci_clause_chr <- stringr::str_extract(norm_seg_chr, "95% CI:[^)]*")
    bound_tokens_chr <- if (!is.na(ci_clause_chr)) {
      stringr::str_extract_all(
        ci_clause_chr,
        "(?i)[+-]?\\d[\\d,]*(?:\\.\\d+)?(?:\\s*(?:billion|bn|million|mn|thousand)|[bmk])?\\b"
      )[[1L]]
    } else {
      character(0)
    }
    if (length(bound_tokens_chr) > 0L && bound_tokens_chr[1L] == "95") {
      bound_tokens_chr <- bound_tokens_chr[-1L]
    }
    
    lo_mult <- if (length(bound_tokens_chr) >= 1L) detect_multiplier_num(bound_tokens_chr[1L]) else 1
    hi_mult <- if (length(bound_tokens_chr) >= 2L) detect_multiplier_num(bound_tokens_chr[2L]) else lo_mult
    
    clean_chr <- stringr::str_replace_all(
      norm_seg_chr,
      "(?i)(?<=\\d)(?:\\s*(?:billion|bn|million|mn|thousand)|[bmk])\\b",
      ""
    )
    
    bounds_tb <- get_uncertainty_bounds_from_text(clean_chr)
    
    pt_mult <- detect_multiplier_num(seg_chr)
    if (lo_mult == 1 && pt_mult > 1 && !is.na(bounds_tb$CI_Lower) && abs(bounds_tb$CI_Lower) < 1e4) {
      lo_mult <- pt_mult
    }
    if (hi_mult == 1 && pt_mult > 1 && !is.na(bounds_tb$CI_Upper) && abs(bounds_tb$CI_Upper) < 1e4) {
      hi_mult <- pt_mult
    }
    
    lo_val <- ifelse(!is.na(bounds_tb$CI_Lower), bounds_tb$CI_Lower * lo_mult, NA_real_)
    hi_val <- ifelse(!is.na(bounds_tb$CI_Upper), bounds_tb$CI_Upper * hi_mult, NA_real_)
    lo_st  <- transform_to_normalize_metric_boundary(bounds_tb$CI_Lower_Status, metric_role_chr)
    hi_st  <- transform_to_normalize_metric_boundary(bounds_tb$CI_Upper_Status, metric_role_chr)
    
    if (negate_savings_lgl && !is.na(lo_val) && !is.na(hi_val)) {
      old_lo <- lo_val
      lo_val <- -hi_val
      hi_val <- -old_lo
    }
    
    tibble::tibble(
      CI_Lower = lo_val,
      CI_Upper = hi_val,
      CI_Lower_Status = lo_st,
      CI_Upper_Status = hi_st
    )
  }
  
  split_metric_subunits <- function(line_chr, is_cost_lgl, header_meas_chr = NA_character_) {
    segs_chr <- stringr::str_squish(unlist(stringr::str_split(line_chr, "\\s*;\\s*")))
    segs_chr <- segs_chr[segs_chr != "" & !stringr::str_detect(segs_chr, ce_clause_re_chr)]
    if (length(segs_chr) == 0L) {
      return(tibble::tibble(sub_text = character(), inherited_meas = character()))
    }
    
    if (is_cost_lgl) {
      segs_chr <- prioritize_cost_segments(segs_chr)
      return(tibble::tibble(sub_text = segs_chr, inherited_meas = NA_character_))
    }
    
    out_ls <- list()
    for (seg in segs_chr) {
      units_chr <- seg %>%
        stringr::str_split("(?i)(?<=\\))\\s+and\\s+|(?<=\\))\\.\\s+(?=\\d)") %>%
        unlist() %>%
        stringr::str_squish()
      units_chr <- units_chr[units_chr != "" & !stringr::str_detect(units_chr, ce_clause_re_chr)]
      
      running_meas_chr <- header_meas_chr
      for (u in units_chr) {
        u_meas_chr <- match_ontology_first(u, ontology_ls$outcome_measures_tb)
        if (!is.na(u_meas_chr)) running_meas_chr <- u_meas_chr
        out_ls[[length(out_ls) + 1L]] <- tibble::tibble(
          sub_text = u,
          inherited_meas = running_meas_chr
        )
      }
    }
    if (length(out_ls) == 0L) {
      return(tibble::tibble(sub_text = character(), inherited_meas = character()))
    }
    dplyr::bind_rows(out_ls)
  }
  
  # Replace extract_lines() inside get_cost_outcome_results_from_extended_tb()
  extract_lines <- function(raw_txt) {
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[lines_chr != ""]
    
    cur_persp_chr    <- NA_character_
    cur_horiz_chr    <- NA_character_
    cur_int_chr      <- NA_character_
    cur_comp_chr     <- NA_character_
    cur_analysis_chr <- "Base_Case"
    alias_map_chr    <- character(0)
    last_cost_tb     <- NULL
    last_out_tb      <- NULL
    rows_ls <- list()
    
    expand_alias_chr <- function(lbl_chr) {
      if (is.na(lbl_chr) || length(alias_map_chr) == 0L) return(lbl_chr)
      key_chr <- stringr::str_to_lower(lbl_chr)
      if (key_chr %in% names(alias_map_chr)) return(alias_map_chr[[key_chr]])
      lbl_chr
    }
    
    section_hdr_re <- "(?i)^(?:base[- ]?case|main|primary|secondary|sensitivity|probabilistic|deterministic|psa|dsa|subgroup|scenario|threshold|summary|overall|results?|economic|cost[- ]?effectiveness|cost[- ]?utility|model)\\b"
    
    for (ln in lines_chr) {
      low_ln <- stringr::str_to_lower(ln)
      
      is_metric_or_note_ln <- stringr::str_detect(
        low_ln,
        "^(incremental|icer|icur|cost|probability|ratio|wtp|roi|inmb|nmb|net|note|none|the authors)\\b"
      ) || stringr::str_detect(low_ln, "\\b(90%|95%|99%)\\s*(cr?i|ui|ci)\\b")
      
      # 0. Track Base-Case vs Sensitivity/Scenario section headers
      if (!is_metric_or_note_ln && stringr::str_length(ln) <= 80L) {
        if (stringr::str_detect(low_ln, "^(sensitivity|probabilistic|deterministic|psa|dsa|scenario|threshold)\\b")) {
          cur_analysis_chr <- "Sensitivity"
          next
        } else if (stringr::str_detect(low_ln, "^base[- ]?case\\b")) {
          cur_analysis_chr <- "Base_Case"
          next
        }
      }
      
      # 1. Perspective header
      no_parens_ln <- stringr::str_remove_all(ln, "\\([^)]*\\)")
      has_vs_tok   <- stringr::str_detect(stringr::str_to_lower(no_parens_ln), "\\s+(?:vs\\.?|versus)\\s+")
      persp_hit    <- match_ontology_first(ln, ontology_ls$perspectives_tb)
      
      is_persp_hdr <- !is_metric_or_note_ln &&
        !has_vs_tok &&
        stringr::str_length(ln) <= 95L &&
        !stringr::str_detect(ln, "\\d") &&
        !is.na(persp_hit)
      
      if (is_persp_hdr) {
        cur_persp_chr    <- persp_hit
        cur_int_chr      <- NA_character_
        cur_comp_chr     <- NA_character_
        cur_analysis_chr <- "Base_Case"
        next
      }
      
      # 2. Standalone horizon header
      is_horiz_hdr <- !is_metric_or_note_ln &&
        stringr::str_detect(low_ln, "\\b\\d+\\s*[- ]?(months?|years?)\\b.*\\b(follow[- ]?up|horizon|effect)\\b|^\\d+\\s*[- ]?(months?|years?)\\b|\\blifetime\\b") &&
        !is.na(normalize_horizon_chr(ln))
      
      if (is_horiz_hdr) {
        cur_horiz_chr <- normalize_horizon_chr(ln)
        if (stringr::str_detect(low_ln, "^\\d+\\s*[- ]?(months?|years?)\\s+follow[- ]?up\\b")) {
          cur_persp_chr <- NA_character_
          cur_int_chr   <- NA_character_
          cur_comp_chr  <- NA_character_
        }
        next
      }
      
      # 3. Comparison header ("A vs B")
      no_parens_ln <- stringr::str_remove_all(ln, "\\([^)]*\\)")
      is_vs_hdr <- !is_metric_or_note_ln &&
        stringr::str_length(ln) <= 140L &&
        stringr::str_detect(stringr::str_to_lower(no_parens_ln), "\\s+(?:vs\\.?|versus)\\s+")
      
      if (is_vs_hdr) {
        vs_parts <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus)\\s+", n = 2L)[[1L]]
        if (length(vs_parts) == 2L) {
          raw_int  <- clean_header_chr(vs_parts[1L])
          raw_comp <- clean_header_chr(vs_parts[2L])
          for (arm_lbl in c(raw_int, raw_comp)) {
            m_grp <- stringr::str_match(arm_lbl, "^(Group\\s*\\d+|Arm\\s*\\d+)\\s*\\(([^)]+)\\)$")
            if (!is.na(m_grp[1, 2])) alias_map_chr[[stringr::str_to_lower(m_grp[1, 2])]] <- arm_lbl
          }
          cur_int_chr  <- expand_alias_chr(raw_int)
          cur_comp_chr <- expand_alias_chr(raw_comp)
          next
        }
      }
      
      is_cost_ln <- stringr::str_detect(low_ln, cost_hdr_re_chr)
      is_out_ln  <- stringr::str_detect(low_ln, out_hdr_re_chr)
      
      # 4. Inline multi-metric line ("<Intervention>: +A$2,074, +0.06 QALYs, ICER ...")
      is_inline_multi <- !is_metric_or_note_ln && !is_cost_ln && !is_out_ln &&
        stringr::str_detect(ln, paste0("^[^:]+:\\s*[+-]?", curr_re_chr, "\\s*\\d")) &&
        stringr::str_detect(low_ln, "\\b(qalys?|dalys?|icer)\\b")
      
      if (is_inline_multi) {
        parts <- stringr::str_split(ln, ":\\s*", n = 2L)[[1L]]
        inline_int <- clean_header_chr(parts[1L])
        comma_segs <- stringr::str_squish(unlist(stringr::str_split(parts[2L], ",\\s+")))
        
        for (cs in comma_segs) {
          low_cs <- stringr::str_to_lower(cs)
          if (stringr::str_detect(low_cs, ce_clause_re_chr)) next
          
          if (stringr::str_detect(cs, paste0("^[+-]?", curr_re_chr, "\\s*\\d"))) {
            ci_tb <- parse_segment_ci(cs, "cost")
            rows_ls[[length(rows_ls) + 1L]] <- tibble::tibble(
              Ext_Analysis_Type = cur_analysis_chr,
              Ext_Perspective = cur_persp_chr,
              Ext_Time_Horizon = cur_horiz_chr,
              Ext_Intervention = inline_int,
              Ext_Comparator = cur_comp_chr,
              Ext_Outcome_Measure = NA_character_,
              Ext_Point_Estimate = extract_point_estimate_num(cs),
              Cost_Subtype = "total",
              Metric_Type = "Incremental_Cost",
              Ext_CI_Lower = ci_tb$CI_Lower,
              Ext_CI_Upper = ci_tb$CI_Upper,
              Ext_CI_Lower_Status = ci_tb$CI_Lower_Status,
              Ext_CI_Upper_Status = ci_tb$CI_Upper_Status,
              Ext_Metric_Text = ln
            )
          } else if (!is.na(match_ontology_first(cs, ontology_ls$outcome_measures_tb))) {
            ci_tb <- parse_segment_ci(cs, "outcome")
            rows_ls[[length(rows_ls) + 1L]] <- tibble::tibble(
              Ext_Analysis_Type = cur_analysis_chr,
              Ext_Perspective = cur_persp_chr,
              Ext_Time_Horizon = cur_horiz_chr,
              Ext_Intervention = inline_int,
              Ext_Comparator = cur_comp_chr,
              Ext_Outcome_Measure = match_ontology_first(cs, ontology_ls$outcome_measures_tb),
              Ext_Point_Estimate = extract_point_estimate_num(cs),
              Cost_Subtype = NA_character_,
              Metric_Type = "Incremental_Outcome",
              Ext_CI_Lower = ci_tb$CI_Lower,
              Ext_CI_Upper = ci_tb$CI_Upper,
              Ext_CI_Lower_Status = ci_tb$CI_Lower_Status,
              Ext_CI_Upper_Status = ci_tb$CI_Upper_Status,
              Ext_Metric_Text = ln
            )
          }
        }
        next
      }
      
      # 5. Standalone intervention/subgroup subheading (short non-sentence line without result numbers)
      is_standalone_subhdr <- !is_metric_or_note_ln && !is_cost_ln && !is_out_ln &&
        stringr::str_length(ln) <= 100L &&
        !stringr::str_detect(ln, "\\.$") &&
        !stringr::str_detect(ln, "^[\\(\\[\\d•*-]") &&
        !stringr::str_detect(ln, section_hdr_re) &&
        stringr::str_detect(ln, "[A-Za-z]{2,}")
      
      if (is_standalone_subhdr) {
        cur_int_chr <- clean_header_chr(ln)
        next
      }
      
      if (is_cost_ln || is_out_ln) {
        if (stringr::str_detect(low_ln, ":\\s*as\\s+above\\b")) {
          carry_tb <- if (is_cost_ln) last_cost_tb else last_out_tb
          if (!is.null(carry_tb) && nrow(carry_tb) > 0L) {
            rows_ls[[length(rows_ls) + 1L]] <- carry_tb %>%
              dplyr::mutate(
                Ext_Analysis_Type = cur_analysis_chr,
                Ext_Perspective = cur_persp_chr,
                Ext_Intervention = dplyr::coalesce(cur_int_chr, .data$Ext_Intervention),
                Ext_Comparator = dplyr::coalesce(cur_comp_chr, .data$Ext_Comparator)
              )
          }
          next
        }
        
        role_chr <- if (is_cost_ln) "cost" else "outcome"
        type_chr <- if (is_cost_ln) "Incremental_Cost" else "Incremental_Outcome"
        hdr_chr  <- stringr::str_extract(ln, "^[^:]+")
        hdr_meas <- if (is_out_ln) match_ontology_first(hdr_chr, ontology_ls$outcome_measures_tb) else NA_character_
        neg_sav  <- is_cost_ln && stringr::str_detect(low_ln, "^cost\\s+savings?\\b")
        
        cost_subtype_chr <- if (!is_cost_ln) {
          NA_character_
        } else if (stringr::str_detect(stringr::str_to_lower(hdr_chr), hc_util_re_chr)) {
          "healthcare_utilisation"
        } else if (stringr::str_detect(stringr::str_to_lower(hdr_chr), "\\btotal\\b")) {
          "total"
        } else {
          "unspecified"
        }
        
        sub_df <- split_metric_subunits(ln, is_cost_lgl = is_cost_ln, header_meas_chr = hdr_meas)
        if (nrow(sub_df) == 0L) next
        
        block_ls <- vector("list", nrow(sub_df))
        for (i in seq_len(nrow(sub_df))) {
          su <- sub_df$sub_text[i]
          ci_tb <- parse_segment_ci(su, metric_role_chr = role_chr, negate_savings_lgl = neg_sav)
          block_ls[[i]] <- tibble::tibble(
            Ext_Analysis_Type = cur_analysis_chr,
            Ext_Perspective = cur_persp_chr,
            Ext_Time_Horizon = dplyr::coalesce(normalize_horizon_chr(su), cur_horiz_chr),
            Ext_Intervention = cur_int_chr,
            Ext_Comparator = cur_comp_chr,
            Ext_Outcome_Measure = sub_df$inherited_meas[i],
            Ext_Point_Estimate = extract_point_estimate_num(su, negate_savings_lgl = neg_sav),
            Cost_Subtype = cost_subtype_chr,
            Metric_Type = type_chr,
            Ext_CI_Lower = ci_tb$CI_Lower,
            Ext_CI_Upper = ci_tb$CI_Upper,
            Ext_CI_Lower_Status = ci_tb$CI_Lower_Status,
            Ext_CI_Upper_Status = ci_tb$CI_Upper_Status,
            Ext_Metric_Text = su
          )
        }
        
        block_tb <- dplyr::bind_rows(block_ls)
        rows_ls[[length(rows_ls) + 1L]] <- block_tb
        if (is_cost_ln) last_cost_tb <- block_tb else last_out_tb <- block_tb
      }
    }
    
    if (length(rows_ls) == 0L) {
      return(tibble::tibble(
        Ext_Analysis_Type = character(), Ext_Perspective = character(),
        Ext_Time_Horizon = character(), Ext_Intervention = character(),
        Ext_Comparator = character(), Ext_Outcome_Measure = character(),
        Ext_Point_Estimate = numeric(), Cost_Subtype = character(),
        Metric_Type = character(), Ext_CI_Lower = numeric(),
        Ext_CI_Upper = numeric(), Ext_CI_Lower_Status = character(),
        Ext_CI_Upper_Status = character(), Ext_Metric_Text = character()
      ))
    }
    
    dplyr::bind_rows(rows_ls)
  }
  
  extended_tb %>%
    dplyr::transmute(
      Paper_id = as.character(!!id_sym),
      Raw_Results = as.character(!!res_sym)
    ) %>%
    dplyr::filter(!is.na(.data$Raw_Results) & stringr::str_squish(.data$Raw_Results) != "") %>%
    dplyr::mutate(Parsed_ls = purrr::map(.data$Raw_Results, extract_lines)) %>%
    dplyr::select(-"Raw_Results") %>%
    tidyr::unnest("Parsed_ls")
}
get_cost_value <- function(
    cost_text_chr
) {
  
  parsed_ls <-
    
    get_numeric_result(
      cost_text_chr
    )
  
  parsed_ls$value
  
}
get_detected_dimensions <- function(
    text_chr,
    result_dimension_patterns_ls
) {
  
  if (
    is.na(text_chr) ||
    text_chr == ""
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  text_chr <-
    
    stringr::str_to_lower(
      text_chr
    )
  
  detected_chr <- character()
  
  for (
    
    dimension_chr in
    names(
      result_dimension_patterns_ls
    )
    
  ) {
    
    matched_lgl <-
      
      purrr::some(
        
        result_dimension_patterns_ls[[dimension_chr]],
        
        function(
    pattern_chr
        ) {
          
          stringr::str_detect(
            
            text_chr,
            
            stringr::fixed(
              
              stringr::str_to_lower(
                pattern_chr
              )
              
            )
            
          )
          
        }
    
      )
    
    if (
      matched_lgl
    ) {
      
      detected_chr <-
        
        c(
          detected_chr,
          dimension_chr
        )
      
    }
    
  }
  
  detected_chr <-
    
    unique(
      detected_chr
    )
  
  if (
    length(
      detected_chr
    ) == 0
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  paste(
    detected_chr,
    collapse = "; "
  )
  
}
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
get_dimension_text <- function(
    
  statistic_text_chr,
  
  dimension_chr,
  
  detected_dimensions_chr,
  
  dimension_separator_patterns_chr = c(
    
    "\\s+and\\s+",
    
    "\\s*&\\s*",
    
    "\\s*;\\s*"
    
  ),
  
  result_dimension_patterns_ls,
  
  result_status_patterns_ls = NULL
  
) {
  
  if (
    
    is.na(statistic_text_chr) ||
    
    is.na(dimension_chr)
    
  ) {
    
    return(
      statistic_text_chr
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      statistic_text_chr
    )
  
  prefix_chr <-
    
    get_prefix_text(
      text_chr
    )
  
  is_multidimension_lgl <- FALSE
  
  if (
    
    !is.na(
      detected_dimensions_chr
    )
    
  ) {
    
    detected_dimensions_vec <-
      
      stringr::str_split(
        
        detected_dimensions_chr,
        
        "\\s*;\\s*"
        
      )[[1]]
    
    is_multidimension_lgl <-
      
      length(
        detected_dimensions_vec
      ) > 1
    
  }
  
  if (
    
    !is_multidimension_lgl
    
  ) {
    
    return(
      
      add_prefix_text(
        
        extracted_chr =
          text_chr,
        
        prefix_chr =
          prefix_chr
        
      )
      
    )
    
  }
  
  separator_regex_chr <-
    
    paste(
      dimension_separator_patterns_chr,
      collapse = "|"
    )
  
  clauses_chr <-
    
    stringr::str_split(
      text_chr,
      separator_regex_chr
    )[[1]]
  
  matching_clauses_chr <-
    
    clauses_chr[
      stringr::str_detect(
        
        stringr::str_to_lower(
          clauses_chr
        ),
        
        stringr::fixed(
          stringr::str_to_lower(
            dimension_chr
          )
        )
        
      )
    ]
  
  if (
    
    length(
      matching_clauses_chr
    ) == 0
    
  ) {
    
    return(
      text_chr
    )
    
  }
  
  hit_chr <-
    
    stringr::str_squish(
      matching_clauses_chr[[1]]
    )
  
  if (
    
    !is.null(
      result_status_patterns_ls
    )
    
  ) {
    
    status_patterns_chr <-
      
      unique(
        
        unlist(
          result_status_patterns_ls,
          use.names = FALSE
        )
        
      )
    
    status_regex_chr <-
      
      paste(
        status_patterns_chr,
        collapse = "|"
      )
    
    text_contains_status_lgl <-
      
      stringr::str_detect(
        
        text_chr,
        
        stringr::regex(
          status_regex_chr,
          ignore_case = TRUE
        )
        
      )
    
    hit_contains_status_lgl <-
      
      stringr::str_detect(
        
        hit_chr,
        
        stringr::regex(
          status_regex_chr,
          ignore_case = TRUE
        )
        
      )
    
    if (
      
      text_contains_status_lgl &&
      
      !hit_contains_status_lgl
      
    ) {
      
      status_text_chr <-
        
        stringr::str_extract(
          
          text_chr,
          
          stringr::regex(
            
            paste0(
              "(",
              status_regex_chr,
              ").*$"
            ),
            
            ignore_case = TRUE
            
          )
          
        )
      
      if (
        
        !is.na(
          status_text_chr
        )
        
      ) {
        
        hit_chr <-
          
          paste(
            hit_chr,
            status_text_chr
          ) %>%
          
          stringr::str_squish()
        
      }
      
    }
    
  }
  
  add_prefix_text(
    
    extracted_chr =
      hit_chr,
    
    prefix_chr =
      prefix_chr
    
  )
  
}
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
get_intervention_category_components <- function(
    intervention_category_chr
) {
  
  if (is.na(intervention_category_chr)) {
    
    return(
      list(
        
        Intervention_Category =
          NA_character_,
        
        Intervention_Subcategory =
          NA_character_
        
      )
    )
    
  }
  
  category_chr <-
    
    intervention_category_chr %>%
    
    stringr::str_extract(
      "^[^(]+"
    ) %>%
    
    stringr::str_squish()
  
  subcategory_chr <-
    
    intervention_category_chr %>%
    
    stringr::str_extract(
      "(?<=\\().*(?=\\))"
    ) %>%
    
    stringr::str_squish()
  
  list(
    
    Intervention_Category =
      dplyr::na_if(
        category_chr,
        ""
      ),
    
    Intervention_Subcategory =
      dplyr::na_if(
        subcategory_chr,
        ""
      )
    
  )
  
}
get_intervention_label <- function(intervention_text_chr) {
  
  label_chr <-
    
    intervention_text_chr %>%
    
    stringr::str_remove("^[^:]+:\\s*") %>%
    
    stringr::str_extract("^[^;]+")
  
  stringr::str_squish(label_chr)
  
}


get_metric_uncertainty_bounds <- function(
    text_chr,
    metric_pattern_chr,
    metric_role_chr = c("cost", "outcome"),
    require_metric_match_lgl = TRUE
) {
  metric_role_chr <- match.arg(metric_role_chr)
  
  empty_tb <- tibble::tibble(
    CI_Lower = NA_real_,
    CI_Upper = NA_real_,
    CI_Lower_Status = NA_character_,
    CI_Upper_Status = NA_character_
  )
  
  if (is.null(text_chr) || length(text_chr) == 0L || is.na(text_chr[1L])) {
    return(empty_tb)
  }
  
  txt_1 <- stringr::str_squish(as.character(text_chr[1L]))
  if (txt_1 == "") {
    return(empty_tb)
  }
  
  clauses_chr <- unlist(stringr::str_split(txt_1, "\\s*[;\\r\\n]+\\s*|(?<=[.!?])\\s+"))
  clauses_chr <- stringr::str_squish(clauses_chr[stringr::str_squish(clauses_chr) != ""])
  
  # Exclude ICER/CE clauses so CE dominance intervals never leak into cost or outcome bounds
  is_ce_clause_lgl <- stringr::str_detect(
    stringr::str_to_lower(clauses_chr),
    "\\b(icer|cost[- ]effectiveness)\\b|(?:per|/)\\s*(qalys?|dalys?|points?|cases?|relapses?|remissions?|life[- ]?years?)\\b"
  )
  non_ce_clauses_chr <- clauses_chr[!is_ce_clause_lgl]
  
  matched_clauses_chr <- non_ce_clauses_chr[
    stringr::str_detect(stringr::str_to_lower(non_ce_clauses_chr), metric_pattern_chr)
  ]
  
  if (length(matched_clauses_chr) == 0L) {
    if (require_metric_match_lgl) {
      return(empty_tb)
    }
    matched_clauses_chr <- non_ce_clauses_chr
  }
  
  if (length(matched_clauses_chr) == 0L) {
    return(empty_tb)
  }
  
  has_interval_lgl <- stringr::str_detect(
    stringr::str_to_lower(matched_clauses_chr),
    "\\([^)]*\\)|\\b(90%|95%|99%)?\\s*(cr?i|ui|uncertainty interval|confidence interval)\\b"
  )
  
  target_txt_chr <- if (any(has_interval_lgl)) {
    matched_clauses_chr[has_interval_lgl][1L]
  } else {
    matched_clauses_chr[1L]
  }
  
  bounds_tb <- get_uncertainty_bounds_from_text(target_txt_chr)
  
  bounds_tb %>%
    dplyr::mutate(
      CI_Lower_Status = transform_to_normalize_metric_boundary(.data$CI_Lower_Status, metric_role_chr),
      CI_Upper_Status = transform_to_normalize_metric_boundary(.data$CI_Upper_Status, metric_role_chr)
    )
}


get_multidimension_outcome_text <- function(
    
  outcome_text_chr,
  
  outcome_dimension_chr,
  
  multidimension_outcome_patterns_ls
  
) {
  
  if (
    is.na(outcome_dimension_chr)
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  target_anchor_chr <-
    multidimension_outcome_patterns_ls[[outcome_dimension_chr]]
  
  if (
    is.null(
      target_anchor_chr
    )
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  text_lower_chr <-
    
    stringr::str_to_lower(
      outcome_text_chr
    )
  
  anchor_tb <-
    
    purrr::imap_dfr(
      
      multidimension_outcome_patterns_ls,
      
      function(
    pattern_chr,
    dimension_chr
      ) {
        
        loc_int <-
          
          stringr::str_locate(
            text_lower_chr,
            pattern_chr
          )[1]
        
        if (
          is.na(loc_int)
        ) {
          
          return(NULL)
          
        }
        
        tibble::tibble(
          
          Dimension =
            dimension_chr,
          
          Anchor_Start =
            loc_int
          
        )
        
      }
    
    )
  
  if (
    nrow(anchor_tb) == 0 ||
    !"Anchor_Start" %in%
    names(anchor_tb)
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  anchor_tb <-
    
    anchor_tb %>%
    
    dplyr::arrange(
      Anchor_Start
    )
  
  target_row_int <-
    
    which(
      anchor_tb$Dimension ==
        outcome_dimension_chr
    )
  
  if (
    length(
      target_row_int
    ) == 0
  ) {
    
    return(
      outcome_text_chr
    )
    
  }
  
  target_anchor_start_int <-
    
    anchor_tb$Anchor_Start[
      target_row_int
    ]
  
  next_anchor_start_int <-
    
    if (
      target_row_int <
      nrow(anchor_tb)
    ) {
      
      anchor_tb$Anchor_Start[
        target_row_int + 1
      ] - 1
      
    } else {
      
      nchar(
        outcome_text_chr
      )
      
    }
  
  ## NEW LOGIC
  
  anchor_prefix_chr <-
    
    substr(
      
      outcome_text_chr,
      
      max(
        1,
        target_anchor_start_int - 40
      ),
      
      target_anchor_start_int
      
    )
  
  starts_new_clause_lgl <-
    
    stringr::str_detect(
      
      anchor_prefix_chr,
      
      ";\\s*[A-Za-z ]*$"
      
    )
  
  if (
    starts_new_clause_lgl
  ) {
    
    start_int <-
      
      target_anchor_start_int
    
  } else {
    
    prefix_chr <-
      
      substr(
        outcome_text_chr,
        1,
        target_anchor_start_int
      )
    
    number_locs_tb <-
      
      stringr::str_locate_all(
        
        prefix_chr,
        
        "[-−+]?[0-9,.]+"
        
      )[[1]]
    
    start_int <-
      
      if (
        nrow(
          number_locs_tb
        ) > 0
      ) {
        
        number_locs_tb[
          nrow(number_locs_tb),
          "start"
        ]
        
      } else {
        
        target_anchor_start_int
        
      }
    
  }
  
  extracted_chr <-
    
    substr(
      
      outcome_text_chr,
      
      start_int,
      
      next_anchor_start_int
      
    )
  
  stringr::str_squish(
    extracted_chr
  )
  
}

get_normalized_horizon <- function(
    value_chr,
    horizon_patterns_ls) {
  
  if (
    is.na(value_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  value_std_chr <-
    
    stringr::str_to_lower(
      stringr::str_squish(
        value_chr
      )
    )
  
  for (
    canonical_chr in names(
      horizon_patterns_ls
    )
  ) {
    
    variants_chr <-
      
      stringr::str_to_lower(
        
        stringr::str_squish(
          
          horizon_patterns_ls[[canonical_chr]]
          
        )
        
      )
    
    if (
      value_std_chr %in%
      variants_chr
    ) {
      
      return(
        canonical_chr
      )
      
    }
    
  }
  
  value_chr
  
}
get_numeric_result <- function(
    text_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      list(
        
        status =
          NA_character_,
        
        value =
          NA_real_,
        
        scale =
          NA_character_
        
      )
      
    )
    
  }
  
  text_chr <-
    
    text_chr %>%
    
    stringr::str_replace_all(
      stringr::fixed("−"),
      "-"
    ) %>%
    
    stringr::str_replace_all(
      stringr::fixed("–"),
      "-"
    ) %>%
    
    stringr::str_replace_all(
      stringr::fixed("—"),
      "-"
    ) %>%
    
    stringr::str_squish()
  
  text_lower_chr <-
    
    stringr::str_to_lower(
      text_chr
    )
  
  if (
    
    stringr::str_detect(
      text_lower_chr,
      "\\bdominated\\b"
    )
    
  ) {
    
    return(
      
      list(
        
        status =
          "Dominated",
        
        value =
          NA_real_,
        
        scale =
          NA_character_
        
      )
      
    )
    
  }
  
  if (
    
    stringr::str_detect(
      text_lower_chr,
      "\\bdominant\\b"
    )
    
  ) {
    
    return(
      
      list(
        
        status =
          "Dominant",
        
        value =
          NA_real_,
        
        scale =
          NA_character_
        
      )
      
    )
    
  }
  
  scale_chr <-
    
    dplyr::case_when(
      
      stringr::str_detect(
        text_lower_chr,
        "\\bbillion\\b|\\b[0-9.]+\\s*b\\b|\\$[0-9.]+b\\b"
      ) ~
        
        "billion",
      
      stringr::str_detect(
        text_lower_chr,
        "\\bmillion\\b|\\b[0-9.]+\\s*m\\b|\\$[0-9.]+m\\b"
      ) ~
        
        "million",
      
      TRUE ~
        
        NA_character_
      
    )
  
  currency_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      "[+-]?(?:AUD\\$|A\\$|USD\\$|\\$)\\s*[0-9,]+(?:\\.[0-9]+)?"
      
    )
  
  if (
    !is.na(currency_chr)
  ) {
    
    value_chr <-
      
      currency_chr %>%
      
      stringr::str_remove_all(
        "AUD\\$|A\\$|USD\\$|\\$"
      ) %>%
      
      stringr::str_remove_all(
        ","
      )
    
    return(
      
      list(
        
        status =
          "Numeric",
        
        value =
          
          suppressWarnings(
            as.numeric(
              value_chr
            )
          ),
        
        scale =
          scale_chr
        
      )
      
    )
    
  }
  
  number_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      "[+-]?[0-9,]+(?:\\.[0-9]+)?"
      
    )
  
  if (
    !is.na(number_chr)
  ) {
    
    number_chr <-
      
      number_chr %>%
      
      stringr::str_remove_all(
        ","
      )
    
    return(
      
      list(
        
        status =
          "Numeric",
        
        value =
          
          suppressWarnings(
            as.numeric(
              number_chr
            )
          ),
        
        scale =
          scale_chr
        
      )
      
    )
    
  }
  
  list(
    
    status =
      "Unknown",
    
    value =
      NA_real_,
    
    scale =
      scale_chr
    
  )
  
}
get_outcome_blocks <- function(
    text_chr,
    outcome_patterns_ls,
    outcome_terminator_patterns_chr,
    keep_unmatched_rows_lgl = TRUE
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Outcome_Type =
          NA_character_,
        
        Outcome_Text =
          NA_character_
        
      )
      
    )
    
  }
  
  matches_tb <-
    
    purrr::imap_dfr(
      
      outcome_patterns_ls,
      
      function(
    patterns_chr,
    outcome_type_chr
      ) {
        
        purrr::map_dfr(
          
          patterns_chr,
          
          function(pattern_chr) {
            
            locs_mtx <-
              
              stringr::str_locate_all(
                
                stringr::str_to_lower(
                  text_chr
                ),
                
                stringr::fixed(
                  stringr::str_to_lower(
                    pattern_chr
                  )
                )
                
              )[[1]]
            
            if (
              nrow(
                locs_mtx
              ) == 0
            ) {
              
              return(
                tibble::tibble()
              )
              
            }
            
            tibble::tibble(
              
              Outcome_Type =
                outcome_type_chr,
              
              start_int =
                locs_mtx[, 1],
              
              end_int =
                locs_mtx[, 2]
              
            )
            
          }
          
        )
        
      }
    
    )
  
  if (
    nrow(matches_tb) == 0
  ) {
    
    if (
      keep_unmatched_rows_lgl
    ) {
      
      return(
        
        tibble::tibble(
          
          Outcome_Type =
            NA_character_,
          
          Outcome_Text =
            
            stringr::str_squish(
              text_chr
            )
          
        )
        
      )
      
    }
    
    return(
      tibble::tibble()
    )
    
  }
  
  matches_tb <-
    
    matches_tb %>%
    
    dplyr::mutate(
      
      match_width =
        
        end_int -
        start_int
      
    ) %>%
    
    dplyr::group_by(
      start_int
    ) %>%
    
    dplyr::slice_max(
      
      match_width,
      
      n = 1,
      
      with_ties = FALSE
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::arrange(
      start_int
    )
  
  #### TEMP
  # matches_tb %>%
  #   print(n = Inf)
  ##### TEMP
  
  matched_label_chr <-
    
    substr(
      
      text_chr,
      
      matches_tb$start_int[1],
      
      matches_tb$end_int[1]
      
    )
  
  outcome_text_chr <-
    
    paste(
      
      matched_label_chr,
      
      substr(
        
        text_chr,
        
        matches_tb$end_int[1] + 1,
        
        nchar(text_chr)
        
      )
      
    )
  
  tibble::tibble(
    
    Outcome_Type =
      
      matches_tb$
      Outcome_Type[1],
    
    Outcome_Text =
      
      get_clean_outcome_text(
        
        outcome_text_chr,
        
        outcome_terminator_patterns_chr =
          outcome_terminator_patterns_chr
        
      )
    
  )
  
}
get_outcome_details <- function(
    outcome_text_chr,
    outcome_dimension_chr,
    outcome_value_patterns_ls
) {
  
  tibble::tibble(
    
    Outcome_Value =
      
      get_outcome_value(
        
        outcome_text_chr,
        
        outcome_dimension_chr,
        
        outcome_value_patterns_ls = outcome_value_patterns_ls
        
      )
    
  )
  
}

get_outcome_value <- function(
    outcome_text_chr,
    outcome_dimension_chr,
    outcome_value_patterns_ls
) {
  
  if (
    is.na(outcome_dimension_chr)
  ) {
    
    return(
      NA_real_
    )
    
  }
  
  # dimension_patterns_ls <- list(
  #   
  #   QALY =
  #     "[-−+]?[0-9,.]+\\s+QALYs?",
  #   
  #   DALY =
  #     "[-−+]?[0-9,.]+\\s+DALYs?",
  #   
  #   PSP =
  #     "[-−+]?[0-9,.]+\\s+PSP",
  #   
  #   RELAPSE =
  #     "[-−+]?[0-9,.]+\\s+relapse",
  #   
  #   K10 =
  #     "[-−+]?[0-9,.]+\\s+at\\s+[0-9]+\\s+months|[-−+]?[0-9,.]+\\s+point"
  #   
  # )
  
  pattern_chr <-
    
    outcome_value_patterns_ls[[outcome_dimension_chr]]
  
  if (
    is.null(
      pattern_chr
    )
  ) {
    
    return(
      NA_real_
    )
    
  }
  
  matched_chr <-
    
    stringr::str_extract(
      
      outcome_text_chr,
      
      stringr::regex(
        pattern_chr,
        ignore_case = TRUE
      )
      
    )
  
  if (
    !is.na(
      matched_chr
    )
  ) {
    
    parsed_ls <-
      
      get_numeric_result(
        matched_chr
      )
    
    return(
      parsed_ls$value
    )
    
  }
  # Fallback:
  # Dimension already known from heading,
  # outcome text contains only the value.
  
  parsed_ls <-
    
    get_numeric_result(
      outcome_text_chr
    )
  
  parsed_ls$value
  
}

get_without_horizon_prefix <- function(
    text_chr,
    horizon_chr
) {
  
  sub(
    
    paste0(
      "^",
      horizon_chr,
      "\\s*:\\s*"
    ),
    
    "",
    
    text_chr,
    
    ignore.case = TRUE
    
  )
  
}
get_without_horizon_suffix <- function(
    text_chr,
    horizon_chr
) {
  
    sub(
      
      paste0(
        "\\s*\\(",
        horizon_chr,
        "\\)"
      ),
      
      "",
      
      text_chr,
      
      ignore.case = TRUE
      
    )
  
}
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
get_perspective_blocks <- function(
    text_chr,
    perspective_patterns_ls) {
  
  perspective_patterns_ls <-
    
    update_to_normalized_list(
      perspective_patterns_ls
    )
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        .Perspective =
          NA_character_,
        
        .Text =
          text_chr
        
      )
      
    )
    
  }
  
  positions_tb <-
    
    purrr::imap_dfr(
      
      perspective_patterns_ls,
      
      function(
    patterns_chr,
    perspective_chr
      ) {
        
        purrr::map_dfr(
          
          patterns_chr,
          
          function(
    pattern_chr
          ) {
            
            loc_mat <-
              
              stringr::str_locate(
                
                text_chr,
                
                stringr::fixed(
                  
                  pattern_chr,
                  
                  ignore_case = TRUE
                  
                )
                
              )
            
            if (
              is.na(
                loc_mat[1, 1]
              )
            ) {
              
              return(
                tibble::tibble()
              )
              
            }
            
            tibble::tibble(
              
              .Perspective =
                perspective_chr,
              
              .Pattern =
                pattern_chr,
              
              Start =
                loc_mat[1, 1],
              
              End =
                loc_mat[1, 2]
              
            )
            
          }
    
        )
        
      }
    
    )
  
  if (
    nrow(
      positions_tb
    ) == 0
  ) {
    
    return(
      
      tibble::tibble(
        
        .Perspective =
          NA_character_,
        
        .Text =
          text_chr
        
      )
      
    )
    
  }
  
  positions_tb <-
    
    positions_tb %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      Is_Nested =
        
        any(
          
          Start >= positions_tb$Start &
            End <= positions_tb$End &
            
            (
              Start != positions_tb$Start |
                End != positions_tb$End
            )
          
        )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::filter(
      !Is_Nested
    ) %>%
    
    dplyr::arrange(
      Start
    )
  
  # NEW: capture shared preamble
  
  shared_preamble_chr <-
    
    if (
      positions_tb$Start[1] > 1
    ) {
      
      stringr::str_squish(
        
        stringr::str_sub(
          
          text_chr,
          
          1,
          
          positions_tb$Start[1] - 1
          
        )
        
      )
      
    } else {
      
      ""
      
    }
  
  positions_tb <-
    
    positions_tb %>%
    
    dplyr::mutate(
      
      Block_End =
        
        dplyr::lead(
          Start
        ) - 1
      
    )
  
  positions_tb$Block_End[
    nrow(
      positions_tb
    )
  ] <-
    
    nchar(
      text_chr
    )
  
  purrr::pmap_dfr(
    
    positions_tb,
    
    function(
    
      .Perspective,
      .Pattern,
      Start,
      End,
      Is_Nested,
      Block_End
      
    ) {
      
      block_chr <-
        
        stringr::str_sub(
          
          text_chr,
          
          Start,
          
          Block_End
          
        )
      
      block_chr <-
        
        stringr::str_remove(
          
          block_chr,
          
          stringr::fixed(
            
            .Pattern,
            
            ignore_case = TRUE
            
          )
          
        )
      
      block_chr <-
        
        stringr::str_remove(
          
          block_chr,
          
          "\\([0-9]+\\)\\s*$"
          
        )
      
      # NEW: prepend shared preamble
      
      if (
        nchar(
          shared_preamble_chr
        ) > 0
      ) {
        
        block_chr <-
          
          paste(
            
            shared_preamble_chr,
            
            block_chr,
            
            sep = " "
            
          )
        
      }
      
      tibble::tibble(
        
        .Perspective =
          .Perspective,
        
        .Text =
          
          stringr::str_squish(
            block_chr
          )
        
      )
      
    }
    
  )
  
}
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
get_point_estimate <- function(
    text_chr) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      text_chr
    )
  
  text_chr <-
    
    stringr::str_remove(
      
      text_chr,
      
      stringr::regex(
        "\\s*\\(95\\s*%?\\s*(CI|UI).*",
        ignore_case = TRUE
      )
      
    )
  
  text_chr <-
    
    stringr::str_remove(
      
      text_chr,
      
      stringr::regex(
        "\\s*\\(dominant.*",
        ignore_case = TRUE
      )
      
    )
  
  text_chr <-
    
    stringr::str_remove(
      
      text_chr,
      
      stringr::regex(
        "\\s*\\(dominated.*",
        ignore_case = TRUE
      )
      
    )
  
  stringr::str_squish(
    text_chr
  )
  
}
get_prefix_text <- function(
    text_chr
) {
  
  prefix_chr <-
    
    stringr::str_extract(
      
      text_chr,
      
      "^[^:]+:"
      
    )
  
  if (
    is.na(
      prefix_chr
    )
  ) {
    
    return(
      NA_character_
    )
    
  }
  
  stringr::str_squish(
    prefix_chr
  )
  
}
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
get_result_intervention_label <- function(
    result_text_chr
) {
  
  if (is.na(result_text_chr))
    return(NA_character_)
  
  label_chr <-
    
    stringr::str_extract(
      result_text_chr,
      "^[^:]+"
    )
  
  label_chr <-
    
    stringr::str_squish(
      label_chr
    )
  
  dplyr::na_if(
    label_chr,
    ""
  )
  
}
get_result_status <- function(
    text_chr,
    result_status_patterns_ls,
    numeric_patterns_chr
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      "Unknown"
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      text_chr
    )
  
  text_lower_chr <-
    
    stringr::str_to_lower(
      text_chr
    )
  
  for (
    status_chr in names(
      result_status_patterns_ls
    )
  ) {
    
    patterns_chr <-
      
      result_status_patterns_ls[[status_chr]]
    
    pattern_regex_chr <-
      
      paste(
        patterns_chr,
        collapse = "|"
      )
    
    if (
      
      stringr::str_detect(
        
        text_lower_chr,
        
        stringr::regex(
          pattern_regex_chr,
          ignore_case = TRUE
        )
        
      )
      
    ) {
      
      return(
        status_chr
      )
      
    }
    
  }
  
  for (
    pattern_chr in
    numeric_patterns_chr
  ) {
    
    if (
      
      stringr::str_detect(
        text_chr,
        pattern_chr
      )
      
    ) {
      
      return(
        "Numeric"
      )
      
    }
    
  }
  
  "Unknown"
  
}
get_statistic_blocks <- function(
    text_chr,
    statistic_patterns_ls,
    keep_unmatched_rows_lgl = TRUE
) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Statistic_Type =
          NA_character_,
        
        Statistic_Context =
          NA_character_,
        
        Statistic_Text =
          NA_character_
        
      )
      
    )
    
  }
  
  matches_tb <- purrr::imap_dfr(
    
    statistic_patterns_ls,
    
    function(
    patterns_chr,
    statistic_chr
    ) {
      
      purrr::map_dfr(
        
        patterns_chr,
        
        function(pattern_chr) {
          
          locs_mtx <-
            
            stringr::str_locate_all(
              
              string =
                stringr::str_to_lower(
                  text_chr
                ),
              
              pattern =
                stringr::fixed(
                  stringr::str_to_lower(
                    pattern_chr
                  )
                )
              
            )[[1]]
          
          if (
            nrow(
              locs_mtx
            ) == 0
          ) {
            
            return(
              tibble::tibble()
            )
            
          }
          
          tibble::tibble(
            
            Statistic_Type =
              statistic_chr,
            
            pattern_chr =
              pattern_chr,
            
            start_int =
              locs_mtx[, 1],
            
            end_int =
              locs_mtx[, 2]
            
          )
          
        }
        
      )
      
    }
    
  )
  
  if (
    nrow(matches_tb) == 0
  ) {
    
    if (
      keep_unmatched_rows_lgl
    ) {
      
      return(
        
        tibble::tibble(
          
          Statistic_Type =
            NA_character_,
          
          Statistic_Context =
            NA_character_,
          
          Statistic_Text =
            stringr::str_squish(
              text_chr
            )
          
        )
        
      )
      
    }
    
    return(
      tibble::tibble()
    )
    
  }
  
  matches_tb <-
    
    matches_tb %>%
    
    dplyr::mutate(
      
      match_width =
        end_int - start_int
      
    ) %>%
    
    dplyr::group_by(
      start_int
    ) %>%
    
    dplyr::slice_max(
      
      match_width,
      
      n = 1,
      
      with_ties = FALSE
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::arrange(
      start_int
    )
  
  out_ls <- vector(
    "list",
    nrow(matches_tb)
  )
  
  for (
    i in seq_len(
      nrow(matches_tb)
    )
  ) {
    
    start_pos <-
      
      matches_tb$end_int[i] + 1
    
    end_pos <-
      
      if (
        i < nrow(matches_tb)
      ) {
        
        matches_tb$start_int[
          i + 1
        ] - 1
        
      } else {
        
        nchar(
          text_chr
        )
        
      }
    
    out_ls[[i]] <-
      
      tibble::tibble(
        
        Statistic_Type =
          matches_tb$Statistic_Type[i],
        
        Statistic_Context =
          stringr::str_squish(
            
            substr(
              text_chr,
              matches_tb$start_int[i],
              matches_tb$end_int[i]
            )
            
          ),
        
        Statistic_Text =
          stringr::str_squish(
            substr(
              text_chr,
              start_pos,
              end_pos
            )
          )
        
      )
    
  }
  
  dplyr::bind_rows(
    out_ls
  )
  
}
get_study_perspective_blocks <- function(
    perspective_chr,
    perspective_normalization_ls
) {
  
  if (
    length(perspective_chr) == 0 ||
    is.null(perspective_chr) ||
    all(is.na(perspective_chr))
  ) {
    
    return(
      
      tibble::tibble(
        
        Expanded_Perspective =
          NA_character_
        
      )
      
    )
    
  }
  
  perspective_chr <-
    
    as.character(
      perspective_chr
    )
  
  expanded_chr <-
    
    perspective_chr %>%
    
    stringr::str_split(
      "\\r\\n|\\n|;"
    ) %>%
    
    purrr::pluck(1) %>%
    
    stringr::str_trim()
  
  expanded_chr <-
    
    expanded_chr[
      expanded_chr != ""
    ]
  
  if (
    length(expanded_chr) == 0
  ) {
    
    return(
      
      tibble::tibble(
        
        Expanded_Perspective =
          NA_character_
        
      )
      
    )
    
  }
  
  expanded_chr <-
    
    purrr::map_chr(
      
      expanded_chr,
      
      function(
    x
      ) {
        
        matched_perspective_chr <-
          
          names(
            
            purrr::keep(
              
              perspective_normalization_ls,
              
              ~ any(
                
                stringr::str_to_lower(
                  x
                ) ==
                  
                  stringr::str_to_lower(
                    .x
                  )
                
              )
              
            )
            
          )
        
        if (
          length(
            matched_perspective_chr
          ) > 0
        ) {
          
          matched_perspective_chr[1]
          
        } else {
          
          x
          
        }
        
      }
    
    )
  
  tibble::tibble(
    
    Expanded_Perspective =
      
      unique(
        expanded_chr
      )
    
  )
  
}
get_temporal_results <- function(
    text_chr,
    horizon_patterns_ls) {
  
  if (
    is.na(text_chr)
  ) {
    
    return(
      
      tibble::tibble(
        
        Time_Horizon =
          NA_character_,
        
        Temporal_Result_Text =
          NA_character_
        
      )
      
    )
    
  }
  
  text_chr <-
    
    stringr::str_squish(
      text_chr
    )
  
  # =========================================================
  # GRAMMAR A
  # estimate followed by horizon
  # $45,005 (1-year); $2,711 (31-year)
  # =========================================================
  
  estimate_before_hits <-
    
    stringr::str_match_all(
      
      text_chr,
      
      "\\$[^;]+?\\(([^\\)]+)\\)"
      
    )[[1]]
  
  all_horizon_patterns_chr <-
    
    unique(
      
      unlist(
        
        horizon_patterns_ls,
        
        use.names = FALSE
        
      )
      
    )
  
  if (
    nrow(
      estimate_before_hits
    ) > 0
  ) {
    
    keep_idx_lgl <-
      
      purrr::map_lgl(
        
        estimate_before_hits[, 2],
        
        function(label_chr) {
          
          any(
            
            stringr::str_detect(
              
              stringr::str_to_lower(
                label_chr
              ),
              
              stringr::regex(
                
                paste(
                  all_horizon_patterns_chr,
                  collapse = "|"
                ),
                
                ignore_case = TRUE
                
              )
              
            )
            
          )
          
        }
        
      )
    
    estimate_before_hits <-
      
      estimate_before_hits[
        keep_idx_lgl,
        ,
        drop = FALSE
      ]
    
  }
  
  if (
    nrow(
      estimate_before_hits
    ) > 1
  ) {
    
    out_ls <-
      
      purrr::map(
        
        seq_len(
          nrow(
            estimate_before_hits
          )
        ),
        
        function(i) {
          
          estimate_chr <-
            
            stringr::str_trim(
              
              estimate_before_hits[
                i,
                1
              ]
              
            )
          
          horizon_chr <-
            
            stringr::str_trim(
              
              estimate_before_hits[
                i,
                2
              ]
              
            )
          
          estimate_chr <-
            
            get_without_horizon_suffix(estimate_chr,
                                       horizon_chr = horizon_chr)
          
          tibble::tibble(
            
            Time_Horizon =
              horizon_chr,
            
            Temporal_Result_Text =
              get_clean_temporal_segment(estimate_chr)
            
          )
          
        }
        
      )
    
    return(
      
      dplyr::bind_rows(
        out_ls
      )
      
    )
    
  }
  
  # =========================================================
  # GRAMMAR B
  # horizon followed by estimate
  # 6mth: $1,272 ... 1yr: $2,788 ...
  # =========================================================
  
  all_patterns_chr <-
    
    unique(
      
      unlist(
        
        horizon_patterns_ls,
        
        use.names = FALSE
        
      )
      
    )
  
  horizon_regex_chr <-
    
    paste(
      
      stringr::str_replace_all(
        all_patterns_chr,
        "([\\-])",
        "\\\\\\1"
      ),
      
      collapse = "|"
      
    )
  
  matches_mat <-
    
    stringr::str_locate_all(
      
      stringr::str_to_lower(
        text_chr
      ),
      
      stringr::regex(
        horizon_regex_chr,
        ignore_case = TRUE
      )
      
    )[[1]]
  
  if (
    nrow(
      matches_mat
    ) <= 1
  ) {
    
    return(
      
      tibble::tibble(
        
        Time_Horizon =
          NA_character_,
        
        Temporal_Result_Text =
          get_clean_temporal_segment(text_chr)
        
      )
      
    )
    
  }
  
  out_ls <- vector(
    "list",
    nrow(matches_mat)
  )
  
  for (
    i in seq_len(
      nrow(matches_mat)
    )
  ) {
    
    start_pos <-
      
      matches_mat[
        i,
        "start"
      ]
    
    end_pos <-
      
      if (
        i <
        nrow(matches_mat)
      ) {
        
        matches_mat[
          i + 1,
          "start"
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
    
    horizon_chr <-
      
      stringr::str_extract(
        
        segment_chr,
        
        stringr::regex(
          horizon_regex_chr,
          ignore_case = TRUE
        )
        
      )
    
    segment_chr <-
      
      get_without_horizon_prefix(
        segment_chr,
        horizon_chr
      )
    
    out_ls[[i]] <-
      
      tibble::tibble(
        
        Time_Horizon =
          horizon_chr,
        
        Temporal_Result_Text =
          
          get_clean_temporal_segment(
            segment_chr
          )
        
      )
    
  }
  
  dplyr::bind_rows(
    out_ls
  )
  
}
get_uncertainty_bounds_from_text <- function(text_chr) {
  empty_res <- tibble::tibble(
    CI_Lower = NA_real_,
    CI_Upper = NA_real_,
    CI_Lower_Status = NA_character_,
    CI_Upper_Status = NA_character_
  )
  
  if (is.null(text_chr) || length(text_chr) == 0L || is.na(text_chr[1L])) {
    return(empty_res)
  }
  
  txt_1 <- stringr::str_squish(as.character(text_chr[1L]))
  if (txt_1 == "") {
    return(empty_res)
  }
  
  minus_class_chr <- "[-–—−]"
  
  parse_single_num_dbl <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_real_)
    
    m_chr <- stringr::str_extract(
      x_chr,
      paste0(
        "(?i)", minus_class_chr, "?\\s*(?:A?\\$)?\\s*\\d[\\d,]*(?:\\.\\d+)?",
        "\\s*(?:billion|million|b|m|k)?"
      )
    )
    if (is.na(m_chr)) return(NA_real_)
    
    mult_dbl <- dplyr::case_when(
      stringr::str_detect(stringr::str_to_lower(m_chr), "billion|\\bb\\b") ~ 1e9,
      stringr::str_detect(stringr::str_to_lower(m_chr), "million|\\bm\\b") ~ 1e6,
      stringr::str_detect(stringr::str_to_lower(m_chr), "\\bk\\b") ~ 1e3,
      TRUE ~ 1
    )
    
    clean_num_chr <- stringr::str_replace_all(
      m_chr,
      paste0("(?i)", minus_class_chr, "|A?\\$|,|\\s|billion|million|b|m|k"),
      ""
    )
    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))
    if (is.na(val_dbl)) return(NA_real_)
    
    sign_dbl <- if (stringr::str_detect(m_chr, paste0("^\\s*", minus_class_chr))) -1 else 1
    sign_dbl * val_dbl * mult_dbl
  }
  
  parse_endpoint <- function(end_chr) {
    if (is.na(end_chr) || stringr::str_squish(end_chr) == "") {
      return(list(val = NA_real_, status = NA_character_))
    }
    low_chr <- stringr::str_to_lower(stringr::str_squish(end_chr))
    
    if (stringr::str_detect(low_chr, "^(nr|not reported|wtp|probability|ce plane)\\b")) {
      return(list(val = NA_real_, status = NA_character_))
    }
    if (stringr::str_detect(low_chr, "\\bdominant\\b|cost[- ]saving")) {
      return(list(val = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(low_chr, "\\bdominated\\b")) {
      return(list(val = NA_real_, status = "Dominated"))
    }
    
    num_val_dbl <- parse_single_num_dbl(end_chr)
    if (!is.na(num_val_dbl)) {
      return(list(val = num_val_dbl, status = "Numeric"))
    }
    
    list(val = NA_real_, status = NA_character_)
  }
  
  # Collect candidate interval strings from parentheses and explicit CI/UI clauses
  paren_mat <- stringr::str_match_all(txt_1, "\\(([^()]*)\\)")[[1L]]
  paren_matches_chr <- if (nrow(paren_mat) > 0L) paren_mat[, 2L] else character()
  
  interval_pool_chr <- character()
  if (length(paren_matches_chr) > 0L) {
    has_range_lgl <- stringr::str_detect(
      stringr::str_to_lower(paren_matches_chr),
      "\\s+to\\s+|[–—]|\\s+-\\s+"
    )
    interval_pool_chr <- c(interval_pool_chr, paren_matches_chr[has_range_lgl])
  }
  
  ci_clause_chr <- stringr::str_extract(
    txt_1,
    "(?i)(?:90%|95%|99%)?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*[^;\\r\\n]+"
  )
  if (!is.na(ci_clause_chr)) {
    interval_pool_chr <- c(interval_pool_chr, ci_clause_chr)
  }
  
  if (length(interval_pool_chr) == 0L) {
    return(empty_res)
  }
  
  # Prefer a candidate that contains an actual range separator ("to", "–", "—", or " - ")
  sep_pattern_chr <- "(?i)\\s+to\\s+|[–—]|\\s+-\\s+"
  range_cand_chr <- interval_pool_chr[stringr::str_detect(interval_pool_chr, sep_pattern_chr)][1L]
  if (is.na(range_cand_chr)) {
    return(empty_res)
  }
  
  # Strip leading "95% CI:" / "95% UI:" label before splitting bounds
  cleaned_range_chr <- stringr::str_replace(
    range_cand_chr,
    "(?i)^\\s*(?:90%|95%|99%)?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*",
    ""
  )
  
  # Split only on the separator between lower and upper bounds, preserving leading minus signs
  parts_chr <- stringr::str_split(cleaned_range_chr, sep_pattern_chr, n = 2L)[[1L]]
  if (length(parts_chr) < 2L) {
    return(empty_res)
  }
  
  lo_ls <- parse_endpoint(parts_chr[1L])
  hi_ls <- parse_endpoint(parts_chr[2L])
  
  tibble::tibble(
    CI_Lower = lo_ls$val,
    CI_Upper = hi_ls$val,
    CI_Lower_Status = lo_ls$status,
    CI_Upper_Status = hi_ls$status
  )
}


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
make_batched_extraction_ls <- function(
    master_tb,
    extended_tb,
    overrides_csv_chr = NULL,
    out_dir_chr = "he_qa_outputs",
    cost_priority_chr = "total_first",
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr = "flag_and_leave_na"
) {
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
    cost_priority_chr            = cost_priority_chr,
    backfill_point_estimates_lgl = backfill_point_estimates_lgl,
    tie_policy_chr               = tie_policy_chr,
    overrides_tb                 = overrides_tb
  )
  
  unmatched_ext_tb <- make_unmatched_ext_audit_tb(
    master_ci_tb    = pipe_ls$master_ci_tb,
    ext_cost_out_tb = pipe_ls$ext_cost_out_tb
  )
  
  flagged_qa_tb <- pipe_ls$qa_audit_tb %>%
    dplyr::filter(!is.na(.data$QA_Flags))
  
  if (!is.null(out_dir_chr)) {
    dir.create(out_dir_chr, recursive = TRUE, showWarnings = FALSE)
    readr::write_csv(flagged_qa_tb, file.path(out_dir_chr, "qa_flagged_rows.csv"))
    readr::write_csv(unmatched_ext_tb, file.path(out_dir_chr, "unmatched_extended_items.csv"))
    readr::write_csv(pipe_ls$master_ci_tb, file.path(out_dir_chr, "master_ci_enriched.csv"))
  }
  
  m_tb <- pipe_ls$master_ci_tb
  kpi_tb <- tibble::tibble(
    Total_Rows             = nrow(m_tb),
    Total_Papers           = dplyr::n_distinct(m_tb$Paper_id),
    Cost_Point_Coverage    = round(100 * mean(!is.na(m_tb$Incremental_Cost)), 1),
    Cost_CI_Coverage       = round(100 * mean(!is.na(m_tb$Cost_CI_Lower_Status)), 1),
    Outcome_Point_Coverage = round(100 * mean(!is.na(m_tb$Incremental_Outcome)), 1),
    Outcome_CI_Coverage    = round(100 * mean(!is.na(m_tb$Outcome_CI_Lower_Status)), 1),
    Flagged_Rows           = nrow(flagged_qa_tb),
    Unmatched_Ext_Items    = nrow(unmatched_ext_tb)
  )
  
  pipe_ls$unmatched_ext_tb <- unmatched_ext_tb
  pipe_ls$kpi_tb           <- kpi_tb
  pipe_ls
}

make_ce_source_comparison_tb <- function(
    master_tb,
    extended_ce_tb,
    rel_tol_dbl = 0.01
) {
  master_prep_tb <- master_tb %>%
    dplyr::mutate(
      .row_id_int = dplyr::row_number(),
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      Master_Comp_Key = dplyr::if_else(
        !is.na(.data$Final_Intervention) & !is.na(.data$Final_Comparator) &
          stringr::str_squish(.data$Final_Intervention) != "" &
          stringr::str_squish(.data$Final_Comparator) != "",
        paste(
          stringr::str_squish(stringr::str_to_lower(.data$Final_Intervention)),
          "vs",
          stringr::str_squish(stringr::str_to_lower(.data$Final_Comparator))
        ),
        NA_character_
      )
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(
      Master_Slice_Seq_Int = dplyr::row_number(),
      Master_Slice_N_Int = dplyr::n()
    ) %>%
    dplyr::ungroup()
  
  ext_prep_tb <- extended_ce_tb %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Ext_Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Ext_Time_Horizon, "__NA__")
    )
  
  label_matched_pairs_tb <- dplyr::inner_join(
    master_prep_tb %>% dplyr::filter(!is.na(.data$Master_Comp_Key)),
    ext_prep_tb %>% dplyr::filter(!is.na(.data$Ext_Comp_Key)),
    by = c("Paper_id", ".persp_key", ".horiz_key", "Master_Comp_Key" = "Ext_Comp_Key"),
    relationship = "many-to-many"
  ) %>%
    dplyr::group_by(.data$.row_id_int) %>%
    dplyr::slice(1L) %>%
    dplyr::ungroup()
  
  used_master_ids_int <- label_matched_pairs_tb$.row_id_int
  used_ext_keys_df <- label_matched_pairs_tb %>%
    dplyr::select("Paper_id", ".persp_key", ".horiz_key", "Ext_Slice_Seq_Int") %>%
    dplyr::distinct()
  
  rem_master_tb <- master_prep_tb %>%
    dplyr::filter(!.data$.row_id_int %in% used_master_ids_int) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(Fallback_Seq_Int = dplyr::row_number()) %>%
    dplyr::ungroup()
  
  rem_ext_tb <- ext_prep_tb %>%
    dplyr::anti_join(
      used_ext_keys_df,
      by = c("Paper_id", ".persp_key", ".horiz_key", "Ext_Slice_Seq_Int")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key) %>%
    dplyr::mutate(Fallback_Seq_Int = dplyr::row_number()) %>%
    dplyr::ungroup()
  
  dplyr::bind_rows(
    label_matched_pairs_tb,
    dplyr::full_join(
      rem_master_tb,
      rem_ext_tb,
      by = c("Paper_id", ".persp_key", ".horiz_key", "Fallback_Seq_Int")
    ) %>%
      dplyr::select(-"Fallback_Seq_Int")
  ) %>%
    dplyr::mutate(
      Perspective = dplyr::coalesce(.data$Perspective, .data$Ext_Perspective),
      Time_Horizon = dplyr::coalesce(.data$Time_Horizon, .data$Ext_Time_Horizon),
      has_sum_lgl = !is.na(.data$Cost_Effectiveness_Value) |
        (!is.na(.data$Cost_Effectiveness_Status) & .data$Cost_Effectiveness_Status != ""),
      has_ext_lgl = !is.na(.data$Ext_CE_Value) |
        (!is.na(.data$Ext_CE_Status) & .data$Ext_CE_Status != "Other"),
      rel_diff_dbl = dplyr::if_else(
        !is.na(.data$Cost_Effectiveness_Value) & !is.na(.data$Ext_CE_Value) &
          pmax(abs(.data$Cost_Effectiveness_Value), abs(.data$Ext_CE_Value), na.rm = TRUE) > 0,
        abs(.data$Cost_Effectiveness_Value - .data$Ext_CE_Value) /
          pmax(abs(.data$Cost_Effectiveness_Value), abs(.data$Ext_CE_Value), na.rm = TRUE),
        NA_real_
      ),
      Source_Comparison_Status = dplyr::case_when(
        !is.na(.data$Master_Slice_N_Int) & !is.na(.data$Ext_Slice_N_Int) &
          .data$Master_Slice_N_Int != .data$Ext_Slice_N_Int ~ "Comparison_Count_Mismatch",
        .data$has_sum_lgl & !.data$has_ext_lgl ~ "Summary_Only",
        !.data$has_sum_lgl & .data$has_ext_lgl ~ "Extended_Only",
        !.data$has_sum_lgl & !.data$has_ext_lgl ~ "Neither_Parsed",
        (!is.na(.data$Cost_Effectiveness_Value) != !is.na(.data$Ext_CE_Value)) |
          (!is.na(.data$Cost_Effectiveness_Value) & !is.na(.data$Ext_CE_Value) &
             (is.na(.data$rel_diff_dbl) | .data$rel_diff_dbl > rel_tol_dbl)) ~ "Numeric_Conflict",
        dplyr::coalesce(.data$Cost_Effectiveness_Status, "") !=
          dplyr::coalesce(.data$Ext_CE_Status, "") ~ "Status_Conflict",
        TRUE ~ "Aligned"
      )
    ) %>%
    dplyr::select(
      -".row_id_int",
      -".persp_key",
      -".horiz_key",
      -"Master_Comp_Key",
      -"Master_Slice_Seq_Int",
      -"Ext_Slice_Seq_Int",
      -"has_sum_lgl",
      -"has_ext_lgl",
      -"rel_diff_dbl"
    ) %>%
    dplyr::arrange(
      dplyr::desc(
        .data$Source_Comparison_Status %in%
          c("Numeric_Conflict", "Status_Conflict", "Comparison_Count_Mismatch")
      ),
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon
    )
}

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
make_extraction_results_ls <- function(
    master_tb,
    extended_tb,
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    backfill_point_estimates_lgl = TRUE,
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first"),
    overrides_tb = NULL,
    ontology_ls = NULL
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)
  
  if (is.null(ontology_ls)) {
    ontology_ls <- make_he_extraction_ontology_ls(cost_priority_chr = cost_priority_chr)
  }
  
  ext_cost_out_tb <- get_cost_outcome_results_from_extended_tb(
    extended_tb = extended_tb,
    ontology_ls = ontology_ls
  )
  
  master_ci_tb <- master_tb %>%
    transform_master_uncertainty_bounds() %>%
    transform_cost_outcome_uncertainty_bounds() %>%
    transform_master_with_ext_cost_outcome_ci(
      ext_cost_outcome_tb          = ext_cost_out_tb,
      backfill_point_estimates_lgl = backfill_point_estimates_lgl,
      cost_priority_chr            = cost_priority_chr,
      tie_policy_chr               = tie_policy_chr
    )
  
  if (!is.null(overrides_tb) && nrow(overrides_tb) > 0L) {
    master_ci_tb <- transform_with_he_qa_overrides(
      master_ci_tb = master_ci_tb,
      overrides_tb = overrides_tb
    )
  }
  
  qa_audit_tb      <- make_he_qa_audit_tb(master_ci_tb, ontology_ls = ontology_ls)
  visual_review_tb <- make_extracted_vs_source_tb(master_ci_tb)
  
  qa_summary_tb <- qa_audit_tb %>%
    dplyr::filter(!is.na(.data$QA_Flags)) %>%
    tidyr::separate_rows("QA_Flags", sep = ";\\s*") %>%
    dplyr::count(.data$QA_Flags, sort = TRUE)
  
  list(
    master_ci_tb     = master_ci_tb,
    ext_cost_out_tb  = ext_cost_out_tb,
    qa_audit_tb      = qa_audit_tb,
    qa_summary_tb    = qa_summary_tb,
    visual_review_tb = visual_review_tb,
    ontology_ls      = ontology_ls
  )
}
make_extracted_vs_source_tb <- function(master_ci_tb) {
  fmt_bound <- function(val_dbl, status_chr) {
    dplyr::case_when(
      is.na(status_chr) ~ "NA",
      status_chr == "Numeric" & !is.na(val_dbl) ~ format(round(val_dbl, 4), trim = TRUE, scientific = FALSE),
      TRUE ~ status_chr
    )
  }
  
  fmt_triad <- function(est_val, lo_dbl, hi_dbl, lo_stat, hi_stat) {
    est_chr <- ifelse(is.na(est_val), "NA", format(est_val, trim = TRUE, scientific = FALSE))
    lo_chr  <- fmt_bound(lo_dbl, lo_stat)
    hi_chr  <- fmt_bound(hi_dbl, hi_stat)
    ifelse(
      is.na(est_val) & is.na(lo_stat) & is.na(hi_stat),
      NA_character_,
      paste0(est_chr, " [", lo_chr, ", ", hi_chr, "]")
    )
  }
  
  base_tb <- master_ci_tb %>%
    dplyr::mutate(
      .row_id = dplyr::row_number(),
      Context = paste(
        dplyr::coalesce(.data$Perspective, "Persp: NA"),
        dplyr::coalesce(.data$Time_Horizon, "Horizon: NA"),
        dplyr::coalesce(.data$Outcome_Measure, "Measure: NA"),
        sep = " | "
      ),
      Comparison = paste0(
        dplyr::coalesce(.data$Final_Intervention, "?"),
        " vs ",
        dplyr::coalesce(.data$Final_Comparator, "?")
      )
    )
  
  dplyr::bind_rows(
    base_tb %>%
      dplyr::transmute(
        .row_id, Paper_id = .data$Paper_id, Context = .data$Context, Comparison = .data$Comparison,
        Metric = "1_Cost",
        Extracted = fmt_triad(.data$Incremental_Cost, .data$Cost_CI_Lower, .data$Cost_CI_Upper, .data$Cost_CI_Lower_Status, .data$Cost_CI_Upper_Status),
        Source_Text = .data$Matched_Cost_Ext_Text,
        Provenance = paste0("Pt:", dplyr::coalesce(.data$Cost_Point_Source, "NA"), " | CI:", dplyr::coalesce(.data$Cost_CI_Source, "NA")),
        Match_Confidence = .data$Cost_Match_Confidence
      ),
    base_tb %>%
      dplyr::transmute(
        .row_id, Paper_id = .data$Paper_id, Context = .data$Context, Comparison = .data$Comparison,
        Metric = "2_Outcome",
        Extracted = fmt_triad(.data$Incremental_Outcome, .data$Outcome_CI_Lower, .data$Outcome_CI_Upper, .data$Outcome_CI_Lower_Status, .data$Outcome_CI_Upper_Status),
        Source_Text = .data$Matched_Outcome_Ext_Text,
        Provenance = paste0("Pt:", dplyr::coalesce(.data$Outcome_Point_Source, "NA"), " | CI:", dplyr::coalesce(.data$Outcome_CI_Source, "NA")),
        Match_Confidence = .data$Outcome_Match_Confidence
      ),
    base_tb %>%
      dplyr::transmute(
        .row_id, Paper_id = .data$Paper_id, Context = .data$Context, Comparison = .data$Comparison,
        Metric = "3_CE",
        Extracted = fmt_triad(
          dplyr::coalesce(as.character(.data$Cost_Effectiveness_Value), .data$Cost_Effectiveness_Status),
          .data$CE_CI_Lower, .data$CE_CI_Upper, .data$CE_CI_Lower_Status, .data$CE_CI_Upper_Status
        ),
        Source_Text = .data$Final_Result_Text,
        Provenance = "Master_Original",
        Match_Confidence = "Direct"
      )
  ) %>%
    dplyr::arrange(.data$.row_id, .data$Metric) %>%
    dplyr::select(-".row_id")
}



make_grain_conflict_audit <- function(
    evaluation_unit_tb,
    grain_cols_chr
) {
  evaluation_unit_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grain_cols_chr))) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::ungroup()
}
make_he_qa_audit_tb <- function(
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
  
  n_rows <- nrow(master_ci_tb)
  
  orig_cost_num <- if ("Master_Orig_Cost" %in% names(master_ci_tb)) {
    suppressWarnings(as.numeric(master_ci_tb$Master_Orig_Cost))
  } else {
    suppressWarnings(as.numeric(master_ci_tb$Incremental_Cost))
  }
  
  orig_out_num <- if ("Master_Orig_Outcome" %in% names(master_ci_tb)) {
    suppressWarnings(as.numeric(master_ci_tb$Master_Orig_Outcome))
  } else {
    suppressWarnings(as.numeric(master_ci_tb$Incremental_Outcome))
  }
  
  ext_cost_num <- if ("Ext_Matched_Cost" %in% names(master_ci_tb)) {
    suppressWarnings(as.numeric(master_ci_tb$Ext_Matched_Cost))
  } else {
    rep(NA_real_, n_rows)
  }
  
  ext_out_num <- if ("Ext_Matched_Outcome" %in% names(master_ci_tb)) {
    suppressWarnings(as.numeric(master_ci_tb$Ext_Matched_Outcome))
  } else {
    rep(NA_real_, n_rows)
  }
  
  cost_pt_src <- if ("Cost_Point_Source" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Cost_Point_Source, "")
  } else {
    rep("", n_rows)
  }
  
  out_pt_src <- if ("Outcome_Point_Source" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Outcome_Point_Source, "")
  } else {
    rep("", n_rows)
  }
  
  cost_conf <- if ("Cost_Match_Confidence" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Cost_Match_Confidence, "")
  } else {
    rep("", n_rows)
  }
  
  out_conf <- if ("Outcome_Match_Confidence" %in% names(master_ci_tb)) {
    dplyr::coalesce(master_ci_tb$Outcome_Match_Confidence, "")
  } else {
    rep("", n_rows)
  }
  
  v_cost <- ontology_ls$valid_status_ls$cost
  v_out  <- ontology_ls$valid_status_ls$outcome
  v_ce   <- ontology_ls$valid_status_ls$ce
  
  master_ci_tb %>%
    dplyr::mutate(
      cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      ce_num   = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      
      # 1. Cost checks
      f_cost_asym = dplyr::if_else(
        xor(is.na(.data$Cost_CI_Lower_Status), is.na(.data$Cost_CI_Upper_Status)),
        "COST_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_cost_inv = dplyr::if_else(
        !is.na(.data$Cost_CI_Lower) & !is.na(.data$Cost_CI_Upper) &
          (.data$Cost_CI_Lower > .data$Cost_CI_Upper),
        "COST_LOWER_GT_UPPER", NA_character_
      ),
      f_cost_oob = dplyr::if_else(
        !is.na(.data$cost_num) & (
          (!is.na(.data$Cost_CI_Lower) & .data$cost_num < (.data$Cost_CI_Lower - 1e-6)) |
            (!is.na(.data$Cost_CI_Upper) & .data$cost_num > (.data$Cost_CI_Upper + 1e-6))
        ),
        "COST_POINT_OUTSIDE_CI", NA_character_
      ),
      f_cost_disagree = dplyr::if_else(
        !is.na(orig_cost_num) & !is.na(ext_cost_num) &
          cost_pt_src != "QA_Override" &
          abs(orig_cost_num - ext_cost_num) > pmax(1, 0.02 * abs(orig_cost_num)),
        "COST_MASTER_EXT_DISAGREE", NA_character_
      ),
      f_cost_tie = dplyr::if_else(
        cost_conf == "Ambiguous_Tie",
        "COST_AMBIGUOUS_TIE", NA_character_
      ),
      
      # 2. Outcome checks
      f_out_asym = dplyr::if_else(
        xor(is.na(.data$Outcome_CI_Lower_Status), is.na(.data$Outcome_CI_Upper_Status)),
        "OUTCOME_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_out_inv = dplyr::if_else(
        !is.na(.data$Outcome_CI_Lower) & !is.na(.data$Outcome_CI_Upper) &
          (.data$Outcome_CI_Lower > .data$Outcome_CI_Upper),
        "OUTCOME_LOWER_GT_UPPER", NA_character_
      ),
      f_out_oob = dplyr::if_else(
        !is.na(.data$out_num) & (
          (!is.na(.data$Outcome_CI_Lower) & .data$out_num < (.data$Outcome_CI_Lower - 1e-6)) |
            (!is.na(.data$Outcome_CI_Upper) & .data$out_num > (.data$Outcome_CI_Upper + 1e-6))
        ),
        "OUTCOME_POINT_OUTSIDE_CI", NA_character_
      ),
      f_out_disagree = dplyr::if_else(
        !is.na(orig_out_num) & !is.na(ext_out_num) &
          out_pt_src != "QA_Override" &
          abs(orig_out_num - ext_out_num) > pmax(1e-3, 0.02 * abs(orig_out_num)),
        "OUTCOME_MASTER_EXT_DISAGREE", NA_character_
      ),
      f_out_tie = dplyr::if_else(
        out_conf == "Ambiguous_Tie",
        "OUTCOME_AMBIGUOUS_TIE", NA_character_
      ),
      
      # 3. Cost-effectiveness (ICER/INMB/ROI) checks
      f_ce_asym = dplyr::if_else(
        xor(is.na(.data$CE_CI_Lower_Status), is.na(.data$CE_CI_Upper_Status)),
        "CE_ASYMMETRIC_BOUNDS", NA_character_
      ),
      f_ce_inv = dplyr::if_else(
        !is.na(.data$CE_CI_Lower) & !is.na(.data$CE_CI_Upper) &
          (.data$CE_CI_Lower > .data$CE_CI_Upper),
        "CE_LOWER_GT_UPPER", NA_character_
      ),
      f_ce_oob = dplyr::if_else(
        !is.na(.data$ce_num) & (
          (!is.na(.data$CE_CI_Lower) & .data$ce_num < (.data$CE_CI_Lower - 1e-6)) |
            (!is.na(.data$CE_CI_Upper) & .data$ce_num > (.data$CE_CI_Upper + 1e-6))
        ),
        "CE_POINT_OUTSIDE_CI", NA_character_
      ),
      
      # 4. Controlled status vocabulary check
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
        .data$f_ce_asym,   .data$f_ce_inv,   .data$f_ce_oob,   .data$f_vocab
      )
    ) %>%
    dplyr::select(dplyr::any_of(c(
      "Paper_id", "QA_Flags", "Perspective", "Time_Horizon", "Outcome_Measure",
      "Final_Intervention", "Final_Comparator",
      "Master_Orig_Cost", "Ext_Matched_Cost", "Incremental_Cost",
      "Cost_CI_Lower", "Cost_CI_Upper", "Cost_Point_Source",
      "Cost_Match_Confidence", "Matched_Cost_Ext_Text",
      "Master_Orig_Outcome", "Ext_Matched_Outcome", "Incremental_Outcome",
      "Outcome_CI_Lower", "Outcome_CI_Upper", "Outcome_Point_Source",
      "Outcome_Match_Confidence", "Matched_Outcome_Ext_Text",
      "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
      "CE_CI_Lower", "CE_CI_Upper", "Final_Result_Text"
    )))
}
make_he_extraction_ontology_ls <- function(
    cost_priority_chr = c("total_first", "healthcare_first", "any")
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  
  list(
    cost_priority_chr = cost_priority_chr,
    
    currency_re_chr = "(?i)(?:AUD\\$|US\\$|NZ\\$|CA\\$|S\\$|HK\\$|A\\$|AUD|USD|GBP|EUR|CAD|NZD|CHF|SEK|DKK|NOK|\\$|£|€|¥)",
    
    # Require attached single-letter suffixes (62M) vs optional space for full words (18.2 million)
    multipliers_tb = tibble::tribble(
      ~pattern,                                      ~factor,
      "(?i)\\d(?:\\s*(?:billion|bn)|[b])\\b",         1e9,
      "(?i)\\d(?:\\s*(?:million|mn)|[m])\\b",         1e6,
      "(?i)\\d(?:\\s*(?:thousand)|[k])\\b",           1e3
    ),
    
    # Clinical scale names containing numbers so they are never mistaken for point estimates
    scale_names_re_chr = "(?i)\\b(?:K10|PHQ[- ]?9|GAD[- ]?7|EQ[- ]?5D(?:[- ]?[35]L)?|SF[- ]?(?:6D|12|36)|GHQ[- ]?12)\\b",
    
    perspectives_tb = tibble::tribble(
      ~pattern,                                                                               ~label,
      "societal",                                                                             "Societal",
      "payer|third[- ]party|government|(?:department|ministry)\\s+of\\s+health|medicare|nhs|medicaid", "Payer",
      "(?:mental\\s+)?health[- ]?(?:sector|system|care)|healthcare|clinical|provider",        "Healthcare"
    ),
    
    outcome_measures_tb = tibble::tribble(
      ~pattern,                ~label,
      "\\bqalys?\\b",          "QALY",
      "\\bdalys?\\b",          "DALY",
      "\\blygs?\\b|\\blife[- ]?years?\\b", "LYG",
      "\\bmadrs\\b",           "MADRS",
      "\\bk10\\b",             "K10",
      "\\bpsp\\b",             "PSP",
      "\\bphq[- ]?9\\b",       "PHQ9",
      "\\bgad[- ]?7\\b",       "GAD7",
      "\\bmde\\b",             "MDE_DAY",
      "\\brelapses?\\b",       "RELAPSE",
      "\\bremissions?\\b",     "REMISSION",
      "\\brecover(?:y|ed)\\b", "RECOVERY"
    ),
    
    headers_ls = list(
      cost_re_chr    = "^(?:incremental\\s+(?:health\\s*care\\s+)?costs?|net\\s+costs?|cost\\s+savings?)\\b",
      outcome_re_chr = "^incremental\\s+(?:clinical\\s+)?(?:outcomes?|qalys?|dalys?|effectiveness|effects?|utility|utilities)\\b",
      ce_excl_re_chr = "(?i)\\b(icer|icur|cost[- ]effectiveness|cost[- ]utility|inmb|nmb|roi|bcr)\\b|(?:per|/)\\s*(qalys?|dalys?|points?|cases?|relapses?|remissions?|life[- ]?years?)\\b",
      ci_pref_re_chr = "(?i)(?:90%|95%|99%)?(?:\\s+[a-z-]+){0,3}?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*",
      hc_util_re_chr = "health\\s*care\\s*utili[sz]ation|healthcare\\s*utili[sz]ation|utili[sz]ation"
    ),
    
    valid_status_ls = list(
      cost    = c("Numeric", "Cost saving", "Cost increasing"),
      outcome = c("Numeric", "Superior", "Inferior"),
      ce      = c("Numeric", "Dominant", "Dominated")
    )
  )
}


make_match_to_ext_bounds <- function(
    m_tb,
    ext_sub_tb,
    is_outcome_lgl = FALSE,
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first")
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)
  
  empty_match_tb <- tibble::tibble(
    .master_row_id = m_tb$.master_row_id,
    Matched_Ext_Point_Estimate = NA_real_,
    Matched_CI_Lower = NA_real_,
    Matched_CI_Upper = NA_real_,
    Matched_CI_Lower_Status = NA_character_,
    Matched_CI_Upper_Status = NA_character_,
    Matched_Ext_Intervention = NA_character_,
    Matched_Ext_Line = NA_character_,
    Match_Score = NA_integer_,
    Match_Confidence = "Unmatched"
  )
  
  ext_valid_tb <- ext_sub_tb %>%
    dplyr::filter(
      !is.na(.data$Ext_Point_Estimate) |
        !is.na(.data$Ext_CI_Lower_Status) |
        !is.na(.data$Ext_CI_Upper_Status)
    )
  
  if (nrow(ext_valid_tb) == 0L) return(empty_match_tb)
  
  if (!"Ext_Analysis_Type" %in% names(ext_valid_tb)) {
    ext_valid_tb$Ext_Analysis_Type <- "Base_Case"
  }
  
  ext_counts_tb <- ext_valid_tb %>%
    dplyr::count(.data$Paper_id, name = ".ext_n")
  
  req_cols_chr <- c(
    "Perspective", "Time_Horizon",
    "Final_Intervention", "Final_Comparator",
    "Outcome_Measure", "Final_Result_Text",
    "Incremental_Cost", "Incremental_Outcome",
    "Cost_Effectiveness_Value", "Cost_Effectiveness_Status",
    "Target_Ext_Intervention"
  )
  
  m_keys_tb <- m_tb %>%
    dplyr::select(".master_row_id", "Paper_id", dplyr::any_of(req_cols_chr))
  
  for (col_nm in req_cols_chr) {
    if (!col_nm %in% names(m_keys_tb)) m_keys_tb[[col_nm]] <- NA_character_
  }
  
  m_keys_tb <- m_keys_tb %>%
    dplyr::mutate(
      target_pt_num = if (is_outcome_lgl) {
        suppressWarnings(as.numeric(.data$Incremental_Outcome))
      } else {
        suppressWarnings(as.numeric(.data$Incremental_Cost))
      }
    )
  
  if (is_outcome_lgl) {
    m_keys_tb <- m_keys_tb %>%
      dplyr::filter(!is.na(.data$Outcome_Measure) | !is.na(.data$target_pt_num))
  }
  
  if (nrow(m_keys_tb) == 0L) return(empty_match_tb)
  
  clean_na_low <- function(x_chr) {
    dplyr::na_if(stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(x_chr, ""))), "")
  }
  
  calc_token_sim_vec <- function(a_chr, b_chr) {
    stop_w_chr <- c("group", "arm", "intervention", "comparator", "vs", "versus", "the", "and", "with", "for", "to", "a", "an", "of", "in", "tools")
    purrr::map2_dbl(a_chr, b_chr, function(x, y) {
      if (is.na(x) || is.na(y)) return(0)
      tx <- setdiff(unlist(stringr::str_split(stringr::str_replace_all(x, "[^a-z0-9]+", " "), "\\s+")), c("", stop_w_chr, as.character(1:9)))
      ty <- setdiff(unlist(stringr::str_split(stringr::str_replace_all(y, "[^a-z0-9]+", " "), "\\s+")), c("", stop_w_chr, as.character(1:9)))
      if (length(tx) == 0L || length(ty) == 0L) return(0)
      length(intersect(tx, ty)) / length(union(tx, ty))
    })
  }
  
  scored_tb <- m_keys_tb %>%
    dplyr::inner_join(ext_valid_tb, by = "Paper_id", relationship = "many-to-many") %>%
    dplyr::left_join(ext_counts_tb, by = "Paper_id") %>%
    dplyr::mutate(
      low_txt       = clean_na_low(.data$Ext_Metric_Text),
      res_subj_txt  = clean_na_low(stringr::str_remove(.data$Final_Result_Text, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\b.*$")),
      low_m_int     = clean_na_low(.data$Final_Intervention),
      low_m_comp    = clean_na_low(.data$Final_Comparator),
      low_ext_int   = clean_na_low(.data$Ext_Intervention),
      low_ext_comp  = clean_na_low(.data$Ext_Comparator),
      low_tgt_int   = clean_na_low(.data$Target_Ext_Intervention),
      low_m_horiz   = clean_na_low(.data$Time_Horizon),
      low_m_meas    = clean_na_low(.data$Outcome_Measure),
      
      persp_conflict = !is.na(.data$Perspective) & !is.na(.data$Ext_Perspective) &
        stringr::str_to_lower(.data$Perspective) != stringr::str_to_lower(.data$Ext_Perspective),
      horiz_conflict = !is.na(.data$Time_Horizon) & !is.na(.data$Ext_Time_Horizon) &
        stringr::str_to_lower(.data$Time_Horizon) != stringr::str_to_lower(.data$Ext_Time_Horizon),
      meas_conflict = is_outcome_lgl &
        !is.na(.data$Outcome_Measure) & !is.na(.data$Ext_Outcome_Measure) &
        stringr::str_to_upper(.data$Outcome_Measure) != stringr::str_to_upper(.data$Ext_Outcome_Measure),
      
      persp_match = !is.na(.data$Perspective) & !is.na(.data$Ext_Perspective) &
        stringr::str_to_lower(.data$Perspective) == stringr::str_to_lower(.data$Ext_Perspective),
      horiz_match = (!is.na(.data$Time_Horizon) & !is.na(.data$Ext_Time_Horizon) &
                       stringr::str_to_lower(.data$Time_Horizon) == stringr::str_to_lower(.data$Ext_Time_Horizon)) |
        dplyr::coalesce(stringr::str_detect(.data$low_txt, stringr::fixed(.data$low_m_horiz)), FALSE),
      
      int_sim_direct = calc_token_sim_vec(.data$low_m_int, .data$low_ext_int),
      int_sim_res    = calc_token_sim_vec(.data$res_subj_txt, .data$low_ext_int),
      int_pts        = as.integer(round(5 * pmax(.data$int_sim_direct, .data$int_sim_res))),
      
      target_int_match = !is.na(.data$low_tgt_int) & !is.na(.data$low_ext_int) &
        .data$low_tgt_int == .data$low_ext_int,
      
      comp_sim       = calc_token_sim_vec(.data$low_m_comp, .data$low_ext_comp),
      comp_pts       = as.integer(round(2 * .data$comp_sim)),
      
      meas_match = is_outcome_lgl & !is.na(.data$Outcome_Measure) & (
        (!is.na(.data$Ext_Outcome_Measure) &
           stringr::str_to_upper(.data$Outcome_Measure) == stringr::str_to_upper(.data$Ext_Outcome_Measure)) |
          dplyr::coalesce(stringr::str_detect(.data$low_txt, stringr::fixed(.data$low_m_meas)), FALSE)
      ),
      
      pt_close = !is.na(.data$target_pt_num) & !is.na(.data$Ext_Point_Estimate) &
        (abs(.data$target_pt_num - .data$Ext_Point_Estimate) <=
           pmax(1e-4, 0.01 * abs(.data$target_pt_num))),
      
      subtype_bonus = dplyr::case_when(
        is_outcome_lgl ~ 0L,
        cost_priority_chr == "total_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "total" ~ 2L,
        cost_priority_chr == "total_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "healthcare_utilisation" ~ -2L,
        cost_priority_chr == "healthcare_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "healthcare_utilisation" ~ 2L,
        cost_priority_chr == "healthcare_first" & dplyr::coalesce(.data$Cost_Subtype, "") == "total" ~ -2L,
        TRUE ~ 0L
      ),
      
      analysis_bonus = dplyr::if_else(
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Base_Case",
        3L,
        -4L
      ),
      
      ce_val_num = suppressWarnings(as.numeric(.data$Cost_Effectiveness_Value)),
      ce_st_low  = clean_na_low(.data$Cost_Effectiveness_Status),
      m_cost_num = suppressWarnings(as.numeric(.data$Incremental_Cost)),
      m_out_num  = suppressWarnings(as.numeric(.data$Incremental_Outcome)),
      
      ce_consistent_bonus = dplyr::case_when(
        is.na(.data$Ext_Point_Estimate) ~ 0L,
        !is_outcome_lgl & dplyr::coalesce(.data$ce_st_low, "") == "dominant" &
          (is.na(.data$m_out_num) | .data$m_out_num > 0) ~
          dplyr::if_else(.data$Ext_Point_Estimate <= 0, 2L, -2L),
        !is_outcome_lgl & dplyr::coalesce(.data$ce_st_low, "") == "dominated" &
          (is.na(.data$m_out_num) | .data$m_out_num > 0) ~
          dplyr::if_else(.data$Ext_Point_Estimate >= 0, 2L, -2L),
        !is_outcome_lgl & !is.na(.data$ce_val_num) & .data$ce_val_num > 0 &
          !is.na(.data$m_out_num) & .data$m_out_num != 0 &
          abs((.data$Ext_Point_Estimate / .data$m_out_num) - .data$ce_val_num) <= 0.05 * .data$ce_val_num ~ 2L,
        is_outcome_lgl & !is.na(.data$ce_val_num) & .data$ce_val_num > 0 &
          !is.na(.data$m_cost_num) & .data$Ext_Point_Estimate != 0 &
          abs((.data$m_cost_num / .data$Ext_Point_Estimate) - .data$ce_val_num) <= 0.05 * .data$ce_val_num ~ 2L,
        TRUE ~ 0L
      ),
      
      has_ci_bonus = as.integer(!is.na(.data$Ext_CI_Lower_Status) | !is.na(.data$Ext_CI_Upper_Status)),
      
      match_score = dplyr::if_else(
        .data$persp_conflict | .data$horiz_conflict | .data$meas_conflict,
        -999L,
        6L * as.integer(.data$pt_close) +
          4L * as.integer(.data$persp_match) +
          3L * as.integer(.data$horiz_match) +
          .data$int_pts +
          4L * as.integer(.data$target_int_match) +
          .data$comp_pts +
          3L * as.integer(.data$meas_match) +
          .data$subtype_bonus +
          .data$analysis_bonus +
          .data$ce_consistent_bonus +
          .data$has_ci_bonus +
          1L * as.integer(.data$.ext_n == 1L)
      ),
      
      value_sig = paste(
        round(dplyr::coalesce(.data$Ext_Point_Estimate, -999999999), 6),
        round(dplyr::coalesce(.data$Ext_CI_Lower, -999999999), 6),
        round(dplyr::coalesce(.data$Ext_CI_Upper, -999999999), 6),
        dplyr::coalesce(.data$Ext_CI_Lower_Status, "NA"),
        dplyr::coalesce(.data$Ext_CI_Upper_Status, "NA"),
        sep = "|"
      ),
      
      tag_prefix = dplyr::case_when(
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Sensitivity" & !is.na(.data$Ext_Intervention) ~
          paste0("[Sensitivity | ", .data$Ext_Intervention, "] "),
        dplyr::coalesce(.data$Ext_Analysis_Type, "Base_Case") == "Sensitivity" ~
          "[Sensitivity] ",
        !is.na(.data$Ext_Intervention) ~
          paste0("[", .data$Ext_Intervention, "] "),
        TRUE ~ ""
      ),
      
      formatted_line = paste0(.data$tag_prefix, .data$Ext_Metric_Text)
    ) %>%
    dplyr::filter(.data$match_score > 0L)
  
  if (nrow(scored_tb) == 0L) return(empty_match_tb)
  
  top_tb <- scored_tb %>%
    dplyr::group_by(.data$.master_row_id) %>%
    dplyr::filter(.data$match_score == max(.data$match_score)) %>%
    dplyr::summarise(
      n_distinct_top = dplyr::n_distinct(.data$value_sig),
      top_score      = .data$match_score[1L],
      first_pt       = .data$Ext_Point_Estimate[1L],
      first_lo       = .data$Ext_CI_Lower[1L],
      first_hi       = .data$Ext_CI_Upper[1L],
      first_lo_st    = .data$Ext_CI_Lower_Status[1L],
      first_hi_st    = .data$Ext_CI_Upper_Status[1L],
      first_ext_int  = .data$Ext_Intervention[1L],
      first_line     = .data$formatted_line[1L],
      tied_lines     = paste(unique(.data$formatted_line), collapse = " || "),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      is_tie = .data$n_distinct_top > 1L,
      suppress_tie = .data$is_tie & (tie_policy_chr == "flag_and_leave_na"),
      Match_Confidence = dplyr::case_when(
        .data$is_tie ~ "Ambiguous_Tie",
        .data$top_score >= 10L ~ "High",
        .data$top_score >= 7L ~ "Moderate",
        TRUE ~ "Low"
      ),
      Matched_Ext_Point_Estimate = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_pt),
      Matched_CI_Lower           = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_lo),
      Matched_CI_Upper           = dplyr::if_else(.data$suppress_tie, NA_real_, .data$first_hi),
      Matched_CI_Lower_Status    = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_lo_st),
      Matched_CI_Upper_Status    = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_hi_st),
      Matched_Ext_Intervention   = dplyr::if_else(.data$suppress_tie, NA_character_, .data$first_ext_int),
      Matched_Ext_Line           = dplyr::if_else(
        .data$is_tie,
        paste0("AMBIGUOUS_TIE: ", .data$tied_lines),
        .data$first_line
      ),
      Match_Score = .data$top_score
    ) %>%
    dplyr::select(
      ".master_row_id",
      "Matched_Ext_Point_Estimate",
      "Matched_CI_Lower", "Matched_CI_Upper",
      "Matched_CI_Lower_Status", "Matched_CI_Upper_Status",
      "Matched_Ext_Intervention",
      "Matched_Ext_Line", "Match_Score", "Match_Confidence"
    )
  
  m_tb %>%
    dplyr::select(".master_row_id") %>%
    dplyr::left_join(top_tb, by = ".master_row_id") %>%
    dplyr::mutate(
      Match_Confidence = dplyr::coalesce(.data$Match_Confidence, "Unmatched")
    )
}



make_paper_metadata_tb <- function(
    extended_tb,
    summary_tb
) {
  extended_tb %>%
    dplyr::transmute(
      Paper_id = paper_id,
      Author_Year,
      Country,
      Population_Extract = `Population extract`,
      Diagnosis,
      Setting_Category,
      Study_Design = `Study design (Cleaned)`,
      Intervention_Category_Raw = Intervention_Category
    ) %>%
    dplyr::mutate(
      .cat_ls = purrr::map(
        Intervention_Category_Raw,
        get_intervention_category_components
      ),
      Intervention_Category    = purrr::map_chr(.cat_ls, "Intervention_Category"),
      Intervention_Subcategory = purrr::map_chr(.cat_ls, "Intervention_Subcategory")
    ) %>%
    dplyr::select(-.cat_ls) %>%
    dplyr::left_join(
      summary_tb %>%
        dplyr::group_by(Paper_id) %>%
        dplyr::summarise(
          Quality = dplyr::first(stats::na.omit(Quality)),
          .groups = "drop"
        ),
      by = "Paper_id"
    )
}

make_reporting_master_tb <- function(
    master_candidate_tb,
    paper_metadata_tb,
    grain_cols_chr
) {
  master_candidate_tb %>%
    dplyr::left_join(paper_metadata_tb, by = "Paper_id") %>%
    dplyr::transmute(
      # Primary key (grain)
      Paper_id,
      Author_Year,
      Final_Intervention,
      Final_Comparator,
      Perspective,
      Time_Horizon,
      Outcome_Measure,
      Statistic_Type,
      
      # Economic results & uncertainty
      Incremental_Cost,
      Incremental_Cost_Type,
      Incremental_Outcome,
      Cost_Effectiveness_Status,
      Cost_Effectiveness_Value,
      CE_CI_Lower        = CI_Lower_Value_Adjusted,
      CE_CI_Upper        = CI_Upper_Value_Adjusted,
      CE_CI_Lower_Status = CI_Lower_Status,
      CE_CI_Upper_Status = CI_Upper_Status,
      
      # Study & intervention metadata
      Evaluation_Method,
      Study_Design,
      Country,
      Population_Extract,
      Diagnosis,
      Setting_Category,
      Intervention_Category,
      Intervention_Subcategory,
      Quality,
      
      # Provenance & completeness
      Economic_Tuple_Completeness,
      Evaluation_Assembly_Mode,
      Comparison_Provenance,
      Cost_Attachment_Method,
      Final_Result_Text
    ) %>%
    dplyr::arrange(
      dplyr::across(dplyr::all_of(grain_cols_chr))
    )
}

make_result_classification <- function(label_chr) {
  
  label_lower_chr <- stringr::str_to_lower(label_chr)
  
  dplyr::case_when(
    
    is.na(label_chr) ~
      NA_character_,
    
    stringr::str_detect(
      label_chr,
      "^[-−]?\\$|^[-−]?[0-9]"
    ) ~
      "Numeric",
    
    stringr::str_detect(
      label_lower_chr,
      "\\s+vs\\s+"
    ) ~
      "Comparison",
    
    stringr::str_detect(
      label_lower_chr,
      "carers? with|patient with"
    ) ~
      "Subgroup",
    
    stringr::str_detect(
      label_lower_chr,
      "dominant|dominated"
    ) ~
      "Status",
    
    stringr::str_detect(
      label_lower_chr,
      "icer|qaly|daly|cost saving"
    ) ~
      "Statistic",
    
    TRUE ~
      "Intervention"
    
  )
  
}
make_scaled_numeric_values <- function(
    values_dbl,
    scales_chr,
    scale_multipliers_dbl
) {
  multipliers_dbl <- unname(
    scale_multipliers_dbl[scales_chr]
  )
  multipliers_dbl[is.na(multipliers_dbl)] <- 1
  values_dbl * multipliers_dbl
}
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
make_unmatched_ext_audit_tb <- function(master_ci_tb, ext_cost_out_tb) {
  attached_lines_chr <- unique(stats::na.omit(c(
    stringr::str_remove(master_ci_tb$Matched_Cost_Ext_Text, "^\\[[^\\]]+\\]\\s*"),
    stringr::str_remove(master_ci_tb$Matched_Outcome_Ext_Text, "^\\[[^\\]]+\\]\\s*")
  )))
  
  ext_cost_out_tb %>%
    dplyr::filter(
      !is.na(.data$Ext_Point_Estimate) |
        !is.na(.data$Ext_CI_Lower_Status) |
        !is.na(.data$Ext_CI_Upper_Status)
    ) %>%
    dplyr::filter(!(.data$Ext_Metric_Text %in% attached_lines_chr)) %>%
    dplyr::select(
      "Paper_id", "Metric_Type", "Ext_Perspective", "Ext_Time_Horizon",
      "Ext_Intervention", "Ext_Comparator", "Ext_Outcome_Measure",
      "Ext_Point_Estimate", "Ext_CI_Lower", "Ext_CI_Upper", "Ext_Metric_Text"
    )
}


make_warning_flagged_candidates_tb <- function(
    master_tb,
    validation_tb,
    ce_comparison_tb = NULL
) {
  active_warnings_tb <- validation_tb %>%
    dplyr::filter(.data$Severity == "Warning", .data$Count > 0L)
  
  flagged_rows_ls <- list()
  
  if ("Identical CE Value Across Perspectives" %in% active_warnings_tb$Check) {
    flagged_rows_ls[["Identical CE Value Across Perspectives"]] <- master_tb %>%
      dplyr::filter(!is.na(.data$Cost_Effectiveness_Value)) %>%
      dplyr::group_by(.data$Paper_id, .data$Statistic_Type, .data$Cost_Effectiveness_Value) %>%
      dplyr::filter(dplyr::n_distinct(.data$Perspective) > 1L) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(Warning_Check = "Identical CE Value Across Perspectives")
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
      dplyr::mutate(Warning_Check = "Shared Cost Across Perspective/Horizon")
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
      dplyr::mutate(Warning_Check = "Shared Outcome Across Comparison/Horizon")
  }
  
  if (length(flagged_rows_ls) == 0L) {
    return(
      master_tb %>%
        dplyr::slice(0L) %>%
        dplyr::mutate(Warning_Triggers = character())
    )
  }
  
  queue_tb <- dplyr::bind_rows(flagged_rows_ls) %>%
    dplyr::group_by(
      .data$Paper_id,
      .data$Perspective,
      .data$Time_Horizon,
      .data$Final_Intervention,
      .data$Final_Comparator,
      .data$Outcome_Measure,
      .data$Statistic_Type
    ) %>%
    dplyr::mutate(
      Warning_Triggers = paste(unique(.data$Warning_Check), collapse = "; ")
    ) %>%
    dplyr::select(-"Warning_Check") %>%
    dplyr::distinct() %>%
    dplyr::ungroup()
  
  if (!is.null(ce_comparison_tb) && nrow(ce_comparison_tb) > 0L) {
    queue_tb <- queue_tb %>%
      dplyr::left_join(
        ce_comparison_tb %>%
          dplyr::select(
            dplyr::any_of(c(
              "Paper_id",
              "Perspective",
              "Time_Horizon",
              "Final_Intervention",
              "Final_Comparator",
              "Source_Comparison_Status",
              "Ext_CE_Value",
              "Ext_CE_Status",
              "Ext_CE_Text"
            ))
          ) %>%
          dplyr::distinct(),
        by = intersect(
          names(queue_tb),
          c("Paper_id", "Perspective", "Time_Horizon", "Final_Intervention", "Final_Comparator")
        )
      )
  }
  
  queue_tb
}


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
transform_master_uncertainty_bounds <- function(master_tb) {
  parsed_ci_tb <- purrr::map_dfr(
    master_tb$Final_Result_Text,
    get_uncertainty_bounds_from_text
  )
  
  master_tb %>%
    dplyr::mutate(
      CE_CI_Lower = dplyr::coalesce(.data$CE_CI_Lower, parsed_ci_tb$CI_Lower),
      CE_CI_Upper = dplyr::coalesce(.data$CE_CI_Upper, parsed_ci_tb$CI_Upper),
      CE_CI_Lower_Status = dplyr::coalesce(
        .data$CE_CI_Lower_Status,
        parsed_ci_tb$CI_Lower_Status
      ),
      CE_CI_Upper_Status = dplyr::coalesce(
        .data$CE_CI_Upper_Status,
        parsed_ci_tb$CI_Upper_Status
      )
    )
}
transform_master_with_ext_cost_outcome_ci <- function(
    master_tb,
    ext_cost_outcome_tb,
    backfill_point_estimates_lgl = TRUE,
    cost_priority_chr = c("total_first", "healthcare_first", "any"),
    tie_policy_chr = c("flag_and_leave_na", "flag_and_take_first")
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)
  
  work_tb <- master_tb %>%
    dplyr::mutate(.master_row_id = dplyr::row_number())
  
  # Standalone-safe guards if upstream CI columns have not been initialized yet
  for (num_col in c("Cost_CI_Lower", "Cost_CI_Upper", "Outcome_CI_Lower", "Outcome_CI_Upper")) {
    if (!num_col %in% names(work_tb)) work_tb[[num_col]] <- NA_real_
  }
  for (chr_col in c("Cost_CI_Lower_Status", "Cost_CI_Upper_Status", "Outcome_CI_Lower_Status", "Outcome_CI_Upper_Status")) {
    if (!chr_col %in% names(work_tb)) work_tb[[chr_col]] <- NA_character_
  }
  
  # 1. Match Outcome first so newly resolved outcomes inform ICER consistency on Cost
  out_m <- make_match_to_ext_bounds(
    m_tb = work_tb,
    ext_sub_tb = dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Outcome"),
    is_outcome_lgl = TRUE,
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr = tie_policy_chr
  )
  
  work_for_cost_tb <- work_tb %>%
    dplyr::mutate(
      Incremental_Outcome = dplyr::coalesce(
        suppressWarnings(as.numeric(.data$Incremental_Outcome)),
        out_m$Matched_Ext_Point_Estimate
      ),
      Target_Ext_Intervention = out_m$Matched_Ext_Intervention
    )
  
  # 2. Match Cost using the enriched Outcome column
  cost_m <- make_match_to_ext_bounds(
    m_tb = work_for_cost_tb,
    ext_sub_tb = dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Cost"),
    is_outcome_lgl = FALSE,
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr = tie_policy_chr
  )
  
  orig_cost_num <- suppressWarnings(as.numeric(work_tb$Incremental_Cost))
  orig_out_num  <- suppressWarnings(as.numeric(work_tb$Incremental_Outcome))
  
  out_tb <- work_tb %>%
    dplyr::mutate(
      Cost_Point_Source = dplyr::case_when(
        !is.na(orig_cost_num) ~ "Master_Original",
        backfill_point_estimates_lgl & !is.na(cost_m$Matched_Ext_Point_Estimate) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Outcome_Point_Source = dplyr::case_when(
        !is.na(orig_out_num) ~ "Master_Original",
        backfill_point_estimates_lgl & !is.na(out_m$Matched_Ext_Point_Estimate) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Cost_CI_Source = dplyr::case_when(
        !is.na(.data$Cost_CI_Lower_Status) | !is.na(.data$Cost_CI_Upper_Status) ~ "Master_Original",
        !is.na(cost_m$Matched_CI_Lower_Status) | !is.na(cost_m$Matched_CI_Upper_Status) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Outcome_CI_Source = dplyr::case_when(
        !is.na(.data$Outcome_CI_Lower_Status) | !is.na(.data$Outcome_CI_Upper_Status) ~ "Master_Original",
        !is.na(out_m$Matched_CI_Lower_Status) | !is.na(out_m$Matched_CI_Upper_Status) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Master_Orig_Cost    = orig_cost_num,
      Ext_Matched_Cost    = cost_m$Matched_Ext_Point_Estimate,
      Master_Orig_Outcome = orig_out_num,
      Ext_Matched_Outcome = out_m$Matched_Ext_Point_Estimate,
      Incremental_Cost = if (backfill_point_estimates_lgl) {
        dplyr::coalesce(orig_cost_num, cost_m$Matched_Ext_Point_Estimate)
      } else {
        orig_cost_num
      },
      Incremental_Outcome = if (backfill_point_estimates_lgl) {
        dplyr::coalesce(orig_out_num, out_m$Matched_Ext_Point_Estimate)
      } else {
        orig_out_num
      },
      Cost_CI_Lower = dplyr::coalesce(.data$Cost_CI_Lower, cost_m$Matched_CI_Lower),
      Cost_CI_Upper = dplyr::coalesce(.data$Cost_CI_Upper, cost_m$Matched_CI_Upper),
      Cost_CI_Lower_Status = dplyr::coalesce(.data$Cost_CI_Lower_Status, cost_m$Matched_CI_Lower_Status),
      Cost_CI_Upper_Status = dplyr::coalesce(.data$Cost_CI_Upper_Status, cost_m$Matched_CI_Upper_Status),
      Outcome_CI_Lower = dplyr::coalesce(.data$Outcome_CI_Lower, out_m$Matched_CI_Lower),
      Outcome_CI_Upper = dplyr::coalesce(.data$Outcome_CI_Upper, out_m$Matched_CI_Upper),
      Outcome_CI_Lower_Status = dplyr::coalesce(.data$Outcome_CI_Lower_Status, out_m$Matched_CI_Lower_Status),
      Outcome_CI_Upper_Status = dplyr::coalesce(.data$Outcome_CI_Upper_Status, out_m$Matched_CI_Upper_Status),
      Cost_Match_Confidence    = cost_m$Match_Confidence,
      Outcome_Match_Confidence = out_m$Match_Confidence,
      Matched_Cost_Ext_Text    = cost_m$Matched_Ext_Line,
      Matched_Outcome_Ext_Text = out_m$Matched_Ext_Line
    ) %>%
    dplyr::select(-".master_row_id")
  
  stopifnot(nrow(out_tb) == nrow(master_tb))
  out_tb
}
transform_to_attached_outcomes <- function(
    .data,
    outcome_final_tb,
    outcome_unit_cols_chr
) {
  eval_outcome_counts_tb <- .data %>%
    dplyr::group_by(Paper_id, Outcome_Measure) %>%
    dplyr::summarise(
      .n_eval_units_int = dplyr::n_distinct(
        dplyr::pick(dplyr::all_of(outcome_unit_cols_chr))
      ),
      .groups = "drop"
    )
  
  unique_outcomes_tb <- outcome_final_tb %>%
    dplyr::rename(
      Outcome_Measure     = Outcome_Dimension,
      Incremental_Outcome = Outcome_Value
    ) %>%
    dplyr::group_by(Paper_id, Outcome_Measure) %>%
    dplyr::summarise(
      .n_outcome_rows_int = dplyr::n(),
      .outcome_val_dbl    = dplyr::if_else(
        dplyr::n() == 1L,
        dplyr::first(Incremental_Outcome),
        NA_real_
      ),
      .groups = "drop"
    )
  
  .data %>%
    dplyr::left_join(eval_outcome_counts_tb, by = c("Paper_id", "Outcome_Measure")) %>%
    dplyr::left_join(unique_outcomes_tb,     by = c("Paper_id", "Outcome_Measure")) %>%
    dplyr::mutate(
      .is_1to1_lgl = .n_eval_units_int == 1L & .n_outcome_rows_int == 1L,
      Incremental_Outcome = dplyr::if_else(
        .is_1to1_lgl,
        .outcome_val_dbl,
        NA_real_
      ),
      Outcome_Attachment_Method = dplyr::case_when(
        is.na(Outcome_Measure)      ~ "Not_Applicable",
        .is_1to1_lgl                ~ "Direct_1to1",
        !is.na(.n_outcome_rows_int) ~ "Unresolved_Multi_Unit",
        TRUE                        ~ "Outcome_Not_Extracted"
      )
    ) %>%
    dplyr::select(
      -.n_eval_units_int,
      -.n_outcome_rows_int,
      -.outcome_val_dbl,
      -.is_1to1_lgl
    )
}
transform_to_chosen_ce_source <- function(
    master_tb,
    ce_comparison_tb,
    default_source_chr = "summary",
    source_overrides_tb = NULL
) {
  matched_lookup_tb <- ce_comparison_tb %>%
    dplyr::filter(
      !is.na(.data$Final_Intervention) |
        !is.na(.data$Final_Comparator) |
        !is.na(.data$Cost_Effectiveness_Status)
    ) %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      .int_key = tidyr::replace_na(.data$Final_Intervention, "__NA__"),
      .comp_key = tidyr::replace_na(.data$Final_Comparator, "__NA__")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key, .data$.int_key, .data$.comp_key) %>%
    dplyr::mutate(.match_idx_int = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      "Paper_id",
      ".persp_key",
      ".horiz_key",
      ".int_key",
      ".comp_key",
      ".match_idx_int",
      "Source_Comparison_Status",
      "Master_Slice_N_Int",
      "Ext_Slice_N_Int",
      "Ext_CE_Value",
      "Ext_CE_Status",
      "Ext_CI_Lower",
      "Ext_CI_Upper",
      "Ext_CI_Lower_Status",
      "Ext_CI_Upper_Status",
      "Ext_CE_Text"
    )
  
  out_tb <- master_tb %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      .int_key = tidyr::replace_na(.data$Final_Intervention, "__NA__"),
      .comp_key = tidyr::replace_na(.data$Final_Comparator, "__NA__")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key, .data$.int_key, .data$.comp_key) %>%
    dplyr::mutate(.match_idx_int = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(
      matched_lookup_tb,
      by = c("Paper_id", ".persp_key", ".horiz_key", ".int_key", ".comp_key", ".match_idx_int")
    )
  
  if (!is.null(source_overrides_tb) && nrow(source_overrides_tb) > 0L) {
    ov_clean_tb <- source_overrides_tb %>%
      dplyr::mutate(
        ov_persp = if ("Perspective" %in% names(.)) .data$Perspective else NA_character_,
        ov_horiz = if ("Time_Horizon" %in% names(.)) .data$Time_Horizon else NA_character_,
        ov_int = if ("Final_Intervention" %in% names(.)) .data$Final_Intervention else NA_character_,
        ov_comp = if ("Final_Comparator" %in% names(.)) .data$Final_Comparator else NA_character_,
        .specificity_int = (!is.na(.data$ov_persp)) + (!is.na(.data$ov_horiz)) +
          (!is.na(.data$ov_int)) + (!is.na(.data$ov_comp))
      ) %>%
      dplyr::select("Paper_id", "ov_persp", "ov_horiz", "ov_int", "ov_comp", ".specificity_int", "Chosen_Source")
    
    out_tb <- out_tb %>%
      dplyr::left_join(ov_clean_tb, by = "Paper_id", relationship = "many-to-many") %>%
      dplyr::mutate(
        .ov_match_lgl =
          (is.na(.data$ov_persp) | dplyr::coalesce(.data$Perspective, "") == dplyr::coalesce(.data$ov_persp, "")) &
          (is.na(.data$ov_horiz) | dplyr::coalesce(.data$Time_Horizon, "") == dplyr::coalesce(.data$ov_horiz, "")) &
          (is.na(.data$ov_int) | dplyr::coalesce(.data$Final_Intervention, "") == dplyr::coalesce(.data$ov_int, "")) &
          (is.na(.data$ov_comp) | dplyr::coalesce(.data$Final_Comparator, "") == dplyr::coalesce(.data$ov_comp, "")),
        .eff_spec_int = dplyr::if_else(.data$.ov_match_lgl, .data$.specificity_int, -1L)
      ) %>%
      dplyr::group_by(
        .data$Paper_id,
        .data$.persp_key,
        .data$.horiz_key,
        .data$.int_key,
        .data$.comp_key,
        .data$.match_idx_int
      ) %>%
      dplyr::slice_max(order_by = .data$.eff_spec_int, n = 1L, with_ties = FALSE) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(
        Active_CE_Source = dplyr::if_else(
          .data$.eff_spec_int >= 0L & !is.na(.data$Chosen_Source),
          .data$Chosen_Source,
          default_source_chr
        )
      ) %>%
      dplyr::select(
        -"ov_persp",
        -"ov_horiz",
        -"ov_int",
        -"ov_comp",
        -".specificity_int",
        -"Chosen_Source",
        -".ov_match_lgl",
        -".eff_spec_int"
      )
  } else {
    out_tb <- out_tb %>%
      dplyr::mutate(Active_CE_Source = default_source_chr)
  }
  
  out_tb %>%
    dplyr::mutate(
      Source_Comparison_Status = dplyr::coalesce(.data$Source_Comparison_Status, "Summary_Only"),
      use_ext_lgl = .data$Active_CE_Source == "extended" &
        (!is.na(.data$Ext_CE_Value) | (!is.na(.data$Ext_CE_Status) & .data$Ext_CE_Status != "Other")),
      Cost_Effectiveness_Value = dplyr::if_else(
        .data$use_ext_lgl,
        .data$Ext_CE_Value,
        .data$Cost_Effectiveness_Value
      ),
      Cost_Effectiveness_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CE_Status),
        .data$Ext_CE_Status,
        .data$Cost_Effectiveness_Status
      ),
      CE_CI_Lower = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Lower),
        .data$Ext_CI_Lower,
        .data$CE_CI_Lower
      ),
      CE_CI_Upper = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Upper),
        .data$Ext_CI_Upper,
        .data$CE_CI_Upper
      ),
      CE_CI_Lower_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Lower_Status),
        .data$Ext_CI_Lower_Status,
        .data$CE_CI_Lower_Status
      ),
      CE_CI_Upper_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Upper_Status),
        .data$Ext_CI_Upper_Status,
        .data$CE_CI_Upper_Status
      ),
      Final_Result_Text = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CE_Text),
        .data$Ext_CE_Text,
        .data$Final_Result_Text
      ),
      CE_Source_Used = dplyr::if_else(.data$use_ext_lgl, "extended", "summary")
    ) %>%
    dplyr::select(
      -".persp_key",
      -".horiz_key",
      -".int_key",
      -".comp_key",
      -".match_idx_int",
      -"Master_Slice_N_Int",
      -"Ext_Slice_N_Int",
      -"Ext_CE_Value",
      -"Ext_CE_Status",
      -"Ext_CI_Lower",
      -"Ext_CI_Upper",
      -"Ext_CI_Lower_Status",
      -"Ext_CI_Upper_Status",
      -"Ext_CE_Text",
      -"use_ext_lgl"
    )
}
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
transform_cost_outcome_uncertainty_bounds <- function(
    master_tb,
    cost_text_col_chr = NULL,
    outcome_text_col_chr = NULL,
    cost_pattern_chr = "\\b(cost|costs|incremental\\s+cost|budget|expenditure)\\b",
    outcome_pattern_chr = "\\b(qaly|qalys|daly|dalys|outcome|outcomes|utility|effectiveness|relapse|remission|mde|k10|psp|point|points)\\b"
) {
  n_rows <- nrow(master_tb)
  
  cost_src_chr <- if (!is.null(cost_text_col_chr) && cost_text_col_chr %in% names(master_tb)) {
    master_tb[[cost_text_col_chr]]
  } else if ("Final_Result_Text" %in% names(master_tb)) {
    master_tb$Final_Result_Text
  } else {
    rep(NA_character_, n_rows)
  }
  
  outcome_src_chr <- if (!is.null(outcome_text_col_chr) && outcome_text_col_chr %in% names(master_tb)) {
    master_tb[[outcome_text_col_chr]]
  } else if ("Final_Result_Text" %in% names(master_tb)) {
    master_tb$Final_Result_Text
  } else {
    rep(NA_character_, n_rows)
  }
  
  # Require explicit metric match when reading from shared Final_Result_Text
  req_cost_match_lgl <- is.null(cost_text_col_chr) || !(cost_text_col_chr %in% names(master_tb))
  req_out_match_lgl  <- is.null(outcome_text_col_chr) || !(outcome_text_col_chr %in% names(master_tb))
  
  cost_ci_tb <- purrr::map_dfr(
    cost_src_chr,
    get_metric_uncertainty_bounds,
    metric_pattern_chr = cost_pattern_chr,
    metric_role_chr = "cost",
    require_metric_match_lgl = req_cost_match_lgl
  )
  
  outcome_ci_tb <- purrr::map_dfr(
    outcome_src_chr,
    get_metric_uncertainty_bounds,
    metric_pattern_chr = outcome_pattern_chr,
    metric_role_chr = "outcome",
    require_metric_match_lgl = req_out_match_lgl
  )
  
  master_tb %>%
    dplyr::mutate(
      Cost_CI_Lower = dplyr::coalesce(
        if ("Cost_CI_Lower" %in% names(.)) .data$Cost_CI_Lower else NA_real_,
        cost_ci_tb$CI_Lower
      ),
      Cost_CI_Upper = dplyr::coalesce(
        if ("Cost_CI_Upper" %in% names(.)) .data$Cost_CI_Upper else NA_real_,
        cost_ci_tb$CI_Upper
      ),
      Cost_CI_Lower_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Cost_CI_Lower_Status" %in% names(.)) .data$Cost_CI_Lower_Status else NA_character_,
          "cost"
        ),
        cost_ci_tb$CI_Lower_Status
      ),
      Cost_CI_Upper_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Cost_CI_Upper_Status" %in% names(.)) .data$Cost_CI_Upper_Status else NA_character_,
          "cost"
        ),
        cost_ci_tb$CI_Upper_Status
      ),
      Outcome_CI_Lower = dplyr::coalesce(
        if ("Outcome_CI_Lower" %in% names(.)) .data$Outcome_CI_Lower else NA_real_,
        outcome_ci_tb$CI_Lower
      ),
      Outcome_CI_Upper = dplyr::coalesce(
        if ("Outcome_CI_Upper" %in% names(.)) .data$Outcome_CI_Upper else NA_real_,
        outcome_ci_tb$CI_Upper
      ),
      Outcome_CI_Lower_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Outcome_CI_Lower_Status" %in% names(.)) .data$Outcome_CI_Lower_Status else NA_character_,
          "outcome"
        ),
        outcome_ci_tb$CI_Lower_Status
      ),
      Outcome_CI_Upper_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Outcome_CI_Upper_Status" %in% names(.)) .data$Outcome_CI_Upper_Status else NA_character_,
          "outcome"
        ),
        outcome_ci_tb$CI_Upper_Status
      )
    )
}

transform_to_deduplicated_units <- function(
    .data,
    grain_cols_chr
) {
  .data %>%
    dplyr::distinct(
      dplyr::across(dplyr::all_of(grain_cols_chr)),
      .keep_all = TRUE
    ) %>%
    dplyr::mutate(
      Comparison_Provenance = "Reported"
    )
}
transform_to_expand_categorical_results <- function(
    .data,
    source_col,
    category_patterns_ls,
    category_type_col = "Category_Type",
    category_label_col = "Category_Label",
    expanded_text_col =  "Categorical_Result_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  category_type_col <- rlang::sym(
    category_type_col
  )
  
  category_label_col <- rlang::sym(
    category_label_col
  )
  
  expanded_text_col <- rlang::sym(
    expanded_text_col
  )
  
  .data %>%
    
    transform_to_extract_categorical_results(
      
      source_col =
        !!source_col,
      
      category_patterns_ls =
        category_patterns_ls,
      
      output_col =
        "Categorical_Results"
      
    ) %>%
    
    tidyr::unnest(
      Categorical_Results
    ) %>%
    
    dplyr::rename(
      
      !!category_type_col :=
        Category_Type,
      
      !!category_label_col :=
        Category_Label,
      
      !!expanded_text_col :=
        Categorical_Result_Text
      
    )
  
}

transform_to_expand_ce_statistics <- function(
    .data,
    source_col,
    statistic_patterns_ls,
    statistic_col = "Statistic_Type",
    statistic_text_col = "Statistic_Text",
    original_text_col = NULL,
    keep_unmatched_rows_lgl = TRUE) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  statistic_col <- rlang::sym(
    statistic_col
  )
  
  statistic_text_col <- rlang::sym(
    statistic_text_col
  )
  
  if (!is.null(
    original_text_col
  )) {
    
    original_text_col <- rlang::sym(
      original_text_col
    )
    
  }
  

  
  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .original_text_chr =
        
        as.character(
          !!source_col
        )
      
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .stats_ls =
        
        list(
          
          get_statistic_blocks(
            
            text_chr =
              
              as.character(
                !!source_col
              ),
            
            statistic_patterns_ls =
              statistic_patterns_ls,
            
            keep_unmatched_rows_lgl =
              keep_unmatched_rows_lgl
            
          )
          
        )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    tidyr::unnest(
      .stats_ls
    ) %>%
    
    dplyr::rename(
      
      !!statistic_col :=
        Statistic_Type,
      
      !!statistic_text_col :=
        Statistic_Text
      
    )
  
  if (!is.null(
    original_text_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          
          .original_text_chr
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      
      -tidyselect::any_of(
        
        c(
          ".original_text_chr"
        )
        
      )
      
    )
  
}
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
transform_to_expand_numbered_items <- function(
    .data,
    source_col,
    item_nbr_col = "Item_Nbr",
    item_seq_col = "Item_Seq",
    item_text_col = "Item_Text",
    pre_item_text_col = "Pre_Item_Text",
    post_item_text_col = "Post_Item_Text",
    original_text_col = NULL,
    keep_unmatched_rows_lgl = TRUE) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  item_nbr_col <- rlang::sym(
    item_nbr_col
  )
  
  item_seq_col <- rlang::sym(
    item_seq_col
  )
  
  item_text_col <- rlang::sym(
    item_text_col
  )
  
  pre_item_text_col <- rlang::sym(
    pre_item_text_col
  )
  
  post_item_text_col <- rlang::sym(
    post_item_text_col
  )
  
  if (!is.null(
    original_text_col
  )) {
    
    original_text_col <- rlang::sym(
      original_text_col
    )
    
  }
  
  split_numbered_items <- function(
    text_chr) {
    
    if (is.na(
      text_chr
    )) {
      
      return(
        
        tibble::tibble(
          
          item_nbr_chr =
            NA_character_,
          
          item_seq_int =
            NA_integer_,
          
          item_text_chr =
            NA_character_,
          
          pre_item_text_chr =
            NA_character_,
          
          post_item_text_chr =
            NA_character_
          
        )
        
      )
      
    }
    
    locs_mtx <-
      
      stringr::str_locate_all(
        
        text_chr,
        
        "\\([0-9]+\\)"
        
      )[[1]]
    
    if (nrow(
      locs_mtx
    ) == 0) {
      
      if (
        keep_unmatched_rows_lgl
      ) {
        
        return(
          
          tibble::tibble(
            
            item_nbr_chr =
              NA_character_,
            
            item_seq_int =
              1L,
            
            item_text_chr =
              stringr::str_squish(
                text_chr
              ),
            
            pre_item_text_chr =
              stringr::str_squish(
                text_chr
              ),
            
            post_item_text_chr =
              NA_character_
            
          )
          
        )
        
      }
      
      return(
        
        tibble::tibble(
          
          item_nbr_chr =
            character(),
          
          item_seq_int =
            integer(),
          
          item_text_chr =
            character(),
          
          pre_item_text_chr =
            character(),
          
          post_item_text_chr =
            character()
          
        )
        
      )
      
    }
    
    pre_item_text_chr <-
      
      stringr::str_squish(
        
        substr(
          
          text_chr,
          
          1,
          
          locs_mtx[
            1,
            1
          ] - 1
          
        )
        
      )
    
    post_item_text_chr <-
      
      NA_character_
    
    outp_ls <- vector(
      
      mode = "list",
      
      length =
        nrow(
          locs_mtx
        )
      
    )
    
    for (
      
      i in seq_len(
        nrow(
          locs_mtx
        )
      )
      
    ) {
      
      item_nbr_chr <-
        
        substr(
          
          text_chr,
          
          locs_mtx[
            i,
            1
          ],
          
          locs_mtx[
            i,
            2
          ]
          
        )
      
      if (
        
        i <
        nrow(
          locs_mtx
        )
        
      ) {
        
        item_end_int <-
          
          locs_mtx[
            i + 1,
            1
          ] - 1
        
      } else {
        
        item_end_int <-
          
          nchar(
            text_chr
          )
        
      }
      
      item_text_chr <-
        
        substr(
          
          text_chr,
          
          locs_mtx[
            i,
            2
          ] + 1,
          
          item_end_int
          
        )
      
      if (
        
        i ==
        nrow(
          locs_mtx
        )
        
      ) {
        
        post_item_text_chr <-
          
          stringr::str_squish(
            
            item_text_chr
            
          )
        
      }
      
      outp_ls[[i]] <-
        
        tibble::tibble(
          
          item_nbr_chr =
            item_nbr_chr,
          
          item_seq_int =
            i,
          
          item_text_chr =
            stringr::str_squish(
              item_text_chr
            ),
          
          pre_item_text_chr =
            pre_item_text_chr,
          
          post_item_text_chr =
            ifelse(
              i ==
                nrow(
                  locs_mtx
                ),
              post_item_text_chr,
              NA_character_
            )
          
        )
      
    }
    
    dplyr::bind_rows(
      outp_ls
    )
    
  }
  
  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .original_text_chr =
        
        as.character(
          !!source_col
        )
      
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .items_ls = list(
        
        split_numbered_items(
          
          as.character(
            !!source_col
          )
          
        )
        
      )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    tidyr::unnest(
      .items_ls
    ) %>%
    
    dplyr::mutate(
      
      !!item_nbr_col :=
        item_nbr_chr,
      
      !!item_seq_col :=
        item_seq_int,
      
      !!item_text_col :=
        item_text_chr,
      
      !!pre_item_text_col :=
        pre_item_text_chr,
      
      !!post_item_text_col :=
        post_item_text_chr
      
    )
  
  if (!is.null(
    original_text_col
  )) {
    
    outp_tb <-
      
      outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          
          .original_text_chr
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      
      -tidyselect::any_of(
        c(
          "item_nbr_chr",
          "item_seq_int",
          "item_text_chr",
          "pre_item_text_chr",
          "post_item_text_chr",
          ".original_text_chr"
        )
      )
      
    )
  
}
transform_to_expand_perspectives <- function(
    .data,
    source_col,
    perspective_patterns_ls,
    perspective_col = "Result_Perspective") {
  
  source_col <- rlang::ensym(source_col)
  perspective_col <- rlang::ensym(perspective_col)
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .perspective_blocks =
        
        list(
          
          get_perspective_blocks(
            
            text_chr =
              as.character(
                !!source_col
              ),
            
            perspective_patterns_ls =
              perspective_patterns_ls
            
          )
          
        )
      
    ) %>%
    
    tidyr::unnest(
      .perspective_blocks
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::mutate(
      
      !!perspective_col :=
        .Perspective,
      
      !!source_col :=
        .Text
      
    ) %>%
    
    dplyr::select(
      
      -.Perspective,
      -.Text
      
    )
  
}
transform_to_expand_result_dimensions <- function(
    .data,
    source_col = Detected_Result_Dimensions,
    output_col = "Result_Dimension") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  
  .data %>%
    
    dplyr::mutate(
      
      .dimension_ls =
        
        stringr::str_split(
          
          as.character(
            !!source_col
          ),
          
          pattern =
            "\\s*;\\s*"
          
        )
      
    ) %>%
    
    tidyr::unnest(
      .dimension_ls
    ) %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        dplyr::na_if(
          .dimension_ls,
          "NA"
        )
      
    ) %>%
    
    dplyr::select(
      -.dimension_ls
    )
  
}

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
transform_to_expand_temporal_results <- function(
    .data,
    source_col,
    horizon_patterns_ls,
    horizon_col = "Time_Horizon",
    expanded_text_col = "Expanded_Dimension_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  horizon_col <- rlang::sym(
    horizon_col
  )
  
  expanded_text_col <- rlang::sym(
    expanded_text_col
  )
  
  tmp_tb <-
    
    .data %>%
    
    transform_to_extract_temporal_results(
      
      source_col =
        !!source_col,
      
      horizon_patterns_ls =
        horizon_patterns_ls,
      
      output_col =
        "Temporal_Results"
      
    ) %>%
    
    tidyr::unnest(
      Temporal_Results
    )
  
  tmp_tb %>%
    
    dplyr::mutate(
      
      Temporal_Result_Text =
        
        stringr::str_remove(
          Temporal_Result_Text,
          ";$"
        ),
      
      Temporal_Result_Text =
        
        get_clean_temporal_segment(
          Temporal_Result_Text
        )
      
    ) %>%
    
    dplyr::rename(
      
      !!horizon_col :=
        Time_Horizon,
      
      !!expanded_text_col :=
        Temporal_Result_Text
      
    )
  
}

transform_to_expand_unnumbered_perspectives <- function( # Could this be more general (e.g., pass a perspectives fn if req, etc)
    .data,
    source_col,
    variants_ls,
    perspective_col = "Perspective",
    perspective_text_col = NULL) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  perspective_col <- rlang::sym(
    perspective_col
  )
  
  if (!is.null(
    perspective_text_col
  )) {
    
    perspective_text_col <- rlang::sym(
      perspective_text_col
    )
    
  }
  
  extract_blocks <- function(
    text_chr,
    variants_ls) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          perspective_chr =
            NA_character_,
          
          perspective_text_chr =
            NA_character_
          
        )
        
      )
      
    }
    
    matches_tb <- purrr::imap_dfr(
      
      variants_ls,
      
      function(
    patterns_chr,
    perspective_chr
      ) {
        
        purrr::map_dfr(
          
          patterns_chr,
          
          function(pattern_chr) {
            
            locs_mtx <-
              
              stringr::str_locate_all(
                
                string =
                  stringr::str_to_lower(
                    text_chr
                  ),
                
                pattern =
                  stringr::fixed(
                    stringr::str_to_lower(
                      pattern_chr
                    )
                  )
                
              )[[1]]
            
            if (
              nrow(
                locs_mtx
              ) == 0
            ) {
              
              return(
                tibble::tibble()
              )
              
            }
            
            tibble::tibble(
              
              perspective_chr =
                perspective_chr,
              
              pattern_chr =
                pattern_chr,
              
              start_int =
                locs_mtx[,1],
              
              end_int =
                locs_mtx[,2]
              
            )
            
          }
          
        )
        
      }
    
    )
    
    if (
      nrow(
        matches_tb
      ) == 0
    ) {
      
      return(
        
        tibble::tibble(
          
          perspective_chr =
            NA_character_,
          
          perspective_text_chr =
            text_chr
          
        )
        
      )
      
    }
    
    matches_tb <- matches_tb %>%
      
      dplyr::mutate(
        
        width_int =
          end_int -
          start_int
        
      ) %>%
      
      dplyr::group_by(
        start_int
      ) %>%
      
      dplyr::slice_max(
        width_int,
        n = 1,
        with_ties = FALSE
      ) %>%
      
      dplyr::ungroup() %>%
      
      dplyr::arrange(
        start_int
      )
    
    out_ls <- vector(
      "list",
      nrow(matches_tb)
    )
    
    for (
      
      i in seq_len(
        nrow(matches_tb)
      )
      
    ) {
      
      start_pos <-
        matches_tb$end_int[i] + 1
      
      end_pos <-
        
        if (
          i < nrow(matches_tb)
        ) {
          
          matches_tb$
            start_int[
              i + 1
            ] - 1
          
        } else {
          
          nchar(
            text_chr
          )
          
        }
      
      out_ls[[i]] <-
        
        tibble::tibble(
          
          perspective_chr =
            
            matches_tb$
            perspective_chr[
              i
            ],
          
          perspective_text_chr =
            
            stringr::str_squish(
              
              substr(
                
                text_chr,
                
                start_pos,
                
                end_pos
                
              )
              
            )
          
        )
      
    }
    
    dplyr::bind_rows(
      out_ls
    )
    
  }
  
  numbered_tb <- .data %>%
    
    dplyr::filter(
      !is.na(
        CE_Item_Nbr
      )
    )
  
  unnumbered_tb <- .data %>%
    
    dplyr::filter(
      is.na(
        CE_Item_Nbr
      )
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .perspectives_ls = list(
        
        extract_blocks(
          
          as.character(
            !!source_col
          ),
          
          variants_ls
          
        )
        
      )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    tidyr::unnest(
      .perspectives_ls
    ) %>%
    
    dplyr::mutate(
      
      !!perspective_col :=
        
        dplyr::coalesce(
          
          .data[[rlang::as_string(
            perspective_col
          )]],
          
          perspective_chr
          
        )
      
    )
  
  if (
    
    !is.null(
      perspective_text_col
    )
    
  ) {
    
    unnumbered_tb <-
      
      unnumbered_tb %>%
      
      dplyr::mutate(
        
        !!perspective_text_col :=
          
          perspective_text_chr
        
      )
    
  } else {
    
    unnumbered_tb <-
      
      unnumbered_tb %>%
      
      dplyr::mutate(
        
        !!source_col :=
          
          perspective_text_chr
        
      )
    
  }
  
  dplyr::bind_rows(
    
    numbered_tb,
    
    unnumbered_tb
    
  ) %>%
    
    dplyr::select(
      
      -tidyselect::any_of(
        c(
          "perspective_chr",
          "perspective_text_chr",
          ".perspectives_ls"
        )
      )
      
    )
  
}

transform_to_extract_categorical_results <- function(
    .data,
    source_col,
    category_patterns_ls,
    output_col = "Categorical_Results") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  extract_categories <- function(
    text_chr,
    category_patterns_ls) {
    
    if (
      is.na(text_chr)
    ) {
      
      return(
        
        tibble::tibble(
          
          Category_Type =
            NA_character_,
          
          Category_Label =
            NA_character_,
          
          Categorical_Result_Text =
            NA_character_
          
        )
        
      )
      
    }
    
    results_ls <- list()
    
    for (
      category_type_chr in names(
        category_patterns_ls
      )
    ) {
      
      labels_chr <-
        
        category_patterns_ls[[category_type_chr]]
      
      for (
        label_chr in labels_chr
      ) {
        
        pattern_chr <-
          
          paste0(
            "(Dominant|Dominated|\\$[0-9,]+(?:\\.[0-9]+)?)\\s*\\(",
            label_chr,
            "\\)"
          )
        
        hit_chr <-
          
          stringr::str_match(
            
            text_chr,
            
            stringr::regex(
              pattern_chr,
              ignore_case = TRUE
            )
            
          )[, 2]
        
        if (
          !is.na(hit_chr)
        ) {
          
          results_ls <-
            
            c(
              
              results_ls,
              
              list(
                
                tibble::tibble(
                  
                  Category_Type =
                    category_type_chr,
                  
                  Category_Label =
                    label_chr,
                  
                  Categorical_Result_Text =
                    hit_chr
                  
                )
                
              )
              
            )
          
        }
        
      }
      
    }
    
    if (
      length(
        results_ls
      ) == 0
    ) {
      
      return(
        
        tibble::tibble(
          
          Category_Type =
            NA_character_,
          
          Category_Label =
            NA_character_,
          
          Categorical_Result_Text =
            text_chr
          
        )
        
      )
      
    }
    
    dplyr::bind_rows(
      results_ls
    )
    
  }
  
  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map(
          
          !!source_col,
          
          ~ extract_categories(
            .x,
            category_patterns_ls
          )
          
        )
      
    )
  
}
transform_to_extract_ce_perspective <- function(
    .data,
    source_col,
    variants_ls,
    perspective_col = "Perspective",
    original_text_col = NULL,
    matched_pattern_col = NULL) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  perspective_col <- rlang::sym(
    perspective_col
  )
  
  perspective_col_chr <-
    
    rlang::as_string(
      perspective_col
    )
  
  if (!is.null(
    original_text_col
  )) {
    
    original_text_col <- rlang::sym(
      original_text_col
    )
    
  }
  
  if (!is.null(
    matched_pattern_col
  )) {
    
    matched_pattern_col <- rlang::sym(
      matched_pattern_col
    )
    
  }
  
  existing_perspective_chr <-
    
    if (
      perspective_col_chr %in%
      names(.data)
    ) {
      
      as.character(
        .data[[perspective_col_chr]]
      )
      
    } else {
      
      rep(
        NA_character_,
        nrow(.data)
      )
      
    }
  
  outp_tb <- .data %>%
    
    dplyr::mutate(
      
      .working_chr =
        
        as.character(
          !!source_col
        ),
      
      .perspective_chr =
        
        existing_perspective_chr,
      
      .matched_pattern_chr =
        
        NA_character_
      
    )
  
  for (
    perspective_chr in
    names(
      variants_ls
    )
  ) {
    
    for (
      pattern_chr in
      variants_ls[[perspective_chr]]
    ) {
      
      matched_lgl <-
        
        is.na(
          outp_tb$.perspective_chr
        ) &
        
        stringr::str_detect(
          
          string =
            
            stringr::str_to_lower(
              outp_tb$.working_chr
            ),
          
          pattern =
            
            stringr::fixed(
              
              stringr::str_to_lower(
                pattern_chr
              )
              
            )
          
        )
      
      outp_tb <-
        
        outp_tb %>%
        
        dplyr::mutate(
          
          .perspective_chr =
            
            dplyr::if_else(
              
              matched_lgl,
              
              perspective_chr,
              
              .perspective_chr
              
            ),
          
          .matched_pattern_chr =
            
            dplyr::if_else(
              
              matched_lgl,
              
              pattern_chr,
              
              .matched_pattern_chr
              
            )
          
        )
      
    }
    
  }
  
  if (!is.null(
    original_text_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!original_text_col :=
          
          .working_chr
        
      )
    
  }
  
  outp_tb <- outp_tb %>%
    
    dplyr::mutate(
      
      !!source_col :=
        
        purrr::map2_chr(
          
          .working_chr,
          
          .matched_pattern_chr,
          
          function(
    text_chr,
    pattern_chr
          ) {
            
            if (
              !is.na(
                pattern_chr
              )
            ) {
              
              text_chr <-
                
                stringr::str_remove(
                  
                  string =
                    
                    stringr::str_trim(
                      text_chr
                    ),
                  
                  pattern =
                    
                    stringr::fixed(
                      
                      pattern_chr,
                      
                      ignore_case = TRUE
                      
                    )
                  
                )
              
            }
            
            stringr::str_squish(
              text_chr
            )
            
          }
    
        ),
    
    !!perspective_col :=
      
      .perspective_chr
    
    )
  
  if (!is.null(
    matched_pattern_col
  )) {
    
    outp_tb <- outp_tb %>%
      
      dplyr::mutate(
        
        !!matched_pattern_col :=
          
          .matched_pattern_chr
        
      )
    
  }
  
  outp_tb %>%
    
    dplyr::select(
      
      -.working_chr,
      -.perspective_chr,
      -.matched_pattern_chr
      
    )
  
}
transform_to_extract_ci_text <- function(
    .data,
    source_col,
    lower_col = "CI_Lower_Text",
    upper_col = "CI_Upper_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  lower_col <- rlang::sym(
    lower_col
  )
  
  upper_col <- rlang::sym(
    upper_col
  )
  

  ci_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!source_col
      ),
      
      get_confidence_interval
      
    )
  
  .data %>%
    
    dplyr::mutate(
      
      !!lower_col :=
        
        purrr::map_chr(
          ci_ls,
          "lower"
        ),
      
      !!upper_col :=
        
        purrr::map_chr(
          ci_ls,
          "upper"
        )
      
    )
  
}

transform_to_extract_ci_values <- function(
    .data,
    lower_text_col = "CI_Lower_Text",
    upper_text_col = "CI_Upper_Text") {
  
  lower_text_col <- rlang::ensym(
    lower_text_col
  )
  
  upper_text_col <- rlang::ensym(
    upper_text_col
  )
  
  lower_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!lower_text_col
      ),
      
      get_numeric_result
      
    )
  
  upper_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!upper_text_col
      ),
      
      get_numeric_result
      
    )
  
  .data %>%
    
    dplyr::mutate(
      
      CI_Lower_Status =
        
        purrr::map_chr(
          lower_ls,
          "status"
        ),
      
      CI_Lower_Value =
        
        purrr::map_dbl(
          lower_ls,
          "value"
        ),
      
      CI_Lower_Value_Scale =
        
        purrr::map_chr(
          lower_ls,
          "scale"
        ),
      
      CI_Upper_Status =
        
        purrr::map_chr(
          upper_ls,
          "status"
        ),
      
      CI_Upper_Value =
        
        purrr::map_dbl(
          upper_ls,
          "value"
        ),
      
      CI_Upper_Value_Scale =
        
        purrr::map_chr(
          upper_ls,
          "scale"
        )
      
    )
  
}
transform_to_extract_costs <- function(
    .data,
    source_col,
    cost_type_patterns_ls,
    cost_terminator_patterns_chr,
    cost_direction_patterns_ls,
    scale_multipliers_dbl
) {
  source_col <- rlang::ensym(source_col)
  
  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Cost_Blocks = list(
        get_cost_blocks(
          text_chr = as.character(!!source_col),
          cost_type_patterns_ls = cost_type_patterns_ls,
          cost_terminator_patterns_chr = cost_terminator_patterns_chr
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(Cost_Blocks) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Cost_Details = list(
        get_cost_details(
          cost_text_chr = Cost_Text,
          cost_direction_patterns_ls = cost_direction_patterns_ls,
          scale_multipliers_dbl = scale_multipliers_dbl
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(Cost_Details) %>%
    dplyr::mutate(
      Is_Cost_Ratio = validate_is_cost_ratio(Cost_Text)
    ) %>%
    dplyr::filter(!Is_Cost_Ratio) %>%
    dplyr::select(-Is_Cost_Ratio)
}
transform_to_extract_dimension_text <- function(
    
  .data,
  
  source_col,
  
  result_dimension_patterns_ls,
  
  dimension_col = "Result_Dimension",
  
  detected_dimensions_col =
    "Detected_Result_Dimensions",
  
  dimension_separator_patterns_chr = c(
    
    "\\s+and\\s+",
    
    "\\s*&\\s*",
    
    "\\s*;\\s*"
    
  ),
  
  output_col = "Dimension_Specific_Text",
  
  result_status_patterns_ls = NULL
  
) {
  
  source_col <-
    rlang::ensym(
      source_col
    )
  
  dimension_col <-
    rlang::ensym(
      dimension_col
    )
  
  detected_dimensions_col <-
    rlang::ensym(
      detected_dimensions_col
    )
  
  output_col <-
    rlang::ensym(
      output_col
    )
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        get_dimension_text(
          
          statistic_text_chr =
            as.character(
              !!source_col
            ),
          
          dimension_chr =
            as.character(
              !!dimension_col
            ),
          
          detected_dimensions_chr =
            as.character(
              !!detected_dimensions_col
            ),
          
          dimension_separator_patterns_chr =
            dimension_separator_patterns_chr,
          
          result_dimension_patterns_ls =
            result_dimension_patterns_ls,
          
          result_status_patterns_ls =
            result_status_patterns_ls
          
        )
      
    ) %>%
    
    dplyr::ungroup()
  
}
transform_to_extract_point_estimate_text <- function(
    .data,
    source_col,
    output_col = "Point_Estimate_Text") {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  
  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        vapply(
          
          as.character(
            !!source_col
          ),
          
          get_point_estimate,
          
          character(1)
          
        )
      
    )
  
}
transform_to_extract_result_dimensions <- function(
    .data,
    source_cols,
    result_dimension_patterns_ls,
    output_col = "Detected_Result_Dimensions") {
  
  output_col <- rlang::sym(
    output_col
  )
  
  source_cols_chr <-
    
    vapply(
      
      source_cols,
      
      rlang::as_name,
      
      character(1)
      
    )
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      .all_text_chr =
        
        paste(
          
          dplyr::c_across(
            dplyr::all_of(
              source_cols_chr
            )
          ),
          
          collapse = " "
          
        ),
      
      !!output_col :=
        
        get_detected_dimensions(
          
          text_chr =
            .all_text_chr,
          
          result_dimension_patterns_ls =
            result_dimension_patterns_ls
          
        )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::select(
      -.all_text_chr
    )
  
}
transform_to_extract_result_status <- function(
    .data,
    source_col,
    output_col = "Result_Status",
    result_status_patterns_ls = list(
      Dominated = c(
        "dominated"
      ),
      Dominant = c(
        "dominant"
      ),
      Similar = c(
        "no significant difference",
        "no significant differences",
        "non-inferior",
        "noninferior",
        "equivalent",
        "equivalence"
      )
    ),
    numeric_patterns_chr = c(
      "\\$\\s*[0-9]",
      "[-−]?[0-9]+(?:\\.[0-9]+)?"
    )
) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  

  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map_chr(
          
          !!source_col,
          
          ~ get_result_status(
            
            text_chr = .x,
            
            result_status_patterns_ls =
              result_status_patterns_ls,
            
            numeric_patterns_chr =
              numeric_patterns_chr
            
          )
          
        )
      
    )
  
}
transform_to_extract_result_value <- function(
    .data,
    source_col,
    status_col = "Result_Status",
    output_col = "Result_Value",
    scale_col = "Result_Value_Scale"
) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  status_col <- rlang::ensym(
    status_col
  )
  
  output_col <- rlang::sym(
    output_col
  )
  
  scale_col <- rlang::sym(
    scale_col
  )
  
  values_ls <-
    
    purrr::map(
      
      dplyr::pull(
        .data,
        !!source_col
      ),
      
      get_numeric_result
      
    )
  
  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map_dbl(
          values_ls,
          "value"
        ),
      
      !!scale_col :=
        
        purrr::map_chr(
          values_ls,
          "scale"
        )
      
    )
  
}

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
transform_to_extract_temporal_results <- function(
    .data,
    source_col,
    horizon_patterns_ls,
    output_col = "Temporal_Results") {
  
  source_col <- rlang::ensym(
    source_col
  )
  

  
  .data %>%
    
    dplyr::mutate(
      
      !!output_col :=
        
        purrr::map(
          
          !!source_col,
          
          ~ get_temporal_results(
            .x,
            horizon_patterns_ls = horizon_patterns_ls
          )
          
        )
      
    )
  
}

transform_to_extract_trailing_text <- function(
    .data,
    source_col,
    trailing_text_col = "CE_Trailing_Text",
    section_patterns_chr =
      c(
        "Incremental NMB:",
        "ICER - ",
        "ICER:",
        "ROI:",
        "INMB"
      )) {
  
  source_col <- rlang::ensym(
    source_col
  )
  
  trailing_text_col <- rlang::sym(
    trailing_text_col
  )
  
  outp_tb <- .data
  
  outp_tb[[rlang::as_string(
    trailing_text_col
  )]] <- NA_character_
  
  for (
    
    i in seq_len(
      nrow(outp_tb)
    )
    
  ) {
    
    txt_chr <-
      
      outp_tb[[rlang::as_string(
        source_col
      )]][i]
    
    if (
      is.na(txt_chr)
    ) {
      
      next
    }
    
    locs_int <- integer()
    
    for (
      pattern_chr in
      section_patterns_chr
    ) {
      
      loc_int <-
        
        stringr::str_locate(
          txt_chr,
          stringr::fixed(
            pattern_chr
          )
        )[1]
      
      if (
        !is.na(loc_int)
      ) {
        
        locs_int <-
          c(
            locs_int,
            loc_int
          )
        
      }
      
    }
    
    if (
      length(
        locs_int
      ) == 0
    ) {
      
      next
    }
    
    split_int <-
      min(
        locs_int
      )
    
    if (
      split_int < 25
    ) {
      
      next
    }
    
    outp_tb[[rlang::as_string(
      trailing_text_col
    )]][i] <-
      
      stringr::str_squish(
        
        substr(
          
          txt_chr,
          
          split_int,
          
          nchar(
            txt_chr
          )
          
        )
        
      )
    
    outp_tb[[rlang::as_string(
      source_col
    )]][i] <-
      
      stringr::str_squish(
        
        substr(
          
          txt_chr,
          
          1,
          
          split_int - 1
          
        )
        
      )
    
  }
  
  outp_tb
  
}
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
transform_to_fill_statistic_type <- function(
    .data,
    statistic_col = "Statistic_Type",
    source_col = CE_Pre_Item_Text) {
  
  statistic_col <- rlang::sym(
    statistic_col
  )
  
  source_col <- rlang::ensym(
    source_col
  )
  
  .data %>%
    
    dplyr::mutate(
      
      !!statistic_col :=
        
        dplyr::case_when(
          
          !is.na(
            !!statistic_col
          ) ~
            
            as.character(
              !!statistic_col
            ),
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "ICER",
              ignore_case = TRUE
            )
            
          ) ~
            
            "ICER",
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "\\bROI\\b",
              ignore_case = TRUE
            )
            
          ) ~
            
            "ROI",
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "\\bINMB\\b",
              ignore_case = TRUE
            )
            
          ) ~
            
            "INMB",
          
          stringr::str_detect(
            
            as.character(
              !!source_col
            ),
            
            stringr::regex(
              "\\bNMB\\b",
              ignore_case = TRUE
            )
            
          ) ~
            
            "NMB",
          
          TRUE ~
            
            NA_character_
          
        )
      
    )
  
}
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
transform_to_flag_complex_results <- function(
    .data,
    result_dimensions_col = "Detected_Result_Dimensions",
    dimension_text_col = "Dimension_Text",
    multi_dimension_patterns_chr = c(
      "QALY; DALY",
      "QALY; PSP",
      "QALY; RELAPSE",
      "DALY; MDE_DAY"
    ),
    horizon_patterns_ls = list(
      `3-month` = c(
        "3-month",
        "3 month"
      ),
      `6-month` = c(
        "6mth",
        "6-month",
        "6 month"
      ),
      `1-year` = c(
        "1 year",
        "1-year",
        "1yr",
        "1 yr"
      ),
      `31-year` = c(
        "31 year",
        "31-year"
      )
    ),
    subgroup_patterns_ls = list(
      Distress = c(
        "high distress",
        "low distress"
      )
    )
) {
  
  result_dimensions_col <-
    rlang::ensym(
      result_dimensions_col
    )
  
  dimension_text_col <-
    rlang::ensym(
      dimension_text_col
    )
  
  horizon_patterns_chr <-
    
    unique(
      
      unlist(
        horizon_patterns_ls,
        use.names = FALSE
      )
      
    )
  
  subgroup_patterns_chr <-
    
    unique(
      
      unlist(
        subgroup_patterns_ls,
        use.names = FALSE
      )
      
    )
  
  horizon_regex_chr <-
    
    paste(
      horizon_patterns_chr,
      collapse = "|"
    )
  
  subgroup_regex_chr <-
    
    paste(
      subgroup_patterns_chr,
      collapse = "|"
    )
  
  .data %>%
    
    dplyr::mutate(
      
      Multi_Dimension_Result =
        
        as.character(
          !!result_dimensions_col
        ) %in%
        
        multi_dimension_patterns_chr,
      
      Has_Multiple_Horizons =
        
        dplyr::coalesce(
          
          stringr::str_count(
            
            stringr::str_to_lower(
              
              as.character(
                !!dimension_text_col
              )
              
            ),
            
            stringr::regex(
              horizon_regex_chr,
              ignore_case = TRUE
            )
            
          ) > 1,
          
          FALSE
          
        ),
      
      Needs_Horizon_Expansion =
        
        Has_Multiple_Horizons,
      
      Needs_Subgroup_Expansion =
        
        dplyr::coalesce(
          
          stringr::str_count(
            
            stringr::str_to_lower(
              
              as.character(
                !!dimension_text_col
              )
              
            ),
            
            stringr::regex(
              subgroup_regex_chr,
              ignore_case = TRUE
            )
            
          ) > 1,
          
          FALSE
          
        )
      
    )
  
}
transform_to_normalize_metric_boundary <- function(
    status_chr,
    metric_role_chr = c("cost", "outcome")
) {
  metric_role_chr <- match.arg(metric_role_chr)
  low_chr <- stringr::str_to_lower(dplyr::coalesce(status_chr, ""))
  
  if (metric_role_chr == "cost") {
    return(dplyr::case_when(
      low_chr %in% c("cost saving", "cost-saving") ~ "Cost saving",
      low_chr %in% c("cost increasing", "cost-increasing") ~ "Cost increasing",
      status_chr == "Numeric" ~ "Numeric",
      TRUE ~ NA_character_
    ))
  }
  
  dplyr::case_when(
    low_chr %in% c("superior") ~ "Superior",
    low_chr %in% c("inferior") ~ "Inferior",
    status_chr == "Numeric" ~ "Numeric",
    TRUE ~ NA_character_
  )
}
transform_to_normalize_time_horizons <- function(
    .data,
    source_col = "Time_Horizon",
    horizon_patterns_ls) {
  
  source_col <- rlang::ensym(
    source_col
  )
  

  .data %>%
    
    dplyr::mutate(
      
      !!source_col :=
        
        purrr::map_chr(
          
          !!source_col,
          
          ~ get_normalized_horizon(
            .x,
            horizon_patterns_ls
          )
          
        )
      
    )
  
}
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
transform_to_resolved_perspectives <- function(
    .data,
    result_perspective_col = "Result_Perspective",
    study_perspective_col = "Study_Perspective",
    perspective_normalization_ls
) {
  res_sym   <- rlang::sym(result_perspective_col)
  study_sym <- rlang::sym(study_perspective_col)
  
  .data %>%
    dplyr::mutate(
      .study_persp_ls = purrr::map(
        as.character(!!study_sym),
        ~ get_study_perspective_blocks(
          perspective_chr = .x,
          perspective_normalization_ls = perspective_normalization_ls
        )$Expanded_Perspective
      ),
      .n_study_persp_int = purrr::map_int(.study_persp_ls, length),
      Final_Perspective = dplyr::case_when(
        !is.na(!!res_sym) & !!res_sym != "" ~ as.character(!!res_sym),
        .n_study_persp_int == 1L            ~ purrr::map_chr(.study_persp_ls, 1),
        .n_study_persp_int > 1L             ~ "Unspecified_Multi_Perspective",
        TRUE                                ~ NA_character_
      )
    ) %>%
    dplyr::select(-.study_persp_ls, -.n_study_persp_int)
}
transform_to_scaled_final_results <- function(
    .data,
    scale_multipliers_dbl
) {
  .data %>%
    dplyr::mutate(
      Final_Result_Status = dplyr::coalesce(
        Expanded_Result_Status,
        Categorical_Result_Status,
        Result_Status
      ),
      Final_Result_Value_Raw = dplyr::coalesce(
        Expanded_Result_Value,
        Categorical_Result_Value,
        Result_Value
      ),
      Final_Result_Value_Scale = dplyr::coalesce(
        Expanded_Result_Value_Scale,
        Categorical_Result_Value_Scale,
        Result_Value_Scale
      ),
      Final_Result_Value = make_scaled_numeric_values(
        values_dbl = Final_Result_Value_Raw,
        scales_chr = Final_Result_Value_Scale,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      CI_Lower_Value_Adjusted = make_scaled_numeric_values(
        values_dbl = CI_Lower_Value,
        scales_chr = CI_Lower_Value_Scale,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      CI_Upper_Value_Adjusted = make_scaled_numeric_values(
        values_dbl = CI_Upper_Value,
        scales_chr = CI_Upper_Value_Scale,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      Final_Result_Text = dplyr::coalesce(
        Expanded_Dimension_Text,
        Categorical_Result_Text,
        Point_Estimate_Text
      )
    )
}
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
transform_with_he_qa_overrides <- function(master_ci_tb, overrides_tb) {
  if (is.null(overrides_tb) || nrow(overrides_tb) == 0L) return(master_ci_tb)
  
  out_tb <- master_ci_tb
  has_comp_col <- "Final_Comparator" %in% names(overrides_tb)
  
  for (i in seq_len(nrow(overrides_tb))) {
    ov <- overrides_tb[i, ]
    
    int_match_lgl <- if (is.na(ov$Final_Intervention)) {
      rep(TRUE, nrow(out_tb))
    } else if (stringr::str_starts(ov$Final_Intervention, "contains:")) {
      pat <- stringr::str_remove(ov$Final_Intervention, "^contains:")
      stringr::str_detect(dplyr::coalesce(out_tb$Final_Intervention, ""), stringr::fixed(pat))
    } else {
      dplyr::coalesce(out_tb$Final_Intervention, "") == ov$Final_Intervention
    }
    
    comp_match_lgl <- if (!has_comp_col || is.na(ov$Final_Comparator)) {
      rep(TRUE, nrow(out_tb))
    } else if (stringr::str_starts(ov$Final_Comparator, "contains:")) {
      pat <- stringr::str_remove(ov$Final_Comparator, "^contains:")
      stringr::str_detect(dplyr::coalesce(out_tb$Final_Comparator, ""), stringr::fixed(pat))
    } else {
      dplyr::coalesce(out_tb$Final_Comparator, "") == ov$Final_Comparator
    }
    
    idx <- which(
      out_tb$Paper_id == as.character(ov$Paper_id) &
        (is.na(ov$Perspective) | dplyr::coalesce(out_tb$Perspective, "") == ov$Perspective) &
        (is.na(ov$Time_Horizon) | dplyr::coalesce(out_tb$Time_Horizon, "") == ov$Time_Horizon) &
        (is.na(ov$Outcome_Measure) | dplyr::coalesce(out_tb$Outcome_Measure, "") == ov$Outcome_Measure) &
        int_match_lgl &
        comp_match_lgl
    )
    
    if (length(idx) == 0L) next
    fld <- as.character(ov$Field_Name)
    if (!fld %in% names(out_tb)) next
    
    if (is.numeric(out_tb[[fld]])) {
      out_tb[[fld]][idx] <- as.numeric(ov$Override_Value)
    } else {
      out_tb[[fld]][idx] <- as.character(ov$Override_Value)
    }
  }
  
  out_tb
}
update_to_normalized_list <- function(
    patterns_ls
) {
  
  purrr::map(
    
    patterns_ls,
    
    function(patterns_chr) {
      
      patterns_chr %>%
        
        unique() %>%
        
        .[
          
          order(
            nchar(.),
            decreasing = TRUE
          )
          
        ]
      
    }
    
  )
  
}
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
validate_is_cost_ratio <- function(
    text_chr
) {
  
  stringr::str_detect(
    
    stringr::str_to_lower(
      text_chr
    ),
    
    "cost\\s+per|per\\s+qaly|per\\s+daly|per\\s+mde|per\\s+relapse|per\\s+point"
    
  )
  
}
validate_is_outcome_ratio <- function(
    text_chr,
    outcome_ratio_patterns_chr
) {
  
  pattern_chr <-
    
    paste(
      
      outcome_ratio_patterns_chr,
      
      collapse = "|"
      
    )
  
  stringr::str_detect(
    
    stringr::str_to_lower(
      text_chr
    ),
    
    pattern_chr
    
  )
  
}

validate_logical_flags <- function(
    x,
    flag_name_chr
) {
  
  if (
    any(
      is.na(x)
    )
  ) {
    
    stop(
      paste(
        flag_name_chr,
        "contains NA values."
      ),
      call. = FALSE
    )
    
  }
  
}
validate_master_table <- function(
    master_tb,
    grain_cols_chr
) {
  n_dups_int <- master_tb %>%
    dplyr::count(dplyr::across(dplyr::all_of(grain_cols_chr))) %>%
    dplyr::filter(n > 1) %>%
    nrow()
  
  n_self_loops_int <- master_tb %>%
    dplyr::filter(
      !is.na(Final_Comparator) &
        Final_Intervention == Final_Comparator
    ) %>%
    nrow()
  
  n_ci_inverted_int <- master_tb %>%
    dplyr::filter(
      !is.na(CE_CI_Lower) &
        !is.na(CE_CI_Upper) &
        CE_CI_Lower > CE_CI_Upper
    ) %>%
    nrow()
  
  # Plausibility warnings (suspicious, not strictly impossible)
  n_cost_shared_int <- master_tb %>%
    dplyr::filter(!is.na(Incremental_Cost)) %>%
    dplyr::group_by(Paper_id, Incremental_Cost) %>%
    dplyr::filter(
      dplyr::n_distinct(Perspective) > 1 |
        dplyr::n_distinct(Time_Horizon) > 1
    ) %>%
    nrow()
  
  n_outcome_shared_int <- master_tb %>%
    dplyr::filter(!is.na(Incremental_Outcome)) %>%
    dplyr::group_by(Paper_id, Outcome_Measure, Incremental_Outcome) %>%
    dplyr::filter(
      dplyr::n_distinct(paste(Final_Intervention, Final_Comparator)) > 1 |
        dplyr::n_distinct(Time_Horizon) > 1
    ) %>%
    nrow()
  
  n_icer_persp_clone_int <- master_tb %>%
    dplyr::filter(!is.na(Cost_Effectiveness_Value)) %>%
    dplyr::group_by(Paper_id, Statistic_Type, Cost_Effectiveness_Value) %>%
    dplyr::filter(dplyr::n_distinct(Perspective) > 1) %>%
    nrow()
  
  tibble::tribble(
    ~Check,                                         ~Severity, ~Count,
    "Duplicate Grain Keys",                         "Error",   n_dups_int,
    "Self-Loop Comparisons",                        "Error",   n_self_loops_int,
    "Inverted CIs (Low > High)",                    "Error",   n_ci_inverted_int,
    "Missing Quality",                              "Error",   sum(is.na(master_tb$Quality)),
    "Missing Perspective",                          "Error",   sum(is.na(master_tb$Perspective) | master_tb$Perspective == ""),
    "Shared Cost Across Perspective/Horizon",       "Warning", n_cost_shared_int,
    "Shared Outcome Across Comparison/Horizon",     "Warning", n_outcome_shared_int,
    "Identical CE Value Across Perspectives",       "Warning", n_icer_persp_clone_int
  )
}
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
validate_pipeline_regression <- function(
    final_normalized_tb,
    target_counts_int = c(132L,2L),
    target_papers_chr = c("511")
) {
  
  stopifnot(
    
    nrow(
      final_normalized_tb
    ) == target_counts_int[1]
    
  )
  
  stopifnot(
    
    sum(
      is.na(
        final_normalized_tb$
          Statistic_Type
      )
    ) == target_counts_int[2]
    
  )
  
  stopifnot(
    
    all(
      
      final_normalized_tb %>%
        
        dplyr::filter(
          Paper_id %in% target_papers_chr
        ) %>%
        
        dplyr::pull(
          Final_Result_Status
        ) == "Dominant"
      
    )
    
  )
  
}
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