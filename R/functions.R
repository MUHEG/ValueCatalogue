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
get_cost_details <- function(
    cost_text_chr
) {
  
  parsed_ls <-
    
    get_numeric_result(
      cost_text_chr
    )
  
  tibble::tibble(
    
    Cost_Status =
      parsed_ls$status,
    
    Cost_Value =
      parsed_ls$value,
    
    Cost_Scale =
      parsed_ls$scale
    
  )
  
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
# transform_to_expand_secondary_statistic_blocks <- function(
#     
#   .data,
#   
#   statistic_context_col =
#     "CE_Pre_Item_Text",
#   
#   secondary_context_col =
#     "CE_Trailing_Text"
#   
# ) {
#   
#   statistic_context_col <-
#     rlang::ensym(
#       statistic_context_col
#     )
#   
#   secondary_context_col <-
#     rlang::ensym(
#       secondary_context_col
#     )
#   
#   primary_tb <-
#     
#     .data
#   
#   secondary_tb <-
#     
#     .data %>%
#     
#     dplyr::filter(
#       
#       !is.na(
#         !!secondary_context_col
#       )
#       
#     ) %>%
#     
#     dplyr::mutate(
#       
#       !!statistic_context_col :=
#         
#         !!secondary_context_col
#       
#     )
#   
#   dplyr::bind_rows(
#     
#     primary_tb,
#     
#     secondary_tb
#     
#   )
#   
# }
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
    cost_terminator_patterns_chr
) {
  
  source_col <-
    rlang::ensym(
      source_col
    )
  
  .data %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      Cost_Blocks =
        
        list(
          
          get_cost_blocks(
            
            text_chr =
              
              as.character(
                !!source_col
              ),
            
            cost_type_patterns_ls =
              cost_type_patterns_ls,
            
            cost_terminator_patterns_chr =
              cost_terminator_patterns_chr
            
          )
          
        )
      
    ) %>%
    
    tidyr::unnest(
      Cost_Blocks
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      Cost_Details =
        
        list(
          
          get_cost_details(
            Cost_Text
          )
          
        )
      
    ) %>%
    
    tidyr::unnest(
      Cost_Details
    ) %>%
    
    dplyr::mutate(
      
      Is_Cost_Ratio =
        
        validate_is_cost_ratio(
          Cost_Text
        )
      
    ) %>%
    
    dplyr::filter(
      !Is_Cost_Ratio
    ) %>%
    
    dplyr::select(
      
      -Is_Cost_Ratio
      
    )
  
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