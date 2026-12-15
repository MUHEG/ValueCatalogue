# ==============================================================================
# 1. Updated PF Category Harmonizer (Includes Effectiveness & Nomination Aliases)
# ==============================================================================

# ==============================================================================
# 2. Fixed Nominations Aggregation & Menu Integration Functions
# ==============================================================================


add_nominations_to_menu_tb <- function(base_menu_tb, nom_tb, exclude_med_neuro_1L_lgl = TRUE) {
  if (is.null(nom_tb) || !is.data.frame(nom_tb) || nrow(nom_tb) == 0L) {
    return(base_menu_tb)
  }
  
  existing_pf_cats_chr <- unique(base_menu_tb[["PF_Category"]])
  nom_dist_tb <- make_nominations_dist_tb(
    nom_tb                   = nom_tb,
    target_pf_cats_chr       = existing_pf_cats_chr,
    expand_pf_tokens_1L_lgl  = isTRUE(attr(base_menu_tb, "expanded_pf_cats")),
    exclude_med_neuro_1L_lgl = exclude_med_neuro_1L_lgl
  )
  
  cat("\n=== Nominations PF Category Harmonization Check ===\n")
  print(sort(unique(nom_dist_tb[["PF_Category"]])))
  unmatched_nom_pf_chr <- setdiff(sort(unique(nom_dist_tb[["PF_Category"]])), existing_pf_cats_chr)
  if (length(unmatched_nom_pf_chr) > 0L) {
    cat("Nomination PF Categories not yet in menu (will appear as new chapters):\n")
    print(unmatched_nom_pf_chr)
  }
  
  make_norm_join_cols <- function(df) {
    df %>%
      dplyr::mutate(
        .j_pf    = stringr::str_to_lower(stringr::str_squish(.data[["PF_Category"]])),
        .j_itype = stringr::str_to_lower(stringr::str_squish(.data[["Intervention_Type"]])),
        .j_dis   = stringr::str_to_lower(stringr::str_squish(.data[["Disorder"]])),
        .j_pop   = stringr::str_to_lower(stringr::str_squish(.data[["Population"]])),
        .j_sev   = stringr::str_to_lower(stringr::str_squish(.data[["Severity"]]))
      )
  }
  
  join_keys_chr <- c(".j_pf", ".j_itype", ".j_dis", ".j_pop", ".j_sev")
  
  menu_keyed_tb <- make_norm_join_cols(base_menu_tb)
  nom_keyed_tb  <- make_norm_join_cols(nom_dist_tb) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(join_keys_chr)), .keep_all = TRUE)
  
  nom_payload_tb <- nom_keyed_tb %>%
    dplyr::select(dplyr::all_of(join_keys_chr), "Nom_Total", "Nom_Interventions")
  
  # 1. Merge matching nominations into existing CE / Effectiveness strata
  merged_existing_tb <- menu_keyed_tb %>%
    dplyr::left_join(nom_payload_tb, by = join_keys_chr) %>%
    dplyr::mutate(
      .nom_n             = dplyr::coalesce(.data[["Nom_Total"]], 0L),
      Nominated          = dplyr::case_when(
        .data[[".nom_n"]] == 1L ~ "Yes",
        .data[[".nom_n"]] > 1L  ~ sprintf("Yes (%d)", .data[[".nom_n"]]),
        TRUE                    ~ .data[["Nominated"]]
      ),
      Specific_Interventions = dplyr::case_when(
        .data[[".nom_n"]] > 0L & !is.na(.data[["Specific_Interventions"]]) & .data[["Specific_Interventions"]] != "—" ~
          paste(.data[["Specific_Interventions"]], .data[["Nom_Interventions"]], sep = " || "),
        .data[[".nom_n"]] > 0L ~ .data[["Nom_Interventions"]],
        TRUE                   ~ .data[["Specific_Interventions"]]
      )
    ) %>%
    dplyr::select(-dplyr::all_of(c(join_keys_chr, "Nom_Total", ".nom_n", "Nom_Interventions")))
  
  # 2. Append nomination-only strata with missing ("—") CE and Effectiveness results
  nom_only_tb <- nom_keyed_tb %>%
    dplyr::anti_join(menu_keyed_tb, by = join_keys_chr) %>%
    dplyr::transmute(
      PF_Category            = .data[["PF_Category"]],
      Intervention_Type      = .data[["Intervention_Type"]],
      Intervention           = "Unspecified",
      Disorder               = .data[["Disorder"]],
      Severity               = .data[["Severity"]],
      Population             = .data[["Population"]],
      Aus_Papers             = 0L,
      Aus_Total              = 0L,
      Aus_CE_N               = 0L,
      Aus_Not_CE_N           = 0L,
      Aus_Unc_N              = 0L,
      Intl_Papers            = 0L,
      Intl_Total             = 0L,
      Intl_CE_N              = 0L,
      Intl_Not_CE_N          = 0L,
      Intl_Unc_N             = 0L,
      Nominated              = dplyr::if_else(.data[["Nom_Total"]] == 1L, "Yes", sprintf("Yes (%d)", .data[["Nom_Total"]])),
      Specific_Interventions = dplyr::coalesce(.data[["Nom_Interventions"]], "—"),
      Aus_Already_Assessed   = FALSE,
      Aus_CE_Str             = "—",
      Aus_Not_CE_Str         = "—",
      Aus_Unc_Str            = "—",
      Intl_CE_Str            = "—",
      Intl_Not_CE_Str        = "—",
      Intl_Unc_Str           = "—",
      Eff_Total              = 0L,
      Effective_Overall      = "—",
      Variation_Features     = "—",
      Evidence_Sources       = "—",
      In_CE_Dataset          = FALSE
    )
  
  combined_tb <- dplyr::bind_rows(merged_existing_tb, nom_only_tb) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )
  
  matched_existing_n <- menu_keyed_tb %>%
    dplyr::semi_join(nom_keyed_tb, by = join_keys_chr) %>%
    nrow()
  
  attr(combined_tb, "unique_aus_total")  <- attr(base_menu_tb, "unique_aus_total")
  attr(combined_tb, "unique_intl_total") <- attr(base_menu_tb, "unique_intl_total")
  attr(combined_tb, "expanded_pf_cats")  <- attr(base_menu_tb, "expanded_pf_cats")
  attr(combined_tb, "unique_eff_total")  <- attr(base_menu_tb, "unique_eff_total")
  attr(combined_tb, "unique_nom_total")  <- nrow(nom_tb)
  
  cat(sprintf(
    "\n=== Integrated Menu + Nominations Summary ===\nExisting strata matched to nominations: %d\nNomination-only strata added (missing CE & effectiveness): %d\nTotal integrated menu rows: %d\n",
    matched_existing_n,
    nrow(nom_only_tb),
    nrow(combined_tb)
  ))
  
  combined_tb
}

# 