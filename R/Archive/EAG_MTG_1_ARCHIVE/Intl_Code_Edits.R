fn_path_1L_chr <- paste0(
  "C:/Users/mham0053/Documents/Development/ready4/",
  "Code/Reporting/Programs/ValueCatalogue/R/functions.R"
)

bak_path_1L_chr <- file.path(
  tempdir(),
  paste0("functions_bak_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".R")
)
file.copy(fn_path_1L_chr, bak_path_1L_chr, overwrite = TRUE)

fn_lines_chr <- readLines(fn_path_1L_chr, warn = FALSE)
n_fns_before <- sum(grepl("^[A-Za-z0-9_.]+\\s*<-\\s*function\\s*\\(", fn_lines_chr))

fn_start_idx <- grep("^update_to_clean_filtered_catalogue_tb\\s*<-\\s*function", fn_lines_chr)[1L]
stopifnot(!is.na(fn_start_idx))

after_start_int <- which(grepl("^\\}\\s*$", fn_lines_chr[fn_start_idx:length(fn_lines_chr)]))
stopifnot(length(after_start_int) > 0L)
fn_end_idx <- fn_start_idx + after_start_int[1L] - 1L

inner_lines_chr <- fn_lines_chr[(fn_start_idx + 1L):fn_end_idx]
stopifnot(!any(grepl("^[A-Za-z0-9_.]+\\s*<-\\s*function\\s*\\(", inner_lines_chr)))

q   <- intToUtf8(34L)
dlr <- intToUtf8(36L)

new_clean_fn_chr <- c(
  "update_to_clean_filtered_catalogue_tb <- function(joined_tb, pipe_res_ls, config_ls) {",
  paste0("  allow_ce_only_lgl <- isTRUE(config_ls[[", q, "allow_ce_only_lgl", q, "]])"),
  paste0("  author_yr_chr <- dplyr::coalesce(get_vec_typed(joined_tb, ", q, "Author_Year", q, ", ", q, "character", q, "), ", q, q, ")"),
  paste0("  ce_rev_raw_chr <- dplyr::coalesce(get_vec_typed(joined_tb, ", q, "CE_Code_Raw", q, ", ", q, "character", q, "), ", q, q, ")"),
  "",
  "  prep_tb <- joined_tb %>%",
  "    dplyr::mutate(",
  paste0("      .persp_norm = dplyr::coalesce(get_vec_typed(., ", q, "Perspective", q, ", ", q, "character", q, "), ", q, q, "),"),
  "      .author_parsed = dplyr::coalesce(",
  paste0("        get_vec_typed(., ", q, "Author", q, ", ", q, "character", q, "),"),
  paste0("        stringr::str_trim(stringr::str_remove(author_yr_chr, ", q, "[,\\\\s(]*\\\\b(19|20)\\\\d{2}\\\\b.*$", q, "))"),
  "      ),",
  "      .yr_parsed = dplyr::coalesce(",
  paste0("        get_vec_typed(., ", q, "Publication_Year", q, ", ", q, "integer", q, "),"),
  paste0("        suppressWarnings(as.integer(stringr::str_extract(author_yr_chr, ", q, "\\\\b(19|20)\\\\d{2}\\\\b", q, ")))"),
  "      ),",
  paste0("      .ce_status_norm = get_vec_typed(., ", q, "Cost_Effectiveness_Status", q, ", ", q, "character", q, "),"),
  paste0("      .ce_val_num     = get_vec_typed(., ", q, "Cost_Effectiveness_Value", q, ", ", q, "numeric", q, "),"),
  "      .ce_result = dplyr::case_when(",
  paste0("        .data[[", q, ".ce_status_norm", q, "]] %in% c(", q, "Dominant", q, ", ", q, "Dominated", q, ") ~ .data[[", q, ".ce_status_norm", q, "]],"),
  paste0("        !is.na(.data[[", q, ".ce_val_num", q, "]]) ~ as.character(signif(.data[[", q, ".ce_val_num", q, "]], 5)),"),
  paste0("        TRUE ~ .data[[", q, ".ce_status_norm", q, "]]"),
  "      ),",
  paste0("      .has_complete_trio = !is.na(get_vec_typed(., ", q, "Incremental_Cost", q, ", ", q, "numeric", q, ")) &"),
  paste0("        !is.na(get_vec_typed(., ", q, "Incremental_Outcome", q, ", ", q, "numeric", q, ")) &"),
  paste0("        (!is.na(.data[[", q, ".ce_val_num", q, "]]) | .data[[", q, ".ce_status_norm", q, "]] %in% c(", q, "Dominant", q, ", ", q, "Dominated", q, ")),"),
  paste0("      .is_dom_sub = .data[[", q, ".ce_status_norm", q, "]] %in% c(", q, "Dominant", q, ", ", q, "Dominated", q, "),"),
  paste0("      .has_any_ce = !is.na(.data[[", q, ".ce_val_num", q, "]]) | !is.na(.data[[", q, ".ce_status_norm", q, "]]) | nzchar(ce_rev_raw_chr)"),
  "    ) %>%",
  "    dplyr::group_by(",
  paste0("      .data[[", q, "Paper_id", q, "]],"),
  paste0("      .data[[", q, "Final_Intervention", q, "]],"),
  paste0("      .data[[", q, "Final_Comparator", q, "]],"),
  paste0("      .data[[", q, "Time_Horizon", q, "]]"),
  "    ) %>%",
  "    dplyr::mutate(",
  paste0("      .has_hc    = any(.data[[", q, ".persp_norm", q, "]] == ", q, "Healthcare", q, ", na.rm = TRUE),"),
  paste0("      .has_payer = any(.data[[", q, ".persp_norm", q, "]] == ", q, "Payer", q, ", na.rm = TRUE),"),
  paste0("      .has_soc   = any(.data[[", q, ".persp_norm", q, "]] == ", q, "Societal", q, ", na.rm = TRUE)"),
  "    ) %>%",
  "    dplyr::ungroup() %>%",
  "    dplyr::filter(",
  "      dplyr::case_when(",
  paste0("        .data[[", q, ".has_hc", q, "]]    ~ .data[[", q, ".persp_norm", q, "]] == ", q, "Healthcare", q, ","),
  paste0("        .data[[", q, ".has_payer", q, "]] ~ .data[[", q, ".persp_norm", q, "]] == ", q, "Payer", q, ","),
  paste0("        allow_ce_only_lgl & .data[[", q, ".has_soc", q, "]] ~ .data[[", q, ".persp_norm", q, "]] == ", q, "Societal", q, ","),
  "        allow_ce_only_lgl ~ TRUE,",
  "        TRUE ~ FALSE",
  "      ),",
  paste0("      if (allow_ce_only_lgl) .data[[", q, ".has_any_ce", q, "]] else (.data[[", q, ".has_complete_trio", q, "]] | .data[[", q, ".is_dom_sub", q, "]])"),
  "    )",
  "",
  paste0("  if (length(config_ls[[", q, "exclude_interventions_chr", q, "]]) > 0L) {"),
  paste0("    excl_pat_1L_chr <- paste0(", q, "^(", q, ", paste(stringr::str_escape(config_ls[[", q, "exclude_interventions_chr", q, "]]), collapse = ", q, "|", q, "), ", q, ")", q, ")"),
  "    prep_tb <- prep_tb %>%",
  paste0("      dplyr::filter(!stringr::str_detect(dplyr::coalesce(get_vec_typed(., ", q, "Final_Intervention", q, ", ", q, "character", q, "), ", q, q, "), excl_pat_1L_chr))"),
  "  }",
  "",
  paste0("  if (nzchar(config_ls[[", q, "exclude_qa_pattern_1L_chr", q, "]])) {"),
  paste0("    qa_chr <- dplyr::coalesce(get_vec_typed(prep_tb, ", q, "QA_Flags", q, ", ", q, "character", q, "), ", q, q, ")"),
  "    prep_tb <- prep_tb %>%",
  paste0("      dplyr::filter(!stringr::str_detect(qa_chr, config_ls[[", q, "exclude_qa_pattern_1L_chr", q, "]]))"),
  "  }",
  "",
  paste0("  conv_audit_tb <- pipe_res_ls[[", q, "stage4_ls", q, "]][[", q, "conversion_audit_tb", q, "]]"),
  paste0("  if (!is.null(conv_audit_tb) && length(config_ls[[", q, "exclude_conv_statuses_chr", q, "]]) > 0L) {"),
  "    join_cols_chr <- intersect(",
  paste0("      c(", q, "Paper_id", q, ", ", q, "Perspective", q, ", ", q, "Time_Horizon", q, ", ", q, "Outcome_Measure", q, "),"),
  "      intersect(names(prep_tb), names(conv_audit_tb))",
  "    )",
  "    if (length(join_cols_chr) > 0L) {",
  "      flagged_keys_tb <- conv_audit_tb %>%",
  "        dplyr::filter(",
  paste0("          .data[[", q, "Audit_Status", q, "]] %in% config_ls[[", q, "exclude_conv_statuses_chr", q, "]],"),
  "          dplyr::if_all(dplyr::all_of(join_cols_chr), ~ !is.na(.x))",
  "        ) %>%",
  "        dplyr::distinct(dplyr::across(dplyr::all_of(join_cols_chr)))",
  "",
  "      if (nrow(flagged_keys_tb) > 0L) {",
  "        prep_tb <- dplyr::anti_join(",
  "          prep_tb,",
  "          flagged_keys_tb,",
  "          by = join_cols_chr,",
  paste0("          na_matches = ", q, "never", q),
  "        )",
  "      }",
  "    }",
  "  }",
  "",
  "  prep_tb",
  "}"
)

tail_lines_chr <- if (fn_end_idx < length(fn_lines_chr)) {
  fn_lines_chr[(fn_end_idx + 1L):length(fn_lines_chr)]
} else {
  character(0L)
}

updated_lines_chr <- c(
  fn_lines_chr[seq_len(fn_start_idx - 1L)],
  new_clean_fn_chr,
  tail_lines_chr
)

n_fns_after <- sum(grepl("^[A-Za-z0-9_.]+\\s*<-\\s*function\\s*\\(", updated_lines_chr))
stopifnot(n_fns_after == n_fns_before)

writeLines(updated_lines_chr, fn_path_1L_chr)
parse(file = fn_path_1L_chr)
source(fn_path_1L_chr)