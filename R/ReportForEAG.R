get_first_col_chr <- function(tb, candidates_chr, default_1L = NA_character_) {
  hits <- intersect(candidates_chr, names(tb))
  if (length(hits) > 0L) hits[1L] else default_1L
}
make_formatted_n_pct <- function(n_int, denom_int) {
  dplyr::if_else(
    denom_int == 0L,
    "—",
    sprintf("%d (%d%%)", n_int, as.integer(round(100 * n_int / denom_int)))
  )
}
make_intervention_menu_tb <- function(tb, map_ls, expand_pf_tokens_1L_lgl = FALSE) {
  get_clean_str <- function(df, col_1L, fallback_1L) {
    if (is.na(col_1L) || !col_1L %in% names(df)) {
      return(rep(fallback_1L, nrow(df)))
    }
    x <- stringr::str_squish(as.character(df[[col_1L]]))
    dplyr::if_else(is.na(x) | x %in% c("", "NA", "TBD", "None / NA"), fallback_1L, x)
  }
  
  work_tb <- tb %>%
    dplyr::mutate(
      PF_Category    = get_clean_str(., map_ls[["pf_cat"]], "Unspecified"),
      PF_Subcategory = get_clean_str(., map_ls[["pf_subcat"]], "General / None"),
      Intervention   = get_clean_str(., map_ls[["intervention"]], "Unspecified"),
      Disorder       = get_clean_str(., map_ls[["disorder"]], "Unspecified"),
      Severity       = get_clean_str(., map_ls[["severity"]], "Unspecified"),
      Population     = get_clean_str(., map_ls[["population"]], "Unspecified"),
      Effective_Raw  = get_clean_str(., map_ls[["effective"]], NA_character_),
      Nominated_Raw  = get_clean_str(., map_ls[["nominated"]], NA_character_),
      .ce_raw        = stringr::str_squish(dplyr::coalesce(as.character(.data[["CE_Classification"]]), "Uncertain")),
      .ce_bucket     = dplyr::case_when(
        stringr::str_detect(.data[[".ce_raw"]], stringr::regex("uncertain", ignore_case = TRUE)) ~ "Uncertain",
        stringr::str_detect(.data[[".ce_raw"]], "^CE(\\s|$|\\()") | .data[[".ce_raw"]] == "Marginally CE" ~ "CE",
        stringr::str_detect(.data[[".ce_raw"]], "^Not CE") ~ "Not_CE",
        TRUE ~ "Uncertain"
      )
    )
  
  if (isTRUE(expand_pf_tokens_1L_lgl)) {
    work_tb <- work_tb %>%
      tidyr::separate_rows("PF_Category", sep = "\\s*\\|\\s*") %>%
      dplyr::mutate(PF_Category = stringr::str_squish(.data[["PF_Category"]]))
  }
  
  grp_vars_chr <- c("PF_Category", "PF_Subcategory", "Intervention", "Disorder", "Severity", "Population")
  
  work_tb %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Aus_Papers     = dplyr::n_distinct(.data[["Paper_id"]][.data[["Cohort"]] == "Australia"]),
      Aus_Total      = sum(.data[["Cohort"]] == "Australia"),
      Aus_CE_N       = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "CE"),
      Aus_Not_CE_N   = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "Not_CE"),
      Aus_Unc_N      = sum(.data[["Cohort"]] == "Australia" & .data[[".ce_bucket"]] == "Uncertain"),
      
      Intl_Papers    = dplyr::n_distinct(.data[["Paper_id"]][.data[["Cohort"]] == "International"]),
      Intl_Total     = sum(.data[["Cohort"]] == "International"),
      Intl_CE_N      = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "CE"),
      Intl_Not_CE_N  = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "Not_CE"),
      Intl_Unc_N     = sum(.data[["Cohort"]] == "International" & .data[[".ce_bucket"]] == "Uncertain"),
      
      Effective      = make_summary_of_extra_col(.data[["Effective_Raw"]]),
      Nominated      = make_summary_of_extra_col(.data[["Nominated_Raw"]]),
      .groups        = "drop"
    ) %>%
    dplyr::mutate(
      Aus_Already_Assessed = .data[["Aus_Total"]] >= 1L,
      Aus_CE_Str           = make_formatted_n_pct(.data[["Aus_CE_N"]], .data[["Aus_Total"]]),
      Aus_Not_CE_Str       = make_formatted_n_pct(.data[["Aus_Not_CE_N"]], .data[["Aus_Total"]]),
      Aus_Unc_Str          = make_formatted_n_pct(.data[["Aus_Unc_N"]], .data[["Aus_Total"]]),
      Intl_CE_Str          = make_formatted_n_pct(.data[["Intl_CE_N"]], .data[["Intl_Total"]]),
      Intl_Not_CE_Str      = make_formatted_n_pct(.data[["Intl_Not_CE_N"]], .data[["Intl_Total"]]),
      Intl_Unc_Str         = make_formatted_n_pct(.data[["Intl_Unc_N"]], .data[["Intl_Total"]])
    ) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["PF_Subcategory"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )
}
make_summary_of_extra_col <- function(vec) {
  vals <- unique(stats::na.omit(stringr::str_squish(as.character(vec))))
  vals <- vals[nzchar(vals) & !vals %in% c("NA", "—", "-")]
  if (length(vals) == 0L) "—" else paste(vals, collapse = "; ")
}
write_rendered_interventions_menu <- function(fmt_1L, ext_1L) {
  out_file_1L <- file.path(out_dir_1L, paste0("eag_intervention_menu.", ext_1L))
  tryCatch({
    rmarkdown::render(
      input         = rmd_path_1L,
      output_format = fmt_1L,
      output_file   = out_file_1L,
      quiet         = TRUE
    )
    cat("Rendered", toupper(ext_1L), "successfully:", out_file_1L, "\n")
  }, error = function(e) {
    cat("Failed to render", toupper(ext_1L), ":", conditionMessage(e), "\n")
  })
}
get_menu_tokens_chr <- function(vec) {
  x <- stringr::str_remove(as.character(vec), "^Mixed:\\s*")
  toks <- unlist(stringr::str_split(x, "\\s*[|,]\\s*"))
  toks <- stringr::str_squish(toks)
  sort(unique(toks[!is.na(toks) & nzchar(toks) & !toks %in% c("Unspecified", "General / None", "NA")]))
}

# ==============================================================================
# 1. Map Hierarchy Columns (Using Class_Pop_Age_Code for Population)
# ==============================================================================
source_hq_tb <- if (exists("classified_pooled_hq_coded_tb")) {
  classified_pooled_hq_coded_tb
} else {
  classified_pooled_hq_tb
}

col_map_ls <- list(
  pf_cat       = get_first_col_chr(source_hq_tb, c("Class_PF_Category", "PF_Category")),
  pf_subcat    = get_first_col_chr(source_hq_tb, c("Class_SPT_Code", "Sub_Category")),
  intervention = get_first_col_chr(source_hq_tb, c("Intervention_Description_Code", "Final_Intervention")),
  disorder     = get_first_col_chr(source_hq_tb, c("Class_Disorder_Code", "Disorder", "Diagnosis")),
  severity     = get_first_col_chr(source_hq_tb, c("Class_Severity_Code", "Severity")),
  population   = get_first_col_chr(source_hq_tb, c("Class_Pop_Age_Code", "Population age code", "Class_Population", "Population")),
  effective    = get_first_col_chr(source_hq_tb, c("Effective", "Clinical_Effectiveness", "Effectiveness_Status")),
  nominated    = get_first_col_chr(source_hq_tb, c("Nominated", "EAG_Nominated", "Nominated_Status"))
)

cat("=== Active Column Mapping ===\n")
print(unlist(col_map_ls))

eag_menu_tb <- make_intervention_menu_tb(source_hq_tb, col_map_ls, expand_pf_tokens_1L_lgl = FALSE)

cat("\n=== Menu Summary Counts ===\n")
cat("Total unique (PF > Subcat > Intv > Disorder > Severity > Pop) rows:", nrow(eag_menu_tb), "\n")
cat("Already assessed in >=1 HQ Australian study (shaded inactive):", sum(eag_menu_tb[["Aus_Already_Assessed"]]), "\n")
cat("Active candidates (0 HQ Australian comparisons):", sum(!eag_menu_tb[["Aus_Already_Assessed"]]), "\n")

cat("\n=== Population (Class_Pop_Age_Code) & Severity Breakdown ===\n")
print(table(eag_menu_tb[["Population"]], useNA = "ifany"))
print(table(eag_menu_tb[["Severity"]], useNA = "ifany"))

# ==============================================================================
# 2. Parse 2-Column Sectioned Codebook (Note_and_Codes_FINAL.xlsx)
# ==============================================================================
codebook_file_1L  <- file.path(path_to_input_1L_chr, "Note_and_Codes_FINAL.xlsx")
codebook_sheet_1L <- "Notes & Codes"

parse_sectioned_codebook_tb <- function(xlsx_1L, sheet_1L, skip_int = 37L) {
  raw_tb <- readxl::read_excel(
    path      = xlsx_1L,
    sheet     = sheet_1L,
    skip      = skip_int,
    col_names = FALSE
  )
  
  col1_chr <- stringr::str_squish(as.character(raw_tb[[1L]]))
  col2_chr <- if (ncol(raw_tb) >= 2L) {
    stringr::str_squish(as.character(raw_tb[[2L]]))
  } else {
    rep(NA_character_, nrow(raw_tb))
  }
  
  col1_chr <- dplyr::na_if(col1_chr, "")
  col2_chr <- dplyr::na_if(col2_chr, "")
  
  tibble::tibble(col1 = col1_chr, col2 = col2_chr) %>%
    dplyr::filter(!(is.na(.data[["col1"]]) & is.na(.data[["col2"]]))) %>%
    dplyr::filter(!(
      stringr::str_to_lower(dplyr::coalesce(.data[["col1"]], "")) == "code" &
        stringr::str_to_lower(dplyr::coalesce(.data[["col2"]], "")) %in% c("meaning", "description", "definition", "label")
    )) %>%
    dplyr::mutate(
      is_banner = !is.na(.data[["col1"]]) & is.na(.data[["col2"]]),
      Raw_Section = dplyr::if_else(.data[["is_banner"]], .data[["col1"]], NA_character_)
    ) %>%
    tidyr::fill("Raw_Section", .direction = "down") %>%
    dplyr::filter(!.data[["is_banner"]], !is.na(.data[["col1"]]), !is.na(.data[["col2"]])) %>%
    dplyr::transmute(
      Raw_Section = dplyr::coalesce(.data[["Raw_Section"]], "General / Other"),
      Domain = dplyr::case_when(
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "subcat|spt|therap|intervention") ~ "PF Subcategory",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "pop.*age|age")                   ~ "Population",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "pop")                            ~ "Population (Other)",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "disorder|diag|condition")        ~ "Disorder",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "sever")                          ~ "Severity",
        TRUE                                                                                                 ~ .data[["Raw_Section"]]
      ),
      Code  = .data[["col1"]],
      Label = .data[["col2"]]
    ) %>%
    dplyr::distinct(.data[["Domain"]], .data[["Code"]], .keep_all = TRUE)
}

full_codebook_tb <- parse_sectioned_codebook_tb(codebook_file_1L, codebook_sheet_1L, skip_int = 37L)

cat("\n=== Parsed Codebook Sections & Entry Counts ===\n")
full_codebook_tb %>%
  dplyr::count(.data[["Domain"]], .data[["Raw_Section"]]) %>%
  print(n = 30, width = Inf)

# Extract active tokens actually present in eag_menu_tb (unpacking '|', ',', and 'Mixed:')


active_tokens_tb <- tibble::tibble(
  Domain = c(
    rep("PF Subcategory", length(get_menu_tokens_chr(eag_menu_tb[["PF_Subcategory"]]))),
    rep("Disorder",       length(get_menu_tokens_chr(eag_menu_tb[["Disorder"]]))),
    rep("Severity",       length(get_menu_tokens_chr(eag_menu_tb[["Severity"]]))),
    rep("Population",     length(get_menu_tokens_chr(eag_menu_tb[["Population"]])))
  ),
  Code = c(
    get_menu_tokens_chr(eag_menu_tb[["PF_Subcategory"]]),
    get_menu_tokens_chr(eag_menu_tb[["Disorder"]]),
    get_menu_tokens_chr(eag_menu_tb[["Severity"]]),
    get_menu_tokens_chr(eag_menu_tb[["Population"]])
  )
)

# Match active tokens to full_codebook_tb (by Domain + Code first, fallback to Code alone)
fallback_cb_tb <- full_codebook_tb %>%
  dplyr::distinct(.data[["Code"]], .keep_all = TRUE) %>%
  dplyr::select("Code", Label_Fallback = "Label")

active_codebook_tb <- active_tokens_tb %>%
  dplyr::left_join(
    dplyr::select(full_codebook_tb, "Domain", "Code", "Label"),
    by = c("Domain", "Code")
  ) %>%
  dplyr::left_join(fallback_cb_tb, by = "Code") %>%
  dplyr::transmute(
    Domain = .data[["Domain"]],
    Code   = .data[["Code"]],
    Label  = dplyr::coalesce(.data[["Label"]], .data[["Label_Fallback"]], "— (Definition not found in codebook)")
  )

cat("\n=== Active Menu Codes Matched to Codebook ===\n")
print(active_codebook_tb, n = 80, width = Inf)

# ==============================================================================
# 3. Save RDS Inputs & Write Chapter (# PF Category) + Subsection (## PF Subcategory) Rmd
# ==============================================================================
out_dir_1L  <- cfg_pooled_hq_ls[["output_dir_1L_chr"]]
menu_rds_1L <- file.path(out_dir_1L, "eag_intervention_menu_data.rds")
cb_rds_1L   <- file.path(out_dir_1L, "eag_codebook_lookup.rds")

saveRDS(eag_menu_tb, menu_rds_1L)
saveRDS(active_codebook_tb, cb_rds_1L)

rmd_path_1L <- file.path(out_dir_1L, "eag_intervention_menu.Rmd")
font_1L     <- if (.Platform$OS.type == "windows") "Arial" else "Helvetica"

rmd_lines_chr <- c(
  "---",
  "title: \"EAG Candidate Intervention Menu: High-Quality Cost-Effectiveness Synthesis\"",
  "subtitle: \"Organised by Planning Framework Category (Chapters) and Subcategory (Subsections)\"",
  "date: \"`r format(Sys.Date(), '%d %B %Y')`\"",
  "output:",
  "  pdf_document:",
  "    toc: true",
  "    toc_depth: 2",
  "    number_sections: true",
  "    latex_engine: xelatex",
  "  word_document:",
  "    toc: true",
  "    toc_depth: 2",
  "    number_sections: true",
  "  html_document:",
  "    toc: true",
  "    toc_float: true",
  "    toc_depth: 2",
  "    number_sections: true",
  "    self_contained: true",
  "geometry: \"a4paper,landscape,margin=12mm\"",
  sprintf("mainfont: \"%s\"", font_1L),
  sprintf("sansfont: \"%s\"", font_1L),
  "---",
  "",
  "```{r setup, include=FALSE}",
  "knitr::opts_chunk[['set']](echo = FALSE, message = FALSE, warning = FALSE)",
  "library(dplyr)",
  "library(stringr)",
  "library(flextable)",
  "library(officer)",
  "",
  sprintf("menu_tb     <- readRDS('%s')", gsub("\\\\", "/", menu_rds_1L)),
  sprintf("codebook_tb <- readRDS('%s')", gsub("\\\\", "/", cb_rds_1L)),
  "",
  "flextable::set_flextable_defaults(",
  sprintf("  font.family = '%s',", font_1L),
  "  font.size = 8,",
  "  padding.top = 3,",
  "  padding.bottom = 3,",
  "  padding.left = 4,",
  "  padding.right = 4,",
  "  border.color = '#CBD5E1'",
  ")",
  "",
  "format_subcat_heading_chr <- function(subcat_1L, cb_tb) {",
  "  if (is.na(subcat_1L) || subcat_1L %in% c('General / None', 'Unspecified', '')) {",
  "    return('General / Unspecified Subcategory')",
  "  }",
  "  if (is.null(cb_tb) || nrow(cb_tb) == 0L) return(subcat_1L)",
  "  sub_cb <- dplyr::filter(cb_tb, .data[['Domain']] == 'PF Subcategory')",
  "  hit_idx <- match(subcat_1L, sub_cb[['Code']])",
  "  if (!is.na(hit_idx) && !stringr::str_starts(sub_cb[['Label']][hit_idx], '—')) {",
  "    sprintf('%s — %s', subcat_1L, sub_cb[['Label']][hit_idx])",
  "  } else {",
  "    subcat_1L",
  "  }",
  "}",
  "",
  "render_subcat_menu_ft <- function(sub_tb) {",
  "  disp_tb <- sub_tb %>%",
  "    dplyr::transmute(",
  "      Intervention  = .data[['Intervention']],",
  "      Disorder      = .data[['Disorder']],",
  "      Severity      = .data[['Severity']],",
  "      Population    = .data[['Population']],",
  "      `Aus CE`      = .data[['Aus_CE_Str']],",
  "      `Aus Not CE`  = .data[['Aus_Not_CE_Str']],",
  "      `Aus Unc.`    = .data[['Aus_Unc_Str']],",
  "      `Intl CE`     = .data[['Intl_CE_Str']],",
  "      `Intl Not CE` = .data[['Intl_Not_CE_Str']],",
  "      `Intl Unc.`   = .data[['Intl_Unc_Str']],",
  "      Effective     = .data[['Effective']],",
  "      Nominated     = .data[['Nominated']]",
  "    )",
  "",
  "  ft <- flextable::flextable(disp_tb) %>%",
  "    flextable::add_header_row(",
  "      values = c('Intervention & Target Population Hierarchy', 'Australian HQ Results', 'International HQ Results', 'Additional Evidence'),",
  "      colwidths = c(4L, 3L, 3L, 2L)",
  "    ) %>%",
  "    flextable::theme_box() %>%",
  "    flextable::bg(part = 'header', bg = '#1E293B') %>%",
  "    flextable::color(part = 'header', color = '#FFFFFF') %>%",
  "    flextable::bold(part = 'header', bold = TRUE) %>%",
  "    flextable::align(j = 1:4, align = 'left', part = 'all') %>%",
  "    flextable::align(j = 5:12, align = 'center', part = 'all') %>%",
  "    flextable::merge_v(j = c('Intervention', 'Disorder')) %>%",
  "    flextable::valign(j = 1:2, valign = 'top', part = 'body')",
  "",
  "  widths_num <- c(1.35, 1.05, 0.85, 1.05, 0.72, 0.72, 0.72, 0.75, 0.75, 0.75, 0.90, 0.90)",
  "  for (idx in seq_along(widths_num)) {",
  "    ft <- flextable::width(ft, j = idx, width = widths_num[idx])",
  "  }",
  "",
  "  # 1. Shade descriptor cells (cols 1:4) if >= 1 HQ Australian comparison exists",
  "  assessed_rows <- which(sub_tb[['Aus_Already_Assessed']])",
  "  if (length(assessed_rows) > 0L) {",
  "    ft <- ft %>%",
  "      flextable::bg(i = assessed_rows, j = 1:4, bg = '#E2E8F0', part = 'body') %>%",
  "      flextable::color(i = assessed_rows, j = 1:4, color = '#475569', part = 'body')",
  "  }",
  "",
  "  # 2. Color-code Positive (Green), Negative (Red), Uncertain (Amber) CE cells",
  "  aus_ce_pos   <- which(sub_tb[['Aus_CE_N']] > 0L)",
  "  intl_ce_pos  <- which(sub_tb[['Intl_CE_N']] > 0L)",
  "  aus_nce_pos  <- which(sub_tb[['Aus_Not_CE_N']] > 0L)",
  "  intl_nce_pos <- which(sub_tb[['Intl_Not_CE_N']] > 0L)",
  "  aus_unc_pos  <- which(sub_tb[['Aus_Unc_N']] > 0L)",
  "  intl_unc_pos <- which(sub_tb[['Intl_Unc_N']] > 0L)",
  "",
  "  if (length(aus_ce_pos) > 0L)   ft <- ft %>% flextable::bg(i = aus_ce_pos,   j = 5,  bg = '#D1FAE5') %>% flextable::color(i = aus_ce_pos,   j = 5,  color = '#065F46') %>% flextable::bold(i = aus_ce_pos,   j = 5)",
  "  if (length(intl_ce_pos) > 0L)  ft <- ft %>% flextable::bg(i = intl_ce_pos,  j = 8,  bg = '#D1FAE5') %>% flextable::color(i = intl_ce_pos,  j = 8,  color = '#065F46') %>% flextable::bold(i = intl_ce_pos,  j = 8)",
  "  if (length(aus_nce_pos) > 0L)  ft <- ft %>% flextable::bg(i = aus_nce_pos,  j = 6,  bg = '#FEE2E2') %>% flextable::color(i = aus_nce_pos,  j = 6,  color = '#991B1B') %>% flextable::bold(i = aus_nce_pos,  j = 6)",
  "  if (length(intl_nce_pos) > 0L) ft <- ft %>% flextable::bg(i = intl_nce_pos, j = 9,  bg = '#FEE2E2') %>% flextable::color(i = intl_nce_pos, j = 9,  color = '#991B1B') %>% flextable::bold(i = intl_nce_pos, j = 9)",
  "  if (length(aus_unc_pos) > 0L)  ft <- ft %>% flextable::bg(i = aus_unc_pos,  j = 7,  bg = '#FEF3C7') %>% flextable::color(i = aus_unc_pos,  j = 7,  color = '#92400E')",
  "  if (length(intl_unc_pos) > 0L) ft <- ft %>% flextable::bg(i = intl_unc_pos, j = 10, bg = '#FEF3C7') %>% flextable::color(i = intl_unc_pos, j = 10, color = '#92400E')",
  "",
  "  # 3. Color-code Effective & Nominated once joined",
  "  eff_low <- stringr::str_to_lower(sub_tb[['Effective']])",
  "  nom_low <- stringr::str_to_lower(sub_tb[['Nominated']])",
  "",
  "  eff_pos <- which(stringr::str_detect(eff_low, '^yes\\\\b|^effective\\\\b|positive'))",
  "  eff_neg <- which(stringr::str_detect(eff_low, '^no\\\\b|not effective|ineffective|negative'))",
  "  eff_unc <- which(stringr::str_detect(eff_low, 'uncertain|mixed|inconclusive'))",
  "  nom_yes <- which(stringr::str_detect(nom_low, '^yes\\\\b|nominated|true|1'))",
  "",
  "  if (length(eff_pos) > 0L) ft <- ft %>% flextable::bg(i = eff_pos, j = 11, bg = '#D1FAE5') %>% flextable::color(i = eff_pos, j = 11, color = '#065F46') %>% flextable::bold(i = eff_pos, j = 11)",
  "  if (length(eff_neg) > 0L) ft <- ft %>% flextable::bg(i = eff_neg, j = 11, bg = '#FEE2E2') %>% flextable::color(i = eff_neg, j = 11, color = '#991B1B') %>% flextable::bold(i = eff_neg, j = 11)",
  "  if (length(eff_unc) > 0L) ft <- ft %>% flextable::bg(i = eff_unc, j = 11, bg = '#FEF3C7') %>% flextable::color(i = eff_unc, j = 11, color = '#92400E')",
  "  if (length(nom_yes) > 0L) ft <- ft %>% flextable::bg(i = nom_yes, j = 12, bg = '#DBEAFE') %>% flextable::color(i = nom_yes, j = 12, color = '#1E40AF') %>% flextable::bold(i = nom_yes, j = 12)",
  "",
  "  # Muted text for zero/empty cells",
  "  for (col_idx in 5:12) {",
  "    zero_rows <- which(disp_tb[[col_idx]] %in% c('0 (0%)', '—'))",
  "    if (length(zero_rows) > 0L) {",
  "      ft <- flextable::color(ft, i = zero_rows, j = col_idx, color = '#94A3B8', part = 'body')",
  "    }",
  "  }",
  "",
  "  ft",
  "}",
  "```",
  "",
  "# Frontmatter: Guide & Abbreviations {.unnumbered}",
  "",
  "## How to Read This Intervention Menu {.unnumbered}",
  "",
  "This menu organises all **high-quality (`Quality = H`)** non-pharmacological, non-neuromodulation economic evaluations by **Chapter (PF Category) > Subsection (PF Subcategory) > Intervention > Disorder > Severity > Population (Age Group)** (`r nrow(menu_tb)` unique strata across `r sum(menu_tb[['Aus_Total']])` Australian and `r sum(menu_tb[['Intl_Total']])` International comparisons). Each cell reports `n (%)`—the count and proportion of high-quality comparisons within that cohort and row.",
  "",
  "```{r legend-table}",
  "legend_tb <- tibble::tibble(",
  "  `Visual Encoding` = c(",
  "    'White descriptor row (Unshaded)',",
  "    'Slate-grey descriptor row (Shaded)',",
  "    'Green result cell',",
  "    'Red result cell',",
  "    'Amber result cell'",
  "  ),",
  "  `Interpretation for EAG Assessment Priority` = c(",
  "    'Active candidate: 0 high-quality Australian economic evaluations identified for this stratum.',",
  "    'Already assessed in Australia: >= 1 high-quality Australian comparison exists (lower priority for de novo Australian assessment).',",
  "    'Positive finding: Cost-effective (CE / Marginally CE), clinically effective, or nominated.',",
  "    'Negative finding: Not cost-effective (Not CE) or not clinically effective.',",
  "    'Uncertain / Mixed finding: Statistically uncertain ICER/net benefit or mixed trial evidence.'",
  "  )",
  ")",
  "",
  "flextable::flextable(legend_tb) %>%",
  "  flextable::theme_box() %>%",
  "  flextable::bg(part = 'header', bg = '#1E293B') %>%",
  "  flextable::color(part = 'header', color = '#FFFFFF') %>%",
  "  flextable::bold(part = 'header') %>%",
  "  flextable::bg(i = 1, j = 1, bg = '#FFFFFF') %>%",
  "  flextable::bg(i = 2, j = 1, bg = '#E2E8F0') %>% flextable::color(i = 2, j = 1, color = '#475569') %>%",
  "  flextable::bg(i = 3, j = 1, bg = '#D1FAE5') %>% flextable::color(i = 3, j = 1, color = '#065F46') %>%",
  "  flextable::bg(i = 4, j = 1, bg = '#FEE2E2') %>% flextable::color(i = 4, j = 1, color = '#991B1B') %>%",
  "  flextable::bg(i = 5, j = 1, bg = '#FEF3C7') %>% flextable::color(i = 5, j = 1, color = '#92400E') %>%",
  "  flextable::width(j = 1, width = 2.6) %>%",
  "  flextable::width(j = 2, width = 7.9)",
  "```",
  "",
  "## Codebook & Abbreviations {.unnumbered}",
  "",
  "```{r codebook-table}",
  "if (nrow(codebook_tb) > 0L) {",
  "  cb_disp_tb <- codebook_tb %>%",
  "    dplyr::arrange(.data[['Domain']], .data[['Code']]) %>%",
  "    dplyr::rename(`Classification Domain` = Domain, `Code` = Code, `Full Description` = Label)",
  "",
  "  flextable::flextable(cb_disp_tb) %>%",
  "    flextable::theme_box() %>%",
  "    flextable::bg(part = 'header', bg = '#1E293B') %>%",
  "    flextable::color(part = 'header', color = '#FFFFFF') %>%",
  "    flextable::bold(part = 'header') %>%",
  "    flextable::merge_v(j = 'Classification Domain') %>%",
  "    flextable::valign(j = 1, valign = 'top') %>%",
  "    flextable::width(j = 1, width = 1.8) %>%",
  "    flextable::width(j = 2, width = 1.6) %>%",
  "    flextable::width(j = 3, width = 7.1)",
  "}",
  "```",
  "",
  "```{r render-chapters, results='asis'}",
  "pf_cats_chr <- unique(menu_tb[['PF_Category']])",
  "",
  "for (pf_1L in pf_cats_chr) {",
  "  cat_tb <- dplyr::filter(menu_tb, .data[['PF_Category']] == pf_1L)",
  "  n_aus  <- sum(cat_tb[['Aus_Total']])",
  "  n_intl <- sum(cat_tb[['Intl_Total']])",
  "  n_act  <- sum(!cat_tb[['Aus_Already_Assessed']])",
  "",
  "  cat('\\n\\\\newpage\\n\\n')",
  "  cat(sprintf('# %s\\n\\n', pf_1L))",
  "  cat(sprintf('**Chapter Summary:** %d unique strata (%d active candidates without HQ Australian evaluation) | %d Australian and %d International high-quality comparisons.\\n\\n',",
  "              nrow(cat_tb), n_act, n_aus, n_intl))",
  "",
  "  subcats_chr <- unique(cat_tb[['PF_Subcategory']])",
  "  for (sub_1L in subcats_chr) {",
  "    sub_tb <- dplyr::filter(cat_tb, .data[['PF_Subcategory']] == sub_1L)",
  "    sub_heading_1L <- format_subcat_heading_chr(sub_1L, codebook_tb)",
  "",
  "    cat(sprintf('\\n## %s\\n\\n', sub_heading_1L))",
  "    cat(sprintf('*Strata: %d (%d active) | Comparisons: %d Australian, %d International*\\n\\n',",
  "                nrow(sub_tb), sum(!sub_tb[['Aus_Already_Assessed']]), sum(sub_tb[['Aus_Total']]), sum(sub_tb[['Intl_Total']])))",
  "",
  "    ft <- render_subcat_menu_ft(sub_tb)",
  "    cat(knitr::knit_print(ft))",
  "    cat('\\n\\n')",
  "  }",
  "}",
  "```"
)

writeLines(rmd_lines_chr, rmd_path_1L)
cat("Saved Chapter + Subsection R Markdown template:", rmd_path_1L, "\n")

# ==============================================================================
# 4. Render to PDF (Primary), Word (.docx), and HTML
# ==============================================================================
write_rendered_interventions_menu("pdf_document",  "pdf")
write_rendered_interventions_menu("word_document", "docx")
write_rendered_interventions_menu("html_document", "html")