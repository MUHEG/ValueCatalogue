ce_clean_menu_tb    <- transform_to_harmonized_ce_menu_tb(ce_only_menu_tb)
ce_plus_eff_menu_tb <- add_effectiveness_to_menu_tb(ce_clean_menu_tb, eff_source_obj)
eag_menu_tb         <- add_nominations_to_menu_tb(ce_plus_eff_menu_tb, nominations_tb, exclude_med_neuro_1L_lgl = TRUE)

cat("\n=== Deduplicated Planning Framework Categories ===\n")
print(sort(unique(eag_menu_tb[["PF_Category"]])))

saveRDS(eag_menu_tb, menu_rds_1L)

rmd_text_1L <- paste(readLines(rmd_path_1L, warn = FALSE), collapse = "\n")

# Update Guide text: use "Planning Framework Category" & remove row/cell-format sentence
rmd_text_1L <- rmd_text_1L %>%
  stringr::str_replace(
    stringr::fixed(
      "organised by **Chapter (PF Category) > Subsection (Intervention Type) > Category > Disorder > Severity > Population (Age Group)** (`r nrow(menu_tb)` chapter-stratum rows across `r dplyr::n_distinct(menu_tb[['PF_Category']])` Planning Framework categories). Cost-effectiveness cells report `n (%)` within each cohort and row; strata represented only in the effectiveness evidence base display `—` for cost-effectiveness results."
    ),
    stringr::fixed(
      "organised by **Chapter (Planning Framework Category) > Subsection (Intervention Type) > Category > Disorder > Severity > Population (Age Group)**."
    )
  ) %>%
  stringr::str_replace_all(stringr::fixed("applicable PF Category chapter"), "applicable Planning Framework Category chapter") %>%
  stringr::str_replace_all(stringr::fixed("each PF Category chapter"),       "each Planning Framework Category chapter")

writeLines(strsplit(rmd_text_1L, "\n", fixed = TRUE)[[1L]], rmd_path_1L)

# write_rendered_interventions_menu("pdf_document",  "pdf",  rmd_path_1L, out_dir_1L, report_date_1L, font_1L)
write_rendered_interventions_menu("word_document", "docx", rmd_path_1L, out_dir_1L, report_date_1L, font_1L)
write_rendered_interventions_menu("html_document", "html", rmd_path_1L, out_dir_1L, report_date_1L, font_1L)