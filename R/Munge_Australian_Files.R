# library(ready4)
# source("R/functions.R")
aus_classifications_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","CostEffectiveness_FINAL.xlsx"), sheet = "Australian")
int_classifications_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","CostEffectiveness_FINAL.xlsx"), sheet = "International")  
intl_summary_tb <- readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","ALL_DE_QA_Intl.xlsx"), sheet = "ALL (BI)")
intl_studies_ls <- list.files(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","Original data extraction")) %>%
  purrr::map(~readxl::read_xlsx(paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/","Original data extraction/",.x)))
intl_extended_tb <- intl_studies_ls %>% purrr::map_dfr(~{
  data_tb <- .x
  if(!"Results" %in% names(data_tb )){
    data_tb <- data_tb %>% dplyr::rename(Results = `Cost-effectiveness outcomes (original currency; not yet converted to 2024 AUD)`)
  }
  data_tb %>% dplyr::select(c("paper_id", "Results")) %>% dplyr::mutate(paper_id = as.character(paper_id))
})

# raw_data_ls <- file_names_ls %>%
#   purrr::map2(sheet_names_ls,
#               ~{
#                 path_1L_chr <- paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/",.x)
#                 if(stringr::str_sub(.x, start=-4) == ".rds"){
#                   readRDS(path_1L_chr)
#                 }else{
#                   readxl::read_xlsx(path_1L_chr, sheet = .y)
#                 }
#               }
#   )