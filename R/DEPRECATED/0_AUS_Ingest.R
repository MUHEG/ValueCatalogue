############ PIPELINE AT THE MOMENT ############################
library(ready4)
source("R/functions.R")
raw_data_ls <- file_names_ls %>%
  purrr::map2(sheet_names_ls,
              ~{
                path_1L_chr <- paste0(path_to_input_1L_chr,"/","Cost_Effectiveness/",.x)
                if(stringr::str_sub(.x, start=-4) == ".rds"){
                  readRDS(path_1L_chr)
                }else{
                  readxl::read_xlsx(path_1L_chr, sheet = .y)
                }
              }
  )