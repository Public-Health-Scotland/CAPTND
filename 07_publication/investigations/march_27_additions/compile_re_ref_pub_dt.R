

compile_re_ref_pub_data_tables <- function(dataset_choice = c("CAMHS", "PT")){
  
  assign(x = "dataset_choice", value = dataset_choice, envir = .GlobalEnv)
  
  wb <- loadWorkbook("../../../report_templates/publication/re_referral_template.xlsx") |> 
    update_re_ref_dt_wording() |> 
    update_re_ref_dt_values() |> 
    protect_re_ref_worksheets() 
  
  saveWorkbook(wb, 
               paste0(shorewise_pub_report_dir, "/CAPTND_re_referral_data_tables_", 
                      dataset_choice, "_", publication_month, ".xlsx"), 
               overwrite = TRUE)
  
}



