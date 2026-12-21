############################################.
### Update re-referral data table values ###
############################################.

# Author: Luke Taylor
# Date: 2026-12-18

update_re_ref_dt_values <- function(wb){
  
  # replace CAMHS in lookup with PT
  if(dataset_choice == "PT"){
    writeData(wb, sheet = "Lookups", 
              x = "PT",  
              startCol = 2, startRow = 2, #headerStyle = style_text, 
              colNames = FALSE)
  }
  
  
  #Tab 1  
  tot_re_refs <- read_parquet(paste0(ref_dir, "total_re_referrals.parquet")) |> 
    ungroup() |> 
    filter(dataset_type == dataset_choice)
  
  writeData(wb, sheet = "Tab 1 Data", 
            x = tot_re_refs, 
            startCol = 2, startRow = 2, headerStyle = style_text, colNames = FALSE)
  addStyle(wb, sheet = "Tab 1", style = style_count, cols = 3, rows = 12:25, stack = TRUE)
  addStyle(wb, sheet = "Tab 1", style = createStyle(halign = "right"), cols = 4, rows = 12:25, stack = TRUE)
  addStyle(wb, sheet = "Tab 1", style = createStyle(halign = "right"), cols = 5, rows = 12:25, stack = TRUE)
  
  
  #Tab 2  
  rej_accept_re_refs <- read_parquet(paste0(ref_dir, "rej_accept_re_referrals.parquet")) |> 
    ungroup() |> 
    filter(dataset_type == dataset_choice)
  
  writeData(wb, sheet = "Tab 2 Data", 
            x = rej_accept_re_refs, 
            startCol = 2, startRow = 2, headerStyle = style_text, colNames = FALSE)
  addStyle(wb, sheet = "Tab 2", style = style_count, cols = 3, rows = 12:25, stack = TRUE)
  addStyle(wb, sheet = "Tab 2", style = createStyle(halign = "right"), cols = 4, rows = 12:25, stack = TRUE)
  addStyle(wb, sheet = "Tab 2", style = createStyle(halign = "right"), cols = 5, rows = 12:25, stack = TRUE)
  
  
  #Tab 3
  re_ref_rej_reason <- read_parquet(paste0(ref_dir, "re_referral_rej_reason_data.parquet")) |> 
    ungroup() |> 
    filter(dataset_type == dataset_choice)
  
  writeData(wb, sheet = "Tab 3 Data", 
            x = re_ref_rej_reason, 
            startCol = 2, startRow = 2, headerStyle = style_text, colNames = FALSE)
  addStyle(wb, sheet = "Tab 3", style = style_count, cols = 3, rows = 14:19, stack = TRUE)
  addStyle(wb, sheet = "Tab 3", style = createStyle(halign = "right"), cols = 4, rows = 14:19, stack = TRUE)
  addStyle(wb, sheet = "Tab 3", style = createStyle(halign = "right"), cols = 5, rows = 14:19, stack = TRUE)
  
  #Tab 4
  re_ref_rej_action <- read_parquet(paste0(ref_dir, "re_referral_rej_action_data.parquet")) |> 
    ungroup() |> 
    filter(dataset_type == dataset_choice)
  
  writeData(wb, sheet = "Tab 4 Data", 
            x = re_ref_rej_action, 
            startCol = 2, startRow = 2, headerStyle = style_text, colNames = FALSE)
  addStyle(wb, sheet = "Tab 4", style = style_count, cols = 3, rows = 14:19, stack = TRUE)
  addStyle(wb, sheet = "Tab 4", style = createStyle(halign = "right"), cols = 4, rows = 14:19, stack = TRUE)
  addStyle(wb, sheet = "Tab 4", style = createStyle(halign = "right"), cols = 5, rows = 14:19, stack = TRUE)
  
  # save updates to GE - not sure if needed (leaving out for now)
  assign(x = "wb", value = wb, envir = .GlobalEnv)
  
}



