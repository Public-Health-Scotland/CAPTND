#################################################.
### Update wording in re-referral data tables ###.
#################################################.

# Author: Luke Taylor
# Date: 2026-12-18


update_re_ref_dt_wording <- function(wb){
  
  # Cover - B3 contains CAMHS/PT specific subtitle
  writeData(wb, sheet = "Cover", 
            x = paste0(if_else(dataset_choice == "CAMHS", "CAMHS", "Psychological Therapies"), " Data Tables"),  
            startCol = 2, startRow = 3, headerStyle = style_text)
  addStyle(wb, sheet = "Cover", style = style_text, rows = 2, cols = 3)
  
  
  para_period <- paste0("This document summarises CAPTND re-referral data for the period ",
                        format(as.Date(month_start), "%B %Y") , " to ", 
                        format(as.Date(month_end), "%B %Y"), ".")
  
  writeData(wb, sheet = "Cover", 
            x = para_period,  
            startCol = 2, startRow = 5, headerStyle = style_text)
  addStyle(wb, sheet = "Cover", style = style_text,  cols = 3, rows = 5)
  
  
  
  # All chart tabs - tab title on (B2) 
  vec_tabs <- c("Tab 1", "Tab 2", "Tab 3", "Tab 4")
  paras <- c(" total re-referrals within 12 months, by health board for the 15 month publication period", 
             " total re-referrals for non-accepted referrals with a subsequent accepted re-referral within 12 months, by health board for the 15 month publication period",
             " referral non-acceptance reasons for patients with an accepted re-referral within 12 months, by health board for the 15 month publication period",
             " actions following referral non-acceptance for patients with an accepted re-referral within 12 months, by health board for the 15 month publication period")
  
  for(i in 1:length(vec_tabs)){
    writeData(wb, vec_tabs[i], 
              x = paste0(if_else(dataset_choice == "CAMHS", 
                                 "CAMHS", "Psychological Therapies"), paras[i]), 
              startCol = 2, startRow = 3)
    addStyle(wb, vec_tabs[i], style = createStyle(fontName = 'Arial', fontSize = 11,
                                                  textDecoration = "bold"), rows = 2, cols = 3)
  }
  
  
  # All chart tabs - date range statement (B5)
  para_period <- paste0("CAPTND data for the period ",
                        format(as.Date(month_start), "%B %Y") , " to ", 
                        format(as.Date(month_end), "%B %Y"), ".")
  
  vec_tabs <- c(#"Cover", 
    "Tab 1", "Tab 2", "Tab 3", "Tab 4")
  for(i in 1:length(vec_tabs)){
    writeData(wb, vec_tabs[i], x = para_period, startCol = 2, startRow = 5, headerStyle = style_text)
    addStyle(wb, vec_tabs[i], style = style_text, rows = 2, cols = 5)
    
  }
  
  
  #extract date
  ex_period <- paste0("Source: PHS CAPTND dataset extracted ",
                      format(as.Date(data_analysis_latest_date), "%Y-%m-%d"))
  
  
  vec_tabs <- c("Tab 1", "Tab 2")
  for(i in 1:length(vec_tabs)){
    writeData(wb, vec_tabs[i], x = ex_period, startCol = 2, startRow = 27, headerStyle = style_text)
    
  }
  
  vec_tabs <- c("Tab 3", "Tab 4")
  for(i in 1:length(vec_tabs)){
    writeData(wb, vec_tabs[i], x = ex_period, startCol = 2, startRow = 21, headerStyle = style_text)
    
  }
  
  # save updates to GE - not sure if needed (leaving out for now)
  assign(x = "wb", value = wb, envir = .GlobalEnv)
  
}



