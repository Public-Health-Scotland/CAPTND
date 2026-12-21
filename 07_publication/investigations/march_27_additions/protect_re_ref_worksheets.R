######################################.
### Protect re-referral worksheets ###
######################################.

# Author: Luke Taylor
# Date: 2026-12-18

protect_re_ref_worksheets <- function(wb){
  
  # Cover
  protectWorksheet(wb, sheet = "Cover", protect = TRUE, lockFormattingCells = FALSE,
                   lockFormattingColumns = FALSE, lockInsertingColumns = TRUE,
                   lockDeletingColumns = TRUE, lockObjects = TRUE,
                   lockSelectingUnlockedCells = FALSE, lockSelectingLockedCells = TRUE,
                   lockAutoFilter = FALSE, password = NULL)
  
  addStyle(wb, "Cover", style = createStyle(locked = FALSE),
           cols = 2, rows = 13:16, 
           stack = TRUE)
  addStyle(wb, "Cover", style = createStyle(locked = FALSE),
           cols = 1, rows = 1, 
           stack = TRUE)
  addStyle(wb, "Cover", style = createStyle(locked = FALSE),
           cols = 2, rows = 19, 
           stack = TRUE)
  
  
  # Tab 1
  protectWorksheet(wb, sheet = "Tab 1", protect = TRUE, lockFormattingCells = FALSE,
                   lockFormattingColumns = FALSE, lockInsertingColumns = TRUE,
                   lockDeletingColumns = TRUE, lockObjects = FALSE,
                   lockSelectingUnlockedCells = FALSE, lockSelectingLockedCells = TRUE,
                   lockAutoFilter = FALSE, password = NULL)
  
  addStyle(wb, "Tab 1", style = createStyle(locked = FALSE), cols = 1, rows = 1, stack = TRUE)
  
  # Tab 1 Data
  sheetVisibility(wb)[3] <- "hidden"
  
  # Tab 2
  protectWorksheet(wb, sheet = "Tab 2", protect = TRUE, lockFormattingCells = FALSE,
                   lockFormattingColumns = FALSE, lockInsertingColumns = TRUE,
                   lockDeletingColumns = TRUE, lockObjects = FALSE,
                   lockSelectingUnlockedCells = FALSE, lockSelectingLockedCells = TRUE,
                   lockAutoFilter = FALSE, password = NULL)
  
  addStyle(wb, "Tab 2", style = createStyle(locked = FALSE), cols = 1, rows = 1, stack = TRUE)
  
  # Tab 2 Data
  sheetVisibility(wb)[5] <- "hidden"
  
  # Tab 3
  protectWorksheet(wb, sheet = "Tab 3", protect = TRUE, lockFormattingCells = FALSE,
                   lockFormattingColumns = FALSE, lockInsertingColumns = TRUE,
                   lockDeletingColumns = TRUE, lockObjects = FALSE,
                   lockSelectingUnlockedCells = FALSE, lockSelectingLockedCells = TRUE,
                   lockAutoFilter = FALSE, password = password_strong)
  
  addStyle(wb, "Tab 3", style = createStyle(locked = FALSE), cols = 1, rows = 1, stack = TRUE)
  addStyle(wb, "Tab 3", style = createStyle(locked = FALSE), cols = 3, rows = 11, stack = TRUE)
  
  # Tab 3 Data
  sheetVisibility(wb)[7] <- "hidden" # previously "veryHidden
  
  # Tab 4
  protectWorksheet(wb, sheet = "Tab 4", protect = TRUE, lockFormattingCells = FALSE,
                   lockFormattingColumns = FALSE, lockInsertingColumns = TRUE,
                   lockDeletingColumns = TRUE, lockObjects = FALSE,
                   lockSelectingUnlockedCells = FALSE, lockSelectingLockedCells = TRUE,
                   lockAutoFilter = FALSE, password = password_strong)
  
  addStyle(wb, "Tab 4", style = createStyle(locked = FALSE), cols = 1, rows = 1, stack = TRUE)
  addStyle(wb, "Tab 4", style = createStyle(locked = FALSE), cols = 3, rows = 11, stack = TRUE)
  
  # Tab 4 Data
  sheetVisibility(wb)[9] <- "hidden" # previously "veryHidden
  
  # Lookups
  sheetVisibility(wb)[10] <- "hidden" # previously "veryHidden
  
  # save updates to GE - not sure if needed (leaving out for now)
  assign(x = "wb", value = wb, envir = .GlobalEnv)
  
}




