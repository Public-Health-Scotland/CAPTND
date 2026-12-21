####################################################.
### Generate figures for re-referral publication ###
####################################################.

# Author: Luke Taylor
# Date: 2026-12-18

# Step 1: Enter last month of data to include in publication --------------

month_end <- "2026-09-01"

df <- read_parquet(paste0(root_dir,'/swift_glob_completed_rtt.parquet')) |> 
  filter(header_date <= month_end)

# Step 2 - Run these scripts in sequence ----------------------------------
source("./07_publication/script/chapters/2_load_functions.R")
source("./07_publication/script/chapters/3_set_constants.R")

#source first contact DNA calculation scripts
source('./07_publication/investigations/march_27_additions/summarise_re_refs.R')
source('./07_publication/investigations/march_27_additions/summarise_reref_rej_action_reason_data.R')


# 3 - Analyse Data --------------------------------------------------------

re_referral_totals(df)
re_referral_rej_act_reason(df)

# 4 - Create report -------------------------------------------------------
source('./07_publication/investigations/march_27_additions/update_re_ref_dt_values.R')
source('./07_publication/investigations/march_27_additions/update_re_ref_dt_wording.R')
source('./07_publication/investigations/march_27_additions/protect_re_ref_worksheets.R')
source('./07_publication/investigations/march_27_additions/compile_re_ref_pub_dt.R')

# 5 - Create data tables --------------------------------------------------
compile_re_ref_pub_data_tables(dataset_choice = "CAMHS")
compile_re_ref_pub_data_tables(dataset_choice = "PT")






