
#############################################.
### Append Age at Referral and Age Groups ###
#############################################. 

# Author: Charlie Smith
# Date: 2023-08-14

# library(phsmethods)

# append_age_vars <- function(df){
#   
#   df_age <- df %>% 
#     group_by(!!sym(patient_id_o)) %>% 
#     mutate(!!sym(age_at_ref_rec_o) := age_calculate(start = !!sym(dob_verified_o), 
#                                                     end = !!sym(ref_rec_date_opti_o), # updated to opti 2024-08-23!
#                                                     units = "years", round_down = TRUE),
#            !!sym(age_group_o) := create_age_groups(x = !!sym(age_at_ref_rec_o), 
#                                                    from = 0, to = 90, by = 5, as_factor = TRUE),
#            .after=!!sym(dob_verified_o))  # is "by = 5" suitable for CAMHS? 
#   
#   message('Age variables added \n')
#   return(df_age)
#   
# }

append_age_vars <- function(df){
  
  df_age <- df %>% 
    group_by(!!sym(patient_id_o)) %>% 
    mutate(
      !!sym(age_at_ref_rec_o) := age_calculate(
        start = !!sym(dob_verified_o), 
        end = !!sym(ref_rec_date_opti_o),
        units = "years", 
        round_down = TRUE
      ),
      
      !!sym(age_group_o) := if (all(is.na(!!sym(age_at_ref_rec_o)))) {
        NA
      } else {
        create_age_groups(
          x = !!sym(age_at_ref_rec_o), 
          from = 0, 
          to = 90, 
          by = 5, 
          as_factor = TRUE
        )
      },
      
      .after = !!sym(dob_verified_o)
    )
  
  message('Age variables added \n')
  return(df_age)
  
}

