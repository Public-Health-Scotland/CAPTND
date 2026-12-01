### Written By Alan Coventry March 2026, edited November 2026

# Remakes the DQ Heatmaps, per HB, so that X axis is previous months instead of HB, and RTT variables are grouped at the top
# Was initially used for HB Action Plans in March / April 2026, as part of their plan to switch off Aggregate & Replace with CAPTND

# 1 - Load function -------------------------------------------------------
source('02_setup/save_df_as_parquet.R') #initial data pull lines 27-47
source('02_setup/swift_column_renamer.R')
source('02_setup/null_to_na.R')
source('04_check_modify/correct_hb_names_simple.R')

source('10_pre_shorewise_dq/pull_captnd_from_db.R')
source('10_pre_shorewise_dq/set_preg_perinatal_stage.R')
source('10_pre_shorewise_dq/fix_dob_issue.R')
source('10_pre_shorewise_dq/format_dates.R')
source('10_pre_shorewise_dq/save_captnd_raw.R')
source('10_pre_shorewise_dq/save_captnd_checked.R')

source('10_pre_shorewise_dq/assess_variables_demo.R')
source('10_pre_shorewise_dq/assess_variables_ref.R')
#source('10_pre_shorewise_dq/assess_variables_ref2.R')
source('10_pre_shorewise_dq/assess_variables_apps.R')
source('10_pre_shorewise_dq/assess_variables_unav.R')
source('10_pre_shorewise_dq/assess_variables_diag.R')
source('10_pre_shorewise_dq/assess_variables_dis.R')
source('10_pre_shorewise_dq/assess_variables_global_imps.R')
source('10_pre_shorewise_dq/fix_treat_lead_zeros.R')
source('10_pre_shorewise_dq/create_error_logs.R')

source('./10_pre_shorewise_dq/dq_reporting/load_functions.R') #loads all functions

# 2 - append_variable_categories / make heatmap structure -------------------------------------------------------

append_variable_categories <- function(df) {
  
  df %>%
    mutate(
      var_cat = case_when(
        variable %in% c(
          "ucpn", "chi", "upi", "ref_date", "ref_rec_date", "ref_acc",
          "act_code_sent_date", "app_date", "app_purpose", "att_status",
          "cancellation_date", "unav_date_end", "unav_date_start"
        ) ~ "RTT Variables",
        
        variable %in% c(
          "sex", "dob", "ethnicity", "looked_after_c", "protection",
          "care_plan_inc", "vet", "att_cat", "preg_perinatal_ref",
          "postcode",
          # "ref_reason", # retired December 2024
          "ref_rej_act", "ref_rej_date", "ref_source", "rej_reason",
          "location", "prof_group", "preg_perinatal_app",
          "treat_group_or_ind_1", "treat_group_or_ind_2", "treat_group_or_ind_3",
          "presenting_prob_1", "presenting_prob_2", "presenting_prob_3",
          "treat_reason_1", "treat_reason_2", "treat_reason_3",
          "unav_days_no", "unav_reason",
          "treat_1", "treat_2", "treat_3",
          "treat_start_date", "cgi_i", "pgi_i", "cgi_s",
          "case_closed_date"
        ) ~ "All other variables",
        
        TRUE ~ NA_character_
      ),
      var_cat = factor(
        var_cat,
        levels = c("RTT Variables", "All other variables")
      )
    )
}


# # Charlies variables
vec_vars <- c("ucpn", "chi", "upi",
              
              "sex", "dob", "ethnicity", "looked_after_c", "protection", "vet", 
              "preg_perinatal_ref", "postcode", 
              
              "ref_date", "ref_rec_date", 
              #"ref_reason", # removed December 2024
              "ref_acc",  "ref_rej_act", 
              "ref_rej_date", "ref_source", "rej_reason", "act_code_sent_date", 
              "care_plan_inc",
              
              "app_date", "app_purpose", "att_cat", "att_status", "cancellation_date", "location", 
              "prof_group", "preg_perinatal_app", "unav_date_start", "unav_date_end", 
              "unav_days_no", "unav_reason", "presenting_prob_1", "presenting_prob_2",
              "presenting_prob_3", 
              
              #"diag_1", "diag_2", "diag_3", # removed December 2024
              "treat_reason_1", "treat_reason_2", "treat_reason_3",
              "treat_1", "treat_2", "treat_3", 
              "treat_group_or_ind_1", "treat_group_or_ind_2", "treat_group_or_ind_3", 
              "treat_start_date", 
              
              
              
              "sex", "dob", "ethnicity", "looked_after_c", "protection", "vet",
              "preg_perinatal_ref", "postcode",
              
              "ref_date", "ref_rec_date",
              #"ref_reason", # removed December 2024
              "ref_acc",  "ref_rej_act",
              "ref_rej_date", "ref_source", "rej_reason", "act_code_sent_date",
              "care_plan_inc",
              
              "app_date", "app_purpose", "att_cat", "att_status", "cancellation_date",
              "location",
              "prof_group", "preg_perinatal_app", "unav_date_start", "unav_date_end",
              "unav_days_no", "unav_reason", "presenting_prob_1", "presenting_prob_2",
              "presenting_prob_3",
              
              #"diag_1", "diag_2", "diag_3", # removed December 2024
              "treat_reason_1", "treat_reason_2", "treat_reason_3",
              "treat_1", "treat_2", "treat_3",
              "treat_group_or_ind_1", "treat_group_or_ind_2", "treat_group_or_ind_3",
              "treat_start_date",
              
              "cgi_i", "pgi_i", "cgi_s",
              
              "case_closed_date")



vec_dataset_types <- c("CAMHS", "PT")
vec_value <- c("known", "missing", "invalid", "not known")


level_order_hb2 <- setdiff(level_order_hb, "NHS Scotland")
level_order_hb3 <- c("NHSScotland", level_order_hb2)
level_order_hb2 <- c("NHS Scotland", level_order_hb2) # set NHSScotland to start of vec


# # heatmap colours - new style - changed 29/05/2025
# colors <- c("90 to 100%" = "#9CC951", # green 80%
#             "70 to 89.9%" = "#B3D7F2", # blue
#             "0 to 69.9%" = "#D26146", # rust 80%
#             "Not submitted" = "white",
#             "Supplementary info*" = "grey85",
#             "Not applicable" = "grey60")
# 
# colors_rev <- c("0%" = "#9CC951", # green 80%
#                 ">0-33%" = "#C1DD93", # green 50%
#                 ">33-66%" = "#B3D7F2", # blue 30%
#                 ">66-99%" = "#E39C8C", # rust 50%
#                 "100%" = "#D26146", # rust 80%
#                 "Not submitted" = "white",
#                 "Supplementary info*" = "grey85",
#                 "Not applicable" = "grey60")
# 
# vec_prop_groupings = c(
#   "0%", ">0-33%", ">33-66%", ">66-99%", "100%", "Not submitted", "Supplementary info*",
#   "Not applicable")


# heatmap colours - previous style - superseded 29/05/2025
colors <- c("0%" = "#D26146", # rust 80%
            ">0-33%" = "#E39C8C", # rust 50%
            ">33-66%" = "#B3D7F2", # blue 30%
            ">66-99%" = "#C1DD93", # green 50%
            "100%" = "#9CC951", # green 80%
            "Not submitted" = "white",
            "Supplementary info*" = "grey85",
            "Not applicable" = "grey60")

colors_rev <- c("0%" = "#9CC951", # green 80%
                ">0-33%" = "#C1DD93", # green 50%
                ">33-66%" = "#B3D7F2", # blue 30%
                ">66-99%" = "#E39C8C", # rust 50%
                "100%" = "#D26146", # rust 80%
                "Not submitted" = "white",
                "Supplementary info*" = "grey85",
                "Not applicable" = "grey60")

vec_prop_groupings = c(
  "0%", ">0-33%", ">33-66%", ">66-99%", "100%", "Not submitted", "Supplementary info*",
  "Not applicable")


# # set text font and size for added text
style_text <- createStyle(fontName = 'Arial', fontSize = 11, halign = "left")
style_date <- createStyle(numFmt = "mmm-yy", fontName = 'Arial', fontSize = 11, halign = "left")
style_count <- createStyle(numFmt = "#,##0", fontName = 'Arial', fontSize = 11, halign = "right")
#style_percent <- createStyle(numFmt = "PERCENT", fontName = 'Arial', fontSize = 11, halign = "right")
style_percent <- createStyle(numFmt = "0.0", fontName = 'Arial', fontSize = 11, halign = "right")
style_percent2 <- createStyle(numFmt = "0.0", fontName = 'Arial', fontSize = 11, halign = "center")
style_header <- createStyle(fontName = 'Arial', fontSize = 11, halign = "right")

source("../../../data/secrets.R")


library(arrow)
library(dplyr)
library(purrr)

process_dq_file <- function(path, run_date) {
  read_parquet(path) |>
    add_proportion_groups() |>
    append_variable_categories() |>
    append_nhsscotland_label_factor() |>
    update_nas_and_zeros() |>
    unique() 
}

# 3 - IMPORT SWIFT SNAPSHOTS  - MUST BE UPDATED EACH TIME THIS IS RUN -------------------------------------------------

df_charts <- map_dfr(
  list(
    
    "2026-11-02" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-11-02/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet",
    "2026-09-25" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-09-25/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet",
    "2026-08-28" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-08-28/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet",
    "2026-07-31" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-07-31/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet",
    "2026-07-10" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-07-10/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet"
    #"2026-05-05" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-05-05/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet"
    #"2026-04-03" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-04-03/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet",
    #"2026-03-03" = "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_2026-03-03/report_creation/data_quality_report/02_dq_report_files/captnd_dq_clean_latest.parquet"    
  ),
  process_dq_file,
  run_date = names(.)
)

#check header months
# #df_charts |>
#   dplyr::distinct(header_date_month) |>
#   dplyr::arrange(header_date_month)


# 4 - Spit out Heatmaps

create_heatmap_known <- function(df, chart_value){
  
  df |>
    dplyr::filter(value == chart_value) |>
    dplyr::mutate(
      variable = forcats::fct_rev(variable),
      # make sure dates are ordered and display nicely
      header_date_month = as.Date(header_date_month),
      header_date_month_f = factor(
        format(header_date_month, "%b %Y"),
        levels = format(sort(unique(header_date_month)), "%b %Y")
      )
    ) |>
    ggplot2::ggplot(ggplot2::aes(x = header_date_month_f, y = variable, fill = prop_group)) +
    ggplot2::geom_tile(width = 1, height = 1, linewidth = .25, color = "black") +
    ggplot2::geom_text(ggplot2::aes(label = proportion), size = 2) +
    ggplot2::scale_fill_manual(values = colors, name = "Known\nRecords (%)", drop = FALSE) +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, vjust = 0.5, hjust = 0),
      legend.key = ggplot2::element_rect(fill = "white", colour = "black"),
      plot.caption = ggplot2::element_text(hjust = 0),
      strip.text.y.right = ggplot2::element_text(angle = 0)
    ) +
    ggplot2::facet_grid(var_cat ~ dataset_type, scales = "free", space = "free") +
    ggplot2::labs(
      title = paste0("Proportion of 'known' records by month and dataset type (submissions)"),
      subtitle = "Known records = valid and meaningful values",
      x = NULL,
      y = "Variables",
      caption = "\n*'Supplementary info' refers to data items that will only apply to a limited number of submitted records."
    )
}




# Output directory (UNC path)
data_quality_report_dir <- "//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/data/RTT_testing/RTT_Action_Plan_Heatmaps"
# 
# if (!dir.exists(data_quality_report_dir)) {
#   dir.create(data_quality_report_dir, recursive = TRUE)
# }

# Get the 16 HB names
hb_list <- sort(unique(df_charts$hb_name))

# Helper to make safe object/file names
sanitize_name <- function(x) {
  x <- tolower(x)
  x <- gsub("&", "and", x)
  x <- gsub("[^a-z0-9]+", "_", x)   # replace non-alnum with underscores
  x <- gsub("^_|_$", "", x)         # trim leading/trailing underscores
  x
}

for (hb in hb_list) {
  
  hb_safe <- sanitize_name(hb)
  
  # Create chart object name like: chart_known_nhs_ayrshire_arran
  chart_obj_name <- paste0("chart_known_", hb_safe)
  
  # Build the plot (filter to a single HB so x can just be hb_name)
  p <- create_heatmap_known(
    df          = df_charts[df_charts$hb_name == hb, ],
    chart_value = "known"#,
    #hb_col      = hb_name
  )
  
  # Assign into the global environment with the required name
  assign(chart_obj_name, p, envir = .GlobalEnv)
  
  # Save to PNG
  out_file <- file.path(data_quality_report_dir, paste0(chart_obj_name, ".png"))
  
  ggsave(
    filename = out_file,
    plot     = p,
    device   = "png",
    width    = 17,
    height   = 10,
    units    = "in",
    dpi      = 300
  )
}
