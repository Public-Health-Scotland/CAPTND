###############################################################################################.
##### Re-referrals for publication - Total re-referrals + number of accepted re-referrals #####.
#### within 12 months of an initial non-accepted referral excluding digi referrals        #####.
###############################################################################################.

# Author: Luke Taylor
# Date: 2026-12-17

re_referral_totals_excl_digi <- function(df){

#publication period
month_end <- as.Date("2026-09-01")
month_start <- as.Date(month_end - months(14))

#follow up period
follow_up_end <- as.Date(ceiling_date(month_end, "month") - days(1) - months(12)) 
follow_up_start <- as.Date(month_start - months(12))

df_single_row <- df |> 
  lazy_dt() |> 
  group_by(!!!syms(data_keys)) |> 
  slice(1) |> 
  ungroup() |> 
  as.data.frame() |> 
  add_sex_description() |> 
  tidy_age_group_order() |>
  remove_borders_int_refs()

# all patient re-referrals within 12 months in dataset 
all_re_referrals <- df_single_row |>
  select(dataset_type, hb_name, ucpn, chi, ref_rec_date_opti, ref_acc_last_reported, 
         ref_rej_date, ref_rej_reason, ref_rej_act) |>
  distinct() |>
  arrange(chi, ref_rec_date_opti) |>
  group_by(dataset_type, hb_name, chi) |>
  mutate(count = n_distinct(ucpn)) |> ungroup() |>
  filter(count >= 2)

#digital therpay referrals with no appt activity
digi_refs <- df_single_row |>
  filter(has_act_code_sent_date == TRUE,
         has_any_app_date == FALSE) |>
  lazy_dt() |> 
  group_by(!!!syms(data_keys)) |> 
  arrange(dataset_type, hb_name, ucpn) |>
  fill(act_code_sent_date, .direction = "updown") |>
  slice(1) |> 
  ungroup() |> 
  as.data.frame() |>
  select(dataset_type, hb_name, ucpn, chi, ref_rec_date_opti, ref_acc_last_reported, 
         act_code_sent_date, ref_rej_date, ref_rej_reason, ref_rej_act) |>
  filter(act_code_sent_date >= month_start & act_code_sent_date <= month_end) |>
  mutate(flag = 1)

#join digital referrals with no activity
re_referrals_excl_digi_only <- all_re_referrals |>
  left_join(digi_refs, by = c("dataset_type", "hb_name", "ucpn", "chi", "ref_rec_date_opti",
                              "ref_acc_last_reported", "ref_rej_date", "ref_rej_reason", "ref_rej_act")) |>
  filter(is.na(flag))

#re-referrals within 12 months that have taken place during 15 month publication period 
all_re_ref_pub_period <- re_referrals_excl_digi_only |>
  group_by(dataset_type, hb_name, chi) |>
  arrange(ref_rec_date_opti, .by_group = TRUE) |>
  mutate(last_ref_date = lag(ref_rec_date_opti),
         last_acc_status = lag(ref_acc_last_reported),
         last_ref_rej_reason = lag(ref_rej_reason),
         last_ref_rej_action = lag(ref_rej_act)) |>
  filter(ref_rec_date_opti >= month_start & ref_rec_date_opti <= month_end,
         last_ref_date >= follow_up_start,
         last_ref_date >= ref_rec_date_opti %m-% months(12),
         !is.na(last_ref_date)) |> ungroup()

#all re-referrals during 15 month publication period - DENOMINATOR
re_ref_denominator <- all_re_ref_pub_period |>
  group_by(dataset_type, hb_name) |>
  summarise(total = n()) |> ungroup()

#all accepted re-referrals following a non-accepted referral during 15 month publication period - NUMERATOR
re_ref_numerator <- all_re_ref_pub_period |>
  filter(ref_acc_last_reported == 1 & last_acc_status == 2) |>
  group_by(dataset_type, hb_name) |>
  summarise(count = n()) |> ungroup()

#all referrals
all_referrals <- read_parquet(paste0(non_acc_dir, "non_acceptance_summary_", "quarter_hb.parquet")) |> 
  ungroup() |>
  select(quarter_ending, dataset_type, hb_name, total) |>
  distinct() |>
  group_by(dataset_type, hb_name) |>
  mutate(pub_total = sum(total)) |>
  select(-quarter_ending, -total) |>
  distinct()

#proportion of re-referrals that were accepted following previous non-acceptance
re_ref_rate <- re_ref_denominator |>
  left_join(re_ref_numerator, by = c("dataset_type", "hb_name")) |>
  mutate(count = case_when(is.na(count) ~ 0,
                           TRUE ~ count)) |>
  group_by(dataset_type) %>%
  bind_rows(summarise(.,
                      across(where(is.numeric), sum),
                      across(!!sym(hb_name_o), ~"NHS Scotland"),
                      .groups = "drop")) |>
  mutate(prop = round(count/total*100, 1)) |>
  select(dataset_type, hb_name, tot_re_refs = total, rej_accept_re_refs = count, prop) |>
  #write.xlsx("//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/data/re_referral_rate_data.xlsx")
  save_as_parquet(paste0("//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_",data_analysis_latest_date, "/shorewise_publication/data/referrals/rej_accept_re_referrals_excl_digi"))

#proportion of total referrals that were re-referrals
total_refs <- all_referrals |>
  left_join(re_ref_denominator, by = c("dataset_type", "hb_name")) |>
  group_by(dataset_type) %>%
  mutate(total = case_when(is.na(total) & hb_name == 'NHS Scotland' ~ sum(total, na.rm = TRUE),
                           TRUE ~ total), 
         prop = round(total/pub_total*100, 1)) |>
  select(dataset_type, hb_name, tot_refs = pub_total, tot_re_refs = total, prop) |>
  #write.xlsx("//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/data/total_re_referral_rate_data.xlsx")
  save_as_parquet(paste0("//PHI_conf/MentalHealth5/CAPTND/CAPTND_shorewise/output/analysis_",data_analysis_latest_date, "/shorewise_publication/data/referrals/total_re_referrals_excl_digi"))

}
  