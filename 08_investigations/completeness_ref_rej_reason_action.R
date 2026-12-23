
df_check_rej_act <- df |>
  filter(!is.na(ref_rej_date)) |>
  group_by(referral_month, ref_rej_act) |>
  summarise(count = n()) |>
  group_by(referral_month) |>
  mutate(total = sum(count),
         prop = round(count/total*100, 2),
         ref_rej_act = as.character(ref_rej_act),
         ref_rej_act = case_when(is.na(ref_rej_act) ~ 'Data missing',
                                 TRUE ~ ref_rej_act))

df_check_rej_reason <- df |>
  filter(!is.na(ref_rej_date)) |>
  group_by(referral_month, ref_rej_reason) |>
  summarise(count = n()) |>
  group_by(referral_month) |>
  mutate(total = sum(count),
         prop = round(count/total*100, 2),
         ref_rej_reason = as.character(ref_rej_reason),
         ref_rej_reason = case_when(is.na(ref_rej_reason) ~ 'Data missing',
                                 TRUE ~ ref_rej_reason))


df_check_rej_act %>% 
  ggplot(aes(x = referral_month, y = count, colour = factor(ref_rej_act), group = factor(ref_rej_act))) +
  geom_line(linewidth = 0.7, na.rm = TRUE) +
  geom_point(size = 0.8, na.rm = TRUE) +
  scale_colour_manual(name = "ref_rej_act", values = c("#83BB26", "#3F3685", "#9B4393", "#948DA3",
                                                       "#0078D4", "#1E7F84", "#6B5C85", "#C73918")) +
  scale_x_date(date_breaks = "6 month", date_labels = "%b %Y", expand = expansion(mult = c(0.01, 0.02))) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"),
        plot.title = element_text(face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))  

df_check_rej_reason %>% 
  ggplot(aes(x = referral_month, y = count, colour = factor(ref_rej_reason), group = factor(ref_rej_reason))) +
  geom_line(linewidth = 0.7, na.rm = TRUE) +
  geom_point(size = 0.8, na.rm = TRUE) +
  scale_colour_manual(name = "ref_rej_reason", values = c("#83BB26", "#3F3685", "#9B4393", "#948DA3",
                                                       "#0078D4", "#1E7F84", "#6B5C85", "#C73918")) +
  scale_x_date(date_breaks = "6 month", date_labels = "%b %Y", expand = expansion(mult = c(0.01, 0.02))) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"),
        plot.title = element_text(face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))  

