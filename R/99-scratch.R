# Temporary exploration only. Finalised analyses are in scripts 00-06.

# some numbers for discussion section 
framework %>%
  summarise(
    n_zero = sum(ecological_value == 0),
    pct_zero = round(100 * mean(ecological_value == 0), 1),
    n_zero_low_risk = sum(ecological_value == 0 & risk_scale == 1)
  )

framework %>%
  filter(risk_scale == 1) %>%
  summarise(
    n_low_risk = n(),
    n_low_value = sum(ecological_value <= 3),
    pct_low_value = round(100 * mean(ecological_value <= 3), 1),
    min_value = min(ecological_value),
    max_value = max(ecological_value)
  )

framework %>%
  mutate(value_group = case_when(
    ecological_value <= 3 ~ "Low",
    ecological_value <= 5 ~ "Medium",
    TRUE ~ "High"
  )) %>%
  count(risk_scale, value_group) %>%
  pivot_wider(names_from = value_group, values_from = n, values_fill = 0)


framework %>%
  filter(action == "Prioritise removal", stability == "Mobile", degradation =="High", risk_scale =="5") %>%
  select(dfg_id, dfg_type, stability,  degradation,
         risk_scale, coral_recruits, cover_hard_coral,
         combined_benthic_richness, fauna_abundance,
         ecological_value, action) %>%
  View()
#net 29 or 72, which is even better instead of net 30


framework %>%
  filter(action == "Monitor") %>%
  select(dfg_id, dfg_type, stability,  degradation,
         risk_scale, coral_recruits, cover_hard_coral,
         combined_benthic_richness, fauna_abundance,
         ecological_value, action) %>%
  View()


#net 100 might be better instead of 45 in the figure
