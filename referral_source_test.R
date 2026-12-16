# Wrangle Data


all_appointments_simd_filtered2 <- all_appointments_simd_no_filter |> 
  filter(#referral_type %in% c(1,2),
    !is.na(hb2019)) |> 
  left_join(specialty_lookup) |> 
  mutate(date_year = year(clinic_date)) |> 
  mutate(selections = case_when(specialty %in% select_specialties ~ "Mental Health",
                                TRUE ~ "Other"),
         simd_quintile = factor(simd_quintile)) |> 
  filter(specialty %in% keep_specialties_list) |> 
  left_join(prac_names_join, by = c("gp_practice_code" = "practice_code")) |> 
  mutate(location = "Scotland")

#### Create area dataframes and combine
filt_prac2 <- all_appointments_simd_filtered2 |>
  mutate(gp_practice_code == str_remove(gp_practice_code, " ")) |> 
  filter(gp_practice_code %in% c("16211", " 16211")) |> 
  mutate(location = "The Tweed")

filt_hscp2 <- all_appointments_simd_filtered2 |>
  mutate(gp_practice_code == str_remove(gp_practice_code, " ")) |> 
  filter(hscp2019 == "S37000025") |> 
  mutate(location = "Scottish Borders")

all_appointments_simd2 <- all_appointments_simd_filtered2 |> 
  bind_rows(filt_prac2) |> 
  bind_rows(filt_hscp2)


### test new / return counts - Scotland
check_scotland_type <- all_appointments_simd_filtered2 |> 
  clean_names() |> 
  group_by(hscp2019, referral_type) |> 
  summarise(total_appointments = sum(total_appointments)) |> 
  ungroup()

check_scotland_type_chart <- check_scotland_type |> 
  plot_ly(x = ~total_appointments,
          y = ~hscp2019,
          color = ~referral_type,
          colors = chart_cols,
          type = 'bar') %>%
  layout(barmode = 'stack',
         xaxis = list(title = "Appointments"),
         yaxis = list(title = ""),
         hovermode = "y unified")
#########

# appointments arrival type

referral_type_count_arr2 <- all_appointments_simd2 |> 
  clean_names() |> 
  filter(clinic_attendance == 1) |>
  group_by(location, referral_type) |> 
  summarise(total_appointments = sum(total_appointments)) |>
  ungroup() |> 
  group_by(location) |> 
  mutate(total = sum(total_appointments)) |> 
  ungroup() |> 
  mutate(referral_type_name = case_when(referral_type == 1 ~ "New Outpatient: Consultation and 
Management",
                                        referral_type == 2 ~ "New Outpatient: : Consultation only",
                                        referral_type == 3 ~ "Follow-up/Return Outpatient"),
         percentage = total_appointments / total)

referral_type_count_chart_arr2 <- referral_type_count_arr2 |> 
  plot_ly(x = ~percentage,
          y = ~location,
          color = ~referral_type_name,
          colors = chart_cols,
          type = 'bar') %>%
  layout(barmode = 'stack',
         xaxis = list(title = "Appointments", 
                      tickformat = ".0%"),
         yaxis = list(title = ""),
         hovermode = "y unified")


referral_type_count_dna2 <- all_appointments_simd2 |> 
  clean_names() |> 
  filter(clinic_attendance == 8) |>
  group_by(location, referral_type) |> 
  summarise(total_appointments = sum(total_appointments)) |>
  ungroup() |> 
  group_by(location) |> 
  mutate(total = sum(total_appointments)) |> 
  ungroup() |> 
  mutate(referral_type_name = case_when(referral_type == 1 ~ "New Outpatient: Consultation and 
Management",
                                        referral_type == 2 ~ "New Outpatient: : Consultation only",
                                        referral_type == 3 ~ "Follow-up/Return Outpatient"),
         percentage = total_appointments / total)

referral_type_count_chart_dna2 <- referral_type_count_dna2 |> 
  plot_ly(x = ~percentage,
          y = ~location,
          color = ~referral_type_name,
          colors = chart_cols,
          type = 'bar') %>%
  layout(barmode = 'stack',
         xaxis = list(title = "Appointments", 
                      tickformat = ".0%"),
         yaxis = list(title = ""),
         hovermode = "y unified")
