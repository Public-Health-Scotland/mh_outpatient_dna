# Wrangle Data

#check clinic attendance codes
clinic_attendance_codes <- all_appointments_raw |> 
  clean_names() |> 
  distinct(clinic_attendance)


# create filter for specialties with over 20 appointments
keep_specialties_list <- all_appointments_raw |> 
  clean_names() |> 
  # mutate(gp_practice_code = str_remove(gp_practice_code, " ")) |> 
  # left_join(prac_names_join, by = c("gp_practice_code" = "practice_code")) |> 
  filter(gp_practice_code %in% c(' 16211', '16211')) |> 
  filter(referral_type %in% c(1,2)) |> 
  group_by(specialty) %>%
  summarise(total_appointments = sum(total_appointments)) %>%
  ungroup() |> 
  filter(total_appointments >= 20) |>
  pull(specialty) 


# Wrangle -----------------------------------------------------------------

## all appoitnemnts for summary chart

# all_appointments <- all_appointments_total_raw |> 
#   clean_names() |> 
#   left_join(specialty_lookup) |> 
#   mutate(selections = case_when(specialty %in% select_specialties ~ "Mental Health",
#                                 TRUE ~ "Other"))
# 
# all_specialties_chart <- plot_ly(data = all_appointments,
#                                  x = ~total_appointments,
#                                  y = ~specialty_description,
#                                  color = ~selections,
#                                  colors = chart_cols,
#                                  type = 'bar') %>%
#   layout(xaxis = list(title = "Appointments"),
#          yaxis = list(title = "Specialty", 
#                       categoryorder = "total ascending"),
#          hovermode = "y unified")


all_appointments_simd_filtered_scot <- all_appointments_simd |> 
  filter(#referral_type %in% c(1,2),
    !is.na(hb2019)) |> 
  left_join(specialty_lookup) |> 
  mutate(date_year = year(clinic_date)) |> 
  mutate(selections = case_when(specialty %in% select_specialties ~ "Mental Health",
                                TRUE ~ "Other"),
         simd_quintile = factor(simd_quintile)) |> 
  filter(specialty %in% keep_specialties_list) |> 
  mutate(gp_practice_code = str_remove(gp_practice_code, " ")) |> 
  left_join(prac_names_join, by = c("gp_practice_code" = "practice_code")) |> 
  mutate(location = "Scotland")

#### Create area dataframes and combine
filt_prac <- all_appointments_simd_filtered_scot |>
  mutate(gp_practice_code = str_remove(gp_practice_code, " ")) |> 
  filter(gp_practice_code %in% c("16211", " 16211")) |> 
  mutate(location = "The Tweed")

filt_hscp <- all_appointments_simd_filtered_scot |>
  mutate(gp_practice_code = str_remove(gp_practice_code, " ")) |> 
  filter(hscp2019 == "S37000025") |> 
  mutate(location = "Scottish Borders")

all_appointments_simd_filtered_all <- all_appointments_simd_filtered_scot |> 
  bind_rows(filt_prac) |> 
  bind_rows(filt_hscp)

all_appointments_simd_filtered <- all_appointments_simd_filtered_all |> 
  filter(referral_type %in% c(1,2))


### test new / return counts - Scotland
check_scotland_type <- all_appointments_simd_filtered_scot |> 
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
# total (arrived + DNA)



referral_type_count_total <- all_appointments_simd_filtered_all |> 
  clean_names() |> 
  group_by(location, referral_type) |> 
  summarise(total_appointments = sum(total_appointments)) |>
  ungroup() |> 
  group_by(location) |> 
  mutate(total = sum(total_appointments)) |> 
  ungroup() |> 
  mutate(referral_type_name = case_when(referral_type == 1 ~ "New Outpatient: Consultation and Management",
                                        referral_type == 2 ~ "New Outpatient: : Consultation only",
                                        referral_type == 3 ~ "Follow-up/Return Outpatient"),
         percentage = total_appointments / total) |> 
  mutate(appointment_status = "Total",
         referral_type_name = factor(
           referral_type_name,
           levels = c(
             "New Outpatient: Consultation and Management",
             "Follow-up/Return Outpatient"
           )))



referral_type_count_chart_total <- referral_type_count_total |>
#   mutate(referral_type_name = factor(
#     referral_type_name,
#     levels = c("New Outpatient: Consultation and
# \nManagement", "Follow-up/Return Outpatient"))) |>
  plot_ly(x = ~percentage,
          y = ~location,
          color = ~referral_type_name,
          colors = chart_cols,
          type = 'bar') %>%
  layout(barmode = 'stack',
         legend = list(traceorder = "normal"),
         xaxis = list(title = "Percentage",
                      tickformat = ".0%"),
         yaxis = list(title = ""),
         hovermode = "y unified")


## arrived
referral_type_count_arr <- all_appointments_simd_filtered_all |> 
  clean_names() |> 
  filter(clinic_attendance == 1) |>
  group_by(location, referral_type) |> 
  summarise(total_appointments = sum(total_appointments)) |>
  ungroup() |> 
  group_by(location) |> 
  mutate(total = sum(total_appointments)) |> 
  ungroup() |> 
  mutate(referral_type_name = case_when(referral_type == 1 ~ "New Outpatient: Consultation and Management",
                                        referral_type == 2 ~ "New Outpatient: : Consultation only",
                                        referral_type == 3 ~ "Follow-up/Return Outpatient"),
         percentage = total_appointments / total) |> 
  mutate(appointment_status = "Arrived",
         referral_type_name = factor(
           referral_type_name,
           levels = c(
             "New Outpatient: Consultation and Management",
             "Follow-up/Return Outpatient"
           )))


referral_type_count_chart_arr <- referral_type_count_arr |> 
  plot_ly(x = ~percentage,
          y = ~location,
          color = ~referral_type_name,
          colors = chart_cols,
          type = 'bar') %>%
  layout(barmode = 'stack',
         legend = list(traceorder = "normal"),
         xaxis = list(title = "Percentage", 
                      tickformat = ".0%"),
         yaxis = list(title = ""),
         hovermode = "y unified")


referral_type_count_dna <- all_appointments_simd_filtered_all |> 
  clean_names() |> 
  filter(clinic_attendance == 8) |>
  group_by(location, referral_type) |> 
  summarise(total_appointments = sum(total_appointments)) |>
  ungroup() |> 
  group_by(location) |> 
  mutate(total = sum(total_appointments)) |> 
  ungroup() |> 
  mutate(referral_type_name = case_when(referral_type == 1 ~ "New Outpatient: Consultation and Management",
                                        referral_type == 2 ~ "New Outpatient: : Consultation only",
                                        referral_type == 3 ~ "Follow-up/Return Outpatient"),
         percentage = total_appointments / total) |> 
  mutate(appointment_status = "DNA",
         referral_type_name = factor(
           referral_type_name,
           levels = c(
             "New Outpatient: Consultation and Management",
             "Follow-up/Return Outpatient"
           )))

referral_type_count_chart_dna <- referral_type_count_dna |> 
  plot_ly(x = ~percentage,
          y = ~location,
          color = ~referral_type_name,
          colors = chart_cols,
          type = 'bar') %>%
  layout(barmode = 'stack',
         legend = list(traceorder = "normal"),
         xaxis = list(title = "Percentage", 
                      tickformat = ".0%"),
         yaxis = list(title = ""),
         hovermode = "y unified")



# all counts together 

referral_type_count_all <- referral_type_count_total |> 
  bind_rows(referral_type_count_arr, referral_type_count_dna) |> 
  filter(location == "The Tweed")

referral_type_count_chart_number <- referral_type_count_all |> 
  plot_ly(x = ~total_appointments,
          y = ~appointment_status,
          color = ~referral_type_name,
          colors = chart_cols,
          type = 'bar') %>%
  layout(barmode = 'stack',
         legend = list(traceorder = "normal"),
         xaxis = list(title = "Appointments",
         tickformat = ","),
         yaxis = list(title = "Status",
                      categoryorder = "array",
                      categoryarray = c("DNA", 
                                        "Arrived", 
                                        "Total")),
         hovermode = "y unified")




#testing 

# referral_type_count_total1 <- referral_type_count_total |>
#   mutate(
#     referral_type_name = factor(
#       referral_type_name,
#       levels = c(
#         "New Outpatient: Consultation and Management",
#         "Follow-up/Return Outpatient"
#       )
#     )
#   )
# 
# referral_type_count_chart_total_chart <- referral_type_count_total1 |>
#   plot_ly(
#     x = ~percentage,
#     y = ~location,
#     color = ~referral_type_name,
#     colors = chart_cols,
#     type = "bar"
#   ) |>
#   layout(
#     barmode = "stack",
#     legend = list(traceorder = "normal")
#   )

###################


## all appointments by Year and SIMD
#all_appointments_simd <- all_appointments_raw |> 
#  bind_rows(all_appointments_raw_borders) |>
#  bind_rows(all_appointments_raw_scotland) |> 
#  clean_names() |> 
#  filter(referral_type %in% c(1,2)) |> 
#  left_join(
#    simd_lookup,
#    by = "dr_postcode"
#  ) |> 
#  left_join(specialty_lookup) |> 
#  mutate(date_year = year(clinic_date)) |> 
#  mutate(selections = case_when(specialty %in% select_specialties ~ "Mental Health",
#                                TRUE ~ "Other"),
#         simd_quintile = factor(simd_quintile)) |> 
#  filter(specialty %in% keep_specialties_list)
#


# Practice DNA Rate
all_dna_summary <- all_appointments_simd_filtered %>%
  group_by(location) %>%
  summarise(total_appointments =  sum(total_appointments),
            dna_count = sum(clinic_attendance == 8, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dna_percent = percent(dna_count / total_appointments, .1)) %>%
  arrange(desc(dna_percent)) 

#specialty
#mental health group
all_spec_simd_summary_mh <- all_appointments_simd_filtered %>%
  # filter(location == "The Tweed") |> 
  filter(specialty %in% select_specialties) |> 
  mutate(specialty_description = "Mental Health (Grouped)",
         selections = "Mental Health (Grouped)") |> 
  group_by(location, specialty_description, selections) %>%
  summarise(total_appointments = sum(total_appointments),
            dna_count = sum(clinic_attendance == 8, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dna_percent_chart = dna_count / total_appointments,
         dna_percent = percent(dna_count / total_appointments, .1)) %>%
  arrange(desc(dna_percent)) 

#all specialties group
all_spec_simd_summary_all <- all_appointments_simd_filtered %>% 
  mutate(specialty_description = "All Specialties",
         selections = "All Specialties") |> 
  group_by(location, specialty_description, selections) %>%
  summarise(total_appointments = sum(total_appointments),
            dna_count = sum(clinic_attendance == 8, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dna_percent_chart = dna_count / total_appointments,
         dna_percent = percent(dna_count / total_appointments, .1)) %>%
  arrange(desc(dna_percent)) 

#standard names group
all_spec_simd_summary <- all_appointments_simd_filtered %>%
  group_by(location, specialty_description, selections) %>%
  summarise(total_appointments = sum(total_appointments),
            dna_count = sum(clinic_attendance == 8, na.rm = TRUE),
            arr_count = sum(clinic_attendance == 1, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dna_percent_chart = dna_count / total_appointments,
         dna_percent = percent(dna_count / total_appointments, .1)) %>%
  arrange(desc(dna_percent)) |> 
  bind_rows(all_spec_simd_summary_mh, all_spec_simd_summary_all) |> 
  filter(location == "The Tweed") 

all_specialties_chart <- all_spec_simd_summary |> 
  filter(!specialty_description %in% c("All Specialties", "Mental Health (Grouped)")) |> 
  plot_ly(x = ~total_appointments,
          y = ~specialty_description,
          color = ~selections,
          colors = chart_cols,
          type = 'bar') %>%
  layout(xaxis = list(title = "Appointments"),
         yaxis = list(title = "Specialty", 
                      categoryorder = "total ascending"),
         hovermode = "y unified")

all_specialties_arr_chart <- all_spec_simd_summary |> 
  filter(!specialty_description %in% c("All Specialties", "Mental Health (Grouped)")) |> 
  plot_ly(x = ~arr_count,
          y = ~specialty_description,
          color = ~selections,
          colors = chart_cols,
          type = 'bar') %>%
  layout(xaxis = list(title = "Appointments"),
         yaxis = list(title = "Specialty", 
                      categoryorder = "total ascending"),
         hovermode = "y unified")

# all spec - DNAs
all_specialties_dna_chart <- all_spec_simd_summary |> 
  filter(!specialty_description %in% c("All Specialties", "Mental Health (Grouped)")) |> 
  plot_ly(x = ~dna_count,
          y = ~specialty_description,
          color = ~selections,
          colors = chart_cols,
          type = 'bar') %>%
  layout(xaxis = list(title = "Appointments"),
         yaxis = list(title = "Specialty", 
                      categoryorder = "total ascending"),
         hovermode = "y unified")


# DNA Percentage 
all_specialties_dnaper_chart <- plot_ly(data = all_spec_simd_summary,
                                        x = ~dna_percent_chart,
                                        y = ~specialty_description,
                                        color = ~selections,
                                        colors = chart_cols,
                                        type = 'bar') %>%
  layout(xaxis = list(title = "Appointments",
                      tickformat = ".0%" ),
         yaxis = list(title = "Specialty", 
                      categoryorder = "total ascending"),
         hovermode = "y unified")


# Specialty + Year + SIMD
all_spec_simd_year_mh <- all_appointments_simd_filtered %>%
  filter(specialty %in% select_specialties) |> 
  mutate(specialty_description = "Mental Health (Grouped)") |> 
  group_by(location, date_year, specialty_description, simd_quintile) %>%
  summarise(total_appointments = sum(total_appointments),
            dna_count = sum(clinic_attendance == 8, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dna_percent = percent(dna_count / total_appointments, .1)) %>%
  arrange(desc(dna_percent)) 

all_spec_simd_year_all <- all_appointments_simd_filtered %>%
  mutate(specialty_description = "All Specialties") |> 
  group_by(location, date_year, specialty_description, simd_quintile) %>%
  summarise(total_appointments = sum(total_appointments),
            dna_count = sum(clinic_attendance == 8, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dna_percent = percent(dna_count / total_appointments, .1)) %>%
  arrange(desc(dna_percent)) 


all_spec_simd_year <- all_appointments_simd_filtered %>%
  group_by(location, date_year, specialty_description, simd_quintile) %>%
  summarise(total_appointments = n(),
            dna_count = sum(clinic_attendance == 8, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(dna_percent = percent(dna_count / total_appointments, .1)) %>%
  arrange(desc(dna_percent)) |> 
  bind_rows(all_spec_simd_year_all, all_spec_simd_year_mh) 


mh_group_selection <- all_appointments_simd_filtered |> 
  filter(selections == "Mental Health") |> 
  distinct(specialty_description) |> 
  pull()

#test table to check formatting
all_spec_simd_dnaper_pivot <- all_spec_simd_year |>
  # filter(specialty_description == "General Psychiatry") |>
  select(location, specialty_description, date_year, simd_quintile, dna_percent) |>
  pivot_wider(names_from = date_year, values_from = dna_percent) |>
  arrange(location, specialty_description, simd_quintile) |>
  filter(!is.na(simd_quintile)) |>
  select(location, specialty_description, simd_quintile, `2023`, `2024`, `2025`) |> 
  rename(Location = location,
         `Specialty Description` = specialty_description,
         `SIMD Quintile` = simd_quintile)


all_spec_simd_appt_pivot <- all_spec_simd_year |>
  # filter(specialty_description == "General Psychiatry") |>
  select(location, specialty_description, date_year, simd_quintile, total_appointments) |>
  pivot_wider(names_from = date_year, values_from = total_appointments) |>
  arrange(location, specialty_description, simd_quintile) |>
  filter(!is.na(simd_quintile)) |>
  select(location, specialty_description, simd_quintile, `2023`, `2024`, `2025`) |> 
  rename(Location = location,
         `Specialty Description` = specialty_description,
         `SIMD Quintile` = simd_quintile)



# SIMD Chart --------------------------------------------------------------

simd_mh_spec_data <- all_spec_simd_year |> 
  filter(specialty_description %in% c("All Specialties", "Mental Health (Grouped)")) |> 
  group_by(location, specialty_description, simd_quintile) |> 
  summarise(total_appointments = sum(total_appointments),
            dna_count = sum(dna_count),
            .groups = "drop") %>%
  mutate(dna_percent = percent(dna_count / total_appointments, .1),
         dna_percent_chart = dna_count / total_appointments)  |> 
  mutate(loc_spec = glue("{location} - {specialty_description}"))  |> 
  filter(!(location == "The Tweed" &
         simd_quintile == 1))

# simd_mh_spec_data_order <- simd_mh_spec_data |> 
#   distinct(loc_spec) |> 
#   pull(loc_spec)

simd_spec_order <- simd_mh_spec_data |>
  distinct(location) |>
  pull(location)

simd_mh_spec_chart <- plot_ly(data = simd_mh_spec_data,
                              x = ~loc_spec,
                              y = ~dna_percent_chart ,
                              color = ~simd_quintile,
                              colors = chart_cols,
                              type = 'bar') %>%
  layout(xaxis = list(title = "",
                      categoryorder = "array",
                      categoryarray = simd_spec_order),
         yaxis = list(title = "DNA Percentage",
                      tickformat = ".1%"),
                      # range = c(0, 0.4)),
         legend = list(
           title = list(
             text = "SIMD Quintile"
           )
         ),
         hovermode = "x unified")


# Mode of Clinic Attendance -----------------------------------------------
colnames(all_appointments_mode_raw)

all_appointments_mode_atten <- all_appointments_mode_raw |> 
  clean_names() |> 
  filter(specialty %in% keep_specialties_list) |>
  filter(referral_type %in% c(1,2)) |> 
  left_join(specialty_lookup) |> 
  mutate(date_year = year(clinic_date)) |> 
  group_by(specialty_description, clinic_attendance, mode_of_clinical_interaction) |> 
  summarise(value = sum(total_appointments)) |> 
  ungroup() |> 
  filter(clinic_attendance == 1) |> 
  group_by(specialty_description) |> 
  mutate(total_appt = sum(value)) |>
  ungroup() |> 
  mutate(perc = value / total_appt) |> 
  mutate(mode_of_clin = case_when(mode_of_clinical_interaction == 1 ~ "Face to Face",
                                  mode_of_clinical_interaction == 2 ~ "Telephone",
                                  mode_of_clinical_interaction == 3 ~ "Videolink",
                                  mode_of_clinical_interaction == 4 ~ "Written")) 

specialty_order <- all_appointments_mode_atten %>%
  filter(mode_of_clin == "Face to Face") %>%
  arrange(perc) %>%
  pull(specialty_description)

spec_mode_of_contact <- plot_ly(data = all_appointments_mode_atten,
                                x = ~perc,
                                y = ~specialty_description,
                                color = ~mode_of_clin,
                                colors = chart_cols,
                                type = 'bar') %>%
  layout(xaxis = list(title = "Percentage",
                      tickformat = ".0%"),
         yaxis = list(title = "", 
                      categoryorder = "array",
                      categoryarray = specialty_order),
         barmode = 'stack',
         hovermode = "y unified")

