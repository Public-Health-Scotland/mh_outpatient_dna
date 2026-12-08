library(odbc)
library(tidyverse)
library(lubridate)

SMRA_connect <- odbc::dbConnect(odbc::odbc(),
                                dsn = "SMRA",
                                uid = .rs.askForPassword("SMRA Username:"),
                                pwd = .rs.askForPassword("SMRA Password:"))


Query_SMR00 <-
  "select clinic_date, dr_postcode,
    clinic_attendance, referral_type
    from SMR00_PI
    where clinic_date >= '1 APR 2025'
    and clinic_type in ('1', '2')"

# edit
Query_SMR00 <-
  "select clinic_date, dr_postcode,
    clinic_attendance, referral_type,
    hscp_2019
    from SMR00_PI
    where clinic_date >= '1 APR 2025'
    and clinic_type in ('1', '2')
    AND referral_source = '1'"

Query_SMR00 <-
  "select clinic_date, dr_postcode,
    clinic_attendance, referral_type,
    hscp_2019
    from SMR00_PI
    WHERE clinic_date >= '1 JAN 2023'
      AND clinic_date <  '31 DEC 2025'
      and clinic_type in ('1', '2')
      AND referral_source = '1'"


data <- odbc::dbGetQuery(SMRA_connect, Query_SMR00) %>%
  tibble::as_tibble() %>%
  janitor::clean_names()

View(data)

# postcode lookup
pcfile <- readr::read_rds("/conf/linkage/output/lookups/Unicode/Geography/Scottish Postcode Directory/Scottish_Postcode_Directory_2025_2.rds") %>%
  dplyr::select(pc7, hb2019, ca2019, hscp2019)

### HSCP

x <- data %>%
  dplyr::left_join(pcfile, by=c("dr_postcode"="pc7")) %>%
  dplyr::rename(council_area_2019 = ca2019) %>%
  # Scottish Borders
  filter(hscp2019 == "S37000025")

#simd lookup
simd_lookup = dir('/conf/linkage/output/lookups/Unicode/Deprivation',
                  full.names=T,
                  pattern="^postcode_.+?_all_simd_carstairs.rds$")[1]

simd <- read_rds(simd_lookup) %>% 
  select(pc7, simd = simd2020v2_sc_quintile)

x <- left_join(x, simd, by=c("dr_postcode"="pc7"))

hscp_out <- x %>%
  mutate(finyear = year(clinic_date) + ifelse(month(clinic_date)<4, -1, 0)) %>%
  filter(finyear == 2025) |> 
  count(simd, clinic_attendance)



### CA

x <- data %>%
  dplyr::left_join(pcfile, by=c("dr_postcode"="pc7")) %>%
  dplyr::rename(council_area_2019 = ca2019) %>%
  # Scottish Borders
  filter(council_area_2019 == "S12000026")

#simd lookup
simd_lookup = dir('/conf/linkage/output/lookups/Unicode/Deprivation',
                  full.names=T,
                  pattern="^postcode_.+?_all_simd_carstairs.rds$")[1]

simd <- read_rds(simd_lookup) %>% 
  select(pc7, simd = simd2020v2_sc_quintile)

x <- left_join(x, simd, by=c("dr_postcode"="pc7"))

ca_out <- x %>%
  mutate(finyear = year(clinic_date) + ifelse(month(clinic_date)<4, -1, 0)) %>%
  filter(finyear == 2025) |> 
  count(simd, clinic_attendance)
