library(writexl)
library(tidyverse)
library(sparklyr)
library(pysparklyr)
library(TradeDataTools)

######## QUERIES ########

# Connect to Databricks
sc <- TradeDataTools::connect_databricks()

#DBI::dbGetQuery(sc, "SHOW CATALOGS")
#DBI::dbGetQuery(sc, "SHOW SCHEMAS IN prd_dash_lab")
#DBI::dbGetQuery(sc, "SHOW TABLES IN prd_dash_lab.euit_unrestricted")

#DBI::dbGetQuery(
#  sc,
#  "DESCRIBE prd_dash_lab.euit_unrestricted.imports_monthly_com_country_dispatch"
#)

################### HS4 Data  ###################

imports_monthly_hs4_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_hs4_country_dispatch`")

Beef_df_HS4 <- imports_monthly_hs4_country_dispatch_tbl %>%
  filter(hs4_code %in% c("0201", "0202")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

writexl::write_xlsx(Beef_df_HS4,"Beef_df_HS4.xlsx")

AUSNZ_Beef_df_HS4 <- imports_monthly_hs4_country_dispatch_tbl %>%
  filter(hs4_code %in% c("0201", "0202"),
         country_name_dispatch %in% c("Australia", "New Zealand"),
         year >= 2020,
         year <= 2025) %>%
  group_by(country_name_dispatch, year, month)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

writexl::write_xlsx(AUSNZ_Beef_df_HS4,"AUSNZ_Beef_df_HS4.xlsx")

################### HS6 Data  ###################

imports_monthly_hs6_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_hs6_country_dispatch`")

Beef_df_HS6 <- imports_monthly_hs6_country_dispatch_tbl %>%
  filter(hs6_code %in% c("021020", "160250")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

writexl::write_xlsx(Beef_df_HS6,"Beef_df_HS6.xlsx")

AUSNZ_Beef_df_HS6 <- imports_monthly_hs6_country_dispatch_tbl %>%
  filter(hs6_code %in% c("021020", "160250"),
         country_name_dispatch %in% c("Australia", "New Zealand"),
         year >= 2020,
         year <= 2025) %>%
  group_by(country_name_dispatch, year, month)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

writexl::write_xlsx(AUSNZ_Beef_df_HS6,"AUSNZ_Beef_df_HS6.xlsx")

################### CN8 Data  ###################

imports_monthly_com_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_com_country_dispatch`")

Beef_df_CN8 <- imports_monthly_com_country_dispatch_tbl %>%
  filter(com_code %in% c("02061095", "02062991", "02109951", "02109959", "16029061", "16029069")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

writexl::write_xlsx(Beef_df_CN8,"Beef_df_CN8.xlsx")

AUSNZ_Beef_df_CN8 <- imports_monthly_com_country_dispatch_tbl %>%
  filter(com_code %in% c("02061095", "02062991", "02109951", "02109959", "16029061", "16029069"),
         country_name_dispatch %in% c("Australia", "New Zealand"),
         year >= 2020,
         year <= 2025) %>%
  group_by(country_name_dispatch, year, month)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

writexl::write_xlsx(AUSNZ_Beef_df_CN8,"AUSNZ_Beef_df_CN8.xlsx")

################### COMBINED BEEF DATA ###################
eu_countries <- c( "Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus",
                   "Czech Republic", "Denmark", "Estonia", "Finland", "France",
                   "Germany", "Greece", "Hungary", "Ireland", "Italy",
                   "Latvia", "Lithuania", "Luxembourg", "Malta", "Netherlands",
                   "Poland", "Portugal", "Romania", "Slovakia", "Slovenia",
                   "Spain", "Sweden")

Beef_imports <- rbind(Beef_df_HS4, Beef_df_HS6, Beef_df_CN8)%>%
  mutate(EU_status = if_else(
    country_name_dispatch %in% eu_countries, "EU","Non-EU")) %>%
  group_by(year, country_name_dispatch, EU_status)%>%
  summarise(value = sum(value),
            net_mass = sum(net_mass),
            .groups = "drop")%>%
  filter(year != 2026)


##################  IMPORT WEIGHT - BONE IN ###################

Boneless_list <- c("020130","020230")

Bone_in_list <- c("020110","020120","020210", "020220")

UK_mass_imports <- imports_monthly_hs6_country_dispatch_tbl %>%
  filter(hs6_code %in% c(Boneless_list, Bone_in_list))%>%
  group_by(hs6_code,country_name_dispatch, year)%>%
  summarise(net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  mutate(net_mass = if_else(hs6_code %in% Boneless_list,
                            net_mass *1.4,
                            net_mass))%>%
  collect()

UK_mass_imports <- UK_mass_imports%>%
  rename(Year = year)%>%
  group_by(Year)%>%
  summarise(net_mass = sum(net_mass))%>%
  filter(Year != 2026)

writexl::write_xlsx(UK_mass_imports,"UK_mass_imports.xlsx")


UK_mass_imports_q <- imports_monthly_hs6_country_dispatch_tbl %>%
  filter(hs6_code %in% c(Boneless_list, Bone_in_list))%>%
  collect()%>%
  mutate(Quarter = paste0("Q", ((month - 1) %/% 3) + 1),
         Year_Qs = paste0(year, "-", Quarter))%>%
  group_by(hs6_code,country_name_dispatch, Year_Qs)%>%
  summarise(net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  mutate(net_mass = if_else(hs6_code %in% Boneless_list,
                            net_mass *1.4,
                            net_mass))
  
UK_mass_imports_q <- UK_mass_imports_q%>%
  group_by(Year_Qs)%>%
  summarise(net_mass = sum(net_mass))%>%
  filter(Year_Qs >= "2020-Q1")%>%
  filter(Year_Qs < "2026-Q1")

writexl::write_xlsx(UK_mass_imports_q,"UK_mass_imports_q.xlsx")

############  Export weight #################

exports_monthly_hs6_country_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`exports_monthly_hs6_country`")

UK_mass_exports_q <- exports_monthly_hs6_country_tbl %>%
  filter(hs6_code %in% c(Boneless_list, Bone_in_list))%>%
  collect()%>%
  mutate(Quarter = paste0("Q", ((month - 1) %/% 3) + 1),
         Year_Qs = paste0(year, "-", Quarter))%>%
  group_by(hs6_code, Year_Qs)%>%
  summarise(net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  mutate(net_mass = if_else(hs6_code %in% Boneless_list,
                            net_mass *1.4,
                            net_mass))

UK_mass_exports_q <- UK_mass_exports_q%>%
  group_by(Year_Qs)%>%
  summarise(net_mass = sum(net_mass))%>%
  filter(Year_Qs >= "2020-Q1")%>%
  filter(Year_Qs < "2026-Q1")

writexl::write_xlsx(UK_mass_exports_q,"UK_mass_exports_q.xlsx")
