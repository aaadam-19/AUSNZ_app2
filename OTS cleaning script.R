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

Bone_out_list <- c("020130000","020130001","020130003","020130009",
                   "020230100","020230500","020230900","020230901",
                   "020230909")

Bone_in_list <- c("020110000","020110100","020110900","020120110",
                  "020120190","020120200","020120210","020120290",
                  "020120300","020120310","020120390","020120500",
                  "020120510","020120590","020120900","020120901",
                  "020120909","020210000","020220100","020220300",
                  "020220500","020220900")

UK_mass_imports <- imports_monthly_com_country_dispatch_tbl %>%
  filter(com_code %in% c(Bone_out_list, Bone_in_list))%>%
  group_by(com_code,country_name_dispatch, year)%>%
  summarise(net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()
  
