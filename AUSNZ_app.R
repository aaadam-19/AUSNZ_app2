library(tidyverse)
library(readxl)
library(afcharts)
library(shiny)
library(shinydashboard)
library(plotly)
library(treemapify)
library(rsconnect)
library(sparklyr)
library(pysparklyr)

###################  World Beef #################

World_beef_exports <- read_excel("World beef.xlsx")%>%
  rename("2021" = "Exported value in 2021", 
         "2022" = "Exported value in 2022",
         "2023" = "Exported value in 2023",
         "2024" =  "Exported value in 2024",
         "2025" =  "Exported value in 2025")%>%
  pivot_longer(cols = c("2021","2022","2023","2024", "2025") ,                  #### CHANGE FOR FUTURE UPDATE
               names_to = "Year",
               values_to = "Value")%>%
  mutate(Value = Value/ 1e3)%>%
  rename('Value_m' = 'Value')%>%
  filter(!is.na(Exporters), Exporters != "World")%>%
  group_by(Year)%>%
  mutate(Percentage = 100 * Value_m / sum(Value_m, na.rm = TRUE))


World_beef_imports <- read_excel("World beef.xlsx", sheet = "Imports")%>%
  rename("2021" = "Imported value in 2021", 
         "2022" = "Imported value in 2022",
         "2023" = "Imported value in 2023",
         "2024" =  "Imported value in 2024",
         "2025" =  "Imported value in 2025")%>%
  pivot_longer(cols = c("2021","2022","2023","2024", "2025") ,                  #### CHANGE FOR FUTURE UPDATE     
               names_to = "Year",
               values_to = "Value")%>%
  mutate(Value = Value/ 1e3)%>%
  rename('Value_m' = 'Value')%>%
  filter(!is.na(Importers), Importers != "World")%>%
  group_by(Year)%>%
  mutate(Percentage = 100 * Value_m / sum(Value_m, na.rm = TRUE))

UK_beef_exports_2025 <- World_beef_exports%>%
  filter(Exporters == "United Kingdom", 
         Year == "2025")

World_beef_years <- range(World_beef_exports$Year)

################### Beef OTS by TRQ codes  ###################

Beef_df_HS4 <- read_excel("Beef_df_HS4.xlsx")
Beef_df_HS6 <- read_excel("Beef_df_HS6.xlsx")
Beef_df_CN8 <- read_excel("Beef_df_CN8.xlsx")

AUSNZ_Beef_df_HS4 <- read_excel("AUSNZ_Beef_df_HS4.xlsx")
AUSNZ_Beef_df_HS6 <- read_excel("AUSNZ_Beef_df_HS6.xlsx")
AUSNZ_Beef_df_CN8 <- read_excel("AUSNZ_Beef_df_CN8.xlsx")

AUSNZ_Beef_imports <- rbind(AUSNZ_Beef_df_HS4, AUSNZ_Beef_df_HS6, AUSNZ_Beef_df_CN8)%>%
  group_by(country_name_dispatch, year, month)%>%
  summarise(value = sum(value),
            net_mass = sum(net_mass),
            .groups = "drop")%>%
  mutate(Date = as.Date(paste(year, month, "01", sep = "-")))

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
  filter(year != 2026)                                                           #### CHANGE FOR FUTURE UPDATE

Beef_imports_m <- rbind(Beef_df_HS4, Beef_df_HS6, Beef_df_CN8)%>%
  filter(!country_name_dispatch %in% c("Australia", "New Zealand"),
         year >= 2020)%>% 
  mutate(country_name_dispatch = "Rest of World") %>%
  group_by(country_name_dispatch, year, month)%>%
  summarise(value = sum(value),
            net_mass = sum(net_mass),
            .groups = "drop")%>%
    mutate(Date = as.Date(paste(year, month, "01", sep = "-")))


AUSNZ_Beef_imports_comb <- bind_rows(
  AUSNZ_Beef_imports,
  Beef_imports_m
)

############## UK Production Codes :(0201, 0202) #################

UK_beef_production <- read_excel("UK_beef_production_20260910.xlsx", sheet = "Beef_and_Veal_Qtr") %>%
  mutate(`UK Production` = as.numeric(`UK Production`)) %>%
  group_by(Year) %>%
  summarise(`UK Production` = sum(`UK Production`, na.rm = TRUE),
            .groups = "drop") %>%
  rename(Domestic_production =`UK Production`)%>%
  filter(Year != 2026)                                                                                    #### CHANGE FOR FUTURE UPDATE

UK_beef_production_q <- read_excel("UK_beef_production_20260910.xlsx", sheet = "Beef_and_Veal_Qtr") %>%
  mutate(`UK Production` = as.numeric(`UK Production`),
         Quarter = sub(" *\\(.*\\)$", "", Quarter),
         Year_Qs = paste0(Year, "-", Quarter)) %>%
  filter(Year >= 2020) %>%
  group_by(Year_Qs) %>%
  summarise(`UK Production` = sum(`UK Production`, na.rm = TRUE),
            .groups = "drop") %>%
  rename(Domestic_production =`UK Production`)

Global_beef_prices <- read_excel("Global_beef_prices.xlsx") %>%
  mutate(USD_kg = Value * 2.20462262/100)%>% #cent per pound in usd/kg
  mutate(Year = year(Date)) %>%
  group_by(Year) %>%
  summarise(USD_kg = mean(USD_kg, na.rm = TRUE),
            .groups = "drop")%>%
  filter(Year != 2026)

Global_beef_prices_q <- read_excel("Global_beef_prices.xlsx") %>%
  mutate(
    Date = as.character(Date),
    Date = as.Date(
      paste0(substr(Date, 1, 4), "-",
             substr(Date, 9, 10), "-",
             substr(Date, 6, 7))
    ))%>%
  mutate(USD_kg = Value * 2.20462262/100)%>% #cent per pound in usd/kg
  mutate(
    Date = as.Date(Date),
    Year = lubridate::year(Date),
    Quarter = paste0("Q", lubridate::quarter(Date)),
    Year_Qs = paste0(Year, "-", Quarter)
  ) %>%
  mutate(Year = year(Date)) %>%
  group_by(Year_Qs) %>%
  summarise(USD_kg = mean(USD_kg, na.rm = TRUE),
            .groups = "drop")%>%
  filter(Year_Qs >= "2020-Q1")
  #filter(Year_Qs < "2026-Q1")

GB_beef_prices <- read_excel("Monthly deadweight cattle prices.xlsx")%>%
  slice(-(1:2))%>%
  rename(Year = Month,
         Price_pkg ='All prime')%>%
  mutate(Price_pkg = as.numeric(Price_pkg)) %>%
  mutate(Year = year(Year)) %>%
  group_by(Year) %>%
  summarise(Price_pkg = mean(Price_pkg, na.rm = TRUE),
            .groups = "drop")%>%
  filter(Year != 2026)

GB_beef_prices_q <- read_excel("Monthly deadweight cattle prices.xlsx")%>%
  slice(-(1:2))%>%
  rename(Date = Month,
         Price_pkg ='All prime')%>%
  mutate(
    Date = as.Date(Date),
    Price_pkg = as.numeric(Price_pkg)/100,
    Year = lubridate::year(Date),
    Quarter = paste0("Q", lubridate::quarter(Date)),
    Year_Qs = paste0(Year, "-", Quarter)
  ) %>%
  group_by(Year_Qs) %>%
  summarise(Price_pkg = mean(Price_pkg, na.rm = TRUE),
            .groups = "drop")
  #filter(!grepl("^2026-", Year_Qs))

UK_mass_imports <- read_excel("UK_mass_imports.xlsx")
UK_mass_imports_q <- read_excel("UK_mass_imports_q.xlsx")
UK_mass_exports_q <- read_excel("UK_mass_exports_q.xlsx")

##################### Prices #########################

retail_beef_prices <- read_excel("Beef_retail_prices.xlsx")%>%
  rename("Date" = "Week ending",
         "Beef diced" = "Beef\r\ndiced")%>%
  select(-`Beef braising steak`)%>%
  mutate(across(where(is.numeric), ~ . / 100))%>%
  mutate(all_beef = rowMeans(select(., where(is.numeric)),na.rm = TRUE))%>%
  mutate(Steak = rowMeans(select(.,`Beef sirloin steak`, `Beef rump steak`, `Beef fillet steak`, `Beef roasting joint`), na.rm = TRUE ),
         Minced = rowMeans(select(.,`Beef lean mince`, `Beef standard mince`, `Beef diced`), na.rm = TRUE ))

NZ_farmprices <- read_excel("AUSNZ_farmgate.xlsx", sheet = "NZ")%>%
  mutate(Price_NZDkg = Price / 100)%>%
  select(-Price)

AUS_farmprices <- read_excel("AUSNZ_farmgate.xlsx", sheet = "Aus_2")%>%
  mutate(Date = as.Date(Date),
         Year_Qs = paste0(year(Date), "-Q", quarter(Date))) %>%
  group_by(Year_Qs)%>%
  summarise(Price = mean(Price, na.rm = TRUE),.groups = "drop")%>%
  mutate(Price_AUDkg = Price / 100)%>%
  select(-Price)

AUS_farmprices_EYC <- read_excel("AUSNZ_farmgate.xlsx", sheet = "Aus_3")%>%
  mutate(Date = as.Date(Date),
         Year_Qs = paste0(year(Date), "-Q", quarter(Date))) %>%
  group_by(Year_Qs)%>%
  mutate(Price = as.numeric(Price))%>%
  summarise(Price = mean(Price, na.rm = TRUE),.groups = "drop")%>%
  mutate(Price_AUDkg = Price / 100)%>%
  select(-Price)%>%
  filter(Year_Qs < "2026-Q4")

Farmgate_comb <- GB_beef_prices_q%>%
  left_join(NZ_farmprices, by = "Year_Qs")%>%
  left_join(AUS_farmprices, by = "Year_Qs")%>%
  left_join(Global_beef_prices_q, by = "Year_Qs")%>%
  filter(Year_Qs >= "2021-Q1")

Farmgate_comb <- bind_rows(Farmgate_comb,AUS_farmprices_EYC)

##### ONS Rates #####
AUD_5year <-c(1.896)
NZD_5year <-c(1.918)
USD_5year <-c(1.297)

Farmgate_comb <- Farmgate_comb  %>%
  mutate(Price_AUDkg = Price_AUDkg / AUD_5year,
         Price_NZDkg = Price_NZDkg / NZD_5year,
         USD_kg = USD_kg /USD_5year)

#################### Combinations ##################

######################  OLD OTS calculations #####################
#Combined_UK_production_q <- UK_beef_production_q %>%
#  left_join(UK_mass_imports_q, by = "Year_Qs")%>%
#  rename(Beef_imports = net_mass)%>%
#  left_join(UK_mass_exports_q, by = "Year_Qs")%>%
#  rename(Beef_exports = net_mass)%>%
#  mutate(Domestic_supply = Domestic_production - Beef_exports,
#         Ratio = Beef_imports/(Domestic_supply + Beef_imports) * 100)
######################################################################

Combined_UK_production_q <- read_excel("UK_beef_production_20260910.xlsx", sheet = "Beef_and_Veal_Qtr") %>%
  mutate(`UK Production` = as.numeric(`UK Production`),
         Quarter = sub(" *\\(.*\\)$", "", Quarter),
         Year_Qs = paste0(Year, "-", Quarter)) %>%
  filter(Year >= 2020) %>%
  mutate(Production_exports = `UK Production` - `Exported Carcase Meat`,
         Imports = `Imported Fresh and Chilled` + `Imported Frozen`)%>%
  mutate(Domestic_Supply = Production_exports + Imports,
         Ratio = Imports/(Domestic_Supply + Imports) * 100)
  
Combined_production <- UK_beef_production %>%
  left_join(Global_beef_prices, by = "Year")%>%
  left_join(GB_beef_prices, by = "Year")%>%
  left_join(UK_mass_imports, by = "Year")%>%
  rename(Beef_imports = net_mass)

UK_Production_price <- Combined_production%>%
  select(Year, Domestic_production, Price_pkg, USD_kg, Beef_imports)%>%
  na.omit

###################  APP ######################
custom_value_box <- function(title, value) {
  div(class = "value-box",
      div(class = "value-box-title", title),
      div(class = "value-box-value", value)
  )
}

ui <- fluidPage(
  
  # Custom CSS for styling
  tags$head(
    tags$style(HTML("

      body {
        background: #f8f9fb;
      }
      
      /* Hero section */
      
      .hero {
      text-align: center;
      padding: 60px 40px;
      margin: 30px auto 40px auto;
      background: white;
      border: 3px solid #012169;
      border-radius: 24px;
      max-width: 1200px;
      box-shadow: 0 2px 12px rgba(0,0,0,0.06);
      }
      
      .hero-title {
      font-size: 3rem;
      font-weight: 700;
      color: #1f2937;
      margin-bottom: 15px;
      }
      
      .hero-subtitle {
      font-size: 1.5rem;
      line-height: 1.7;
      color: #6b7280;
      max-width: 900px;
      margin: 0 auto;
      }
      
      
      /* Analysis containers */
      
      .analysis-card {
      background: white;
      border: 3px solid #012169;
      border-radius: 24px;
      padding: 30px;
      margin: 0 auto 30px auto;
      max-width: 1200px;
      box-shadow: 0 2px 12px rgba(0,0,0,0.06);
      }
      
      .section-title {
      font-size: 2.5rem;
      font-weight: 600;
      color: #1f2937;
      margin-bottom: 10px;
      padding-left: 15px;
      border-left: 5px solid #012169;
      }
      
      .section-description {
      color: #6b7280;
      font-size: 1.5rem;
      line-height: 1.6;
      margin-bottom: 25px;
      }
      
      .subsection-title {
      font-size: 1.8rem;
      font-weight: 600;
      color: #1f2937;
      margin: 25px 0 15px 0;
      padding-left: 12px;
      border-left: 4px solid #012169;
      }
      
      /* Inputs */
      
      .control-section {
      margin-bottom: 25px;
      }
      
      .value-box {
      background: white;
      border: 3px solid #012169;
      border-radius: 16px;
      padding: 20px 25px;
      text-align: center;
      box-shadow: 0 2px 12px rgba(0,0,0,0.06);
      }

      .value-box-title {
      font-size: 1.5rem;
      color: #6b7280;
      margin-bottom: 8px;
      }

      .value-box-value {
      font-size: 2.2rem;
      font-weight: 700;
      color: #012169;
      } 

      /* Footer section styles */
      
      .footer-section {
        margin-top: 50px;
        padding-top: 30px;
        border-top: 3px solid #012169;
      }
      
      .footer-content {
        color: #666;
        font-size: 0.9em;
        line-height: 1.6;
      }
      
      .footer-heading {
        color: #012169;
        font-weight: 600;
        margin-bottom: 15px;
      }
      "))
  ),
  
  div(
    class = "hero",
    h1(class = "hero-title",
       "Monitoring Australia / New Zealand Beef Imports"
    ),
    
    p(
      class = "hero-subtitle",
      "The aim of this dashboard is to monitor the impact of increasing imports from Australia and New Zealand on UK beef production and prices. "
    )
  ),
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "The World of Beef"),
       p(class = "section-description",
         "This section is using Trademap data from 2021-2025, with 'beef' defined as HS4 codes 0201 and 0202."),
       
       fluidRow(column(6,selectInput("year", "Year:",
                                     choices = sort(unique(World_beef_exports$Year)),
                                     selected = "2025")),
                column(6,sliderInput("top_n", "Number of Countries shown:",
                                     min = 5, max = 30, value = 20))),
       
       tabsetPanel(
         tabPanel("Exports",
                  fluidRow(
                    column(6, uiOutput("UK_export_rank_box")),
                    column(6, uiOutput("UK_export_value_box"))
                  ),
                  br(),
                  plotlyOutput("Beef_export_treemap", height = "500px"),
                  div(
                    style = "font-size:12px; margin-top:1px;",
                    "Source: ITC Trademap data."
                  )
         ),
         tabPanel("Imports",
                  fluidRow(
                    column(6, uiOutput("UK_import_rank_box")),
                    column(6, uiOutput("UK_import_value_box"))
                  ),
                  br(),
                  plotlyOutput("Beef_import_treemap", height = "500px"),
                  div(
                    style = "font-size:12px; margin-top:1px;",
                    "Source: ITC Trademap data."
                  ))
       )
       
  ),
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "UK Beef Imports"),
       p(class = "section-description",
         "This section uses HMRC OTS data, using country of dispatch data. Here 'Beef' is defined as the Australia/New Zealand TRQ codes, as the follows:
         0201, 0202, 021020, 160250, 02061095, 02062991, 02109951, 02109959, 16029061 and 16029069."),
       
       h3(class = "subsection-title",
          "Where do UK beef imports come from?"),
       
       fluidRow(column(3,
                       sliderInput("tree_year", "Year:",
                                   min = min(Beef_imports$year), max = max(Beef_imports$year),
                                   value = max(Beef_imports$year), step = 1, sep = ""),
                       
                       sliderInput("tree_top_n", "Number of countries shown:",
                                   min = 3, max = 15, value = 10)),
                column(9,
                       plotlyOutput("Top_importers_treemap", height = "300px")),
                
                column(
                    9, offset = 3,
                    div(
                      style = "font-size:12px; margin-top:1px;",
                      "Source: HMRC OTS data, volumes are at product weight."
                    )
                  )
                
       ),
       
       fluidRow(column(6,
                       selectInput("metric", "Measure",
                                   choices = c("Net Mass (kt)" = "net_mass",
                                               "Value (£m)" = "value")))),
       p(style = "font-size: 16px;",
         "Net mass is a more accurate measure of how beef imports have changed overtime, becuase value is skewed due by inflationary effects.
         Since the agreements came into force in 2023 there has been an increase in imports from Australia and New Zealand, particularly in 2025.
         However, the total annual level of beef imports has remained stable from 2019 onwards, indicating that these imports have replaced declining EU imports.
         The net mass of UK Beef Imports have remained stable since 2019, with a changing composition of importers."),
       br(),
       
       fluidRow(
         column(12, plotlyOutput("Total_imports_chart", height = "350px")),
         div(
           style = "font-size:12px; margin-top:1px;",
           "Source: HMRC OTS data."
         )
       ),
       
       br(),
       
       ####### AUS/NZ ######
       
       fluidRow(column(6,
                       selectInput("metric_2", "Measure",
                                   choices = c("Net Mass (kt)" = "net_mass",
                                               "Value (£m)" = "value")))),
       p(style = "font-size: 16px;",
         "Beef imports from Australia and New Zealand have increased since the entry into force of the FTAs, with a significant increase seen from July 2025 onwards.
         Although volumes have increased, overall imports remain stable. "),
       br(),
       
       fluidRow(
         column(12, plotlyOutput("AUSNZ_imports_chart", height = "350px"),
                div(
                  style = "font-size:12px; margin-top:1px;",
                  "Source: HMRC OTS data."
                ))
       )
       
  ),
  
  ######################   BEEF Production  ############################  
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "UK domestic beef production"),
       p(class = "section-description",
         "This section uses UK domestic production of beef and veal as published by Defra."),
       p(style = "font-size: 16px;",
         "Beef production shows some seasonality, with Q4 showing the highest data points for each year."),
       br(),
       plotlyOutput("UK_Production_chart", height = "400px"),
       div(
         style = "font-size:12px; margin-top:3px;",
         "Sources: Production data is from Defra's accreditied offical statistics: Latest cattle, sheep and pig slaughter statistics. Mass is defined as carcass weight."
       ),
       br(),
       
       tabsetPanel(
         tabPanel(
           "UK supplies of Beef & Veal",
           br(),
           p(style = "font-size: 16px;",
             "Domestic Supply is defined as the Total Domestic Production - UK exports + UK imports. Similarly to domestic production, there is evidence of seasonality with Q4 showing the largest domestic supply of beef."),
           br(),
           plotlyOutput("UK_Production_chart2", height = "400px"),
           
           div(
             style = "font-size:12px; margin-top:3px;",
             "Sources: Domestic supply is defined here as a combination of Defra production data minus OTS UK exports. UK Beef Imports are from HMRC OTS. Mass is defined as carcass weight."
           )
         ),
         tabPanel(
           "Import Ratio",
           br(),
           p(style = "font-size: 16px;",
             "The Import ratio is defined as imports as a proportion of UK domestic supply (Production - Exports + Imports)."),
           br(),
           plotlyOutput("UK_Ratio_chart", height = "400px")
         )
       )
       
  ), # close div
  
  ######################   Price COMPARISON  ############################   
  div(
    class = "analysis-card",
    h2(
      class = "section-title",
      "Farmgate & Retail Prices"
    ),
    p(
      class = "section-description",
      "This section shows farmgate and retail price comparisons. The prices are not adjusted for inflation."
    ),
    p(style = "font-size: 16px;",
      "All prices below are shown in GBP, with the Australian and New Zealand farmgate prices converted to GBP using the ONS average exchange rate from 2021-2026 respectively.
      Farmgate price comparisons are taken using different price indicators published by Australia and New Zealand. As such, these should be viewed as indicators rather direct comparisons. "),
    br(),
    
    plotlyOutput("Farmgate_chart", height = "350px"),
    div(
      style = "font-size:12px; margin-top:3px;",
      "Sources: GB Farmgate prices are published by the AHDB. Australian farmgate prices are published by mla 'Over the hook prices'. New Zealand farmgate prices are published by beef and lamb nz. The Global beef price is published by the IMF."
    ),
    div(
      style = "font-size:12px; margin-top:3px;",
      "* gaps in the Australian data are due to changes in historic data publishing. "
    ),
    
    div(
      style = "font-size:11px; margin-top:5px; color:#666666; line-height:1.4;",
      HTML(paste0(
        "<b>Sources</b><br/>",
        "[1] <a href='https://ahdb.org.uk/beef/gb-deadweight-cattle-prices' target='_blank'>AHDB</a>. GB Farmgate 'deadweight' Cattle Prices.<br/>",
        "[2] <a href='https://www.mla.com.au/prices-markets/statistics/australian-cattle-oth/' target='_blank'>Meat & Livestock Australia (MLA)</a>. Over the Hook Prices.<br/>",
        "[3] <a href='https://beeflambnz.com/knowledge-hub/PDF/p-steer-and-heifer-cents-kg' target='_blank'>Beef + Lamb New Zealand</a>. Farmgate Steer and Heifer Prices.<br/>",
        "[4] <a href='https://data.imf.org/en/Data%20Explorer?datasetUrn=IMF.RES%3AWEO%289.0.0%29&timeseriesName=G001.PBEEF.A' target='_blank'>International Monetary Fund (IMF)</a>. Global Beef Price."
      ))
    ),
    
    
    plotlyOutput("UK_Retail_chart", height = "350px"),
    div(
      style = "font-size:12px; margin-top:3px;",
      "Sources: Retail prices are published by the Agriculture and Horticulture Development Board (AHDB)."
    )
    
  ), # close div
  
  div(class = "footer-section",
      h4("Data sources & caveats", class = "footer-heading"),
      div(class = "footer-content",
          p(strong("Data sources:"), "All the data presented is from HMRC OTS, Trademap, Defra, The Agriculture and Horticulture Development Board (AHDB) and the ONS for exchange rates."),
          p(strong("Caveats:"), "-"),
          p(em("Created by Aadam Akbar 25/10/2026 | For any further questions please get in contact."))
      )
  )
  
) #close UI

server <- function(input, output, session) {
  
  Export_rank <- reactive({
    World_beef_exports %>%
      filter(Year ==input$year) %>%
      mutate(Rank = min_rank(desc(Value_m))) %>%
      arrange(Rank)
  })
  Export_filtered_data <- reactive({
    Export_rank() %>%
      slice_max(Value_m, n = input$top_n)
  })
  output$Beef_export_treemap <- renderPlotly({
    plot_ly(Export_filtered_data(),
            type = "treemap",
            labels = ~Exporters,
            parents = "",
            values = ~Value_m,
            text = ~paste0(round(Percentage, 1), "%"),
            textinfo = "label+text",
            customdata = ~Percentage,
            hovertemplate = paste(
              "<b>%{label}</b><br>",
              "Exports: £%{value:,.0f}m<br>",
              "World Share: %{customdata:.1f}%<extra></extra>")) %>%
      layout(title = paste("Top", input$top_n, "Beef Exporters,", input$year))
  })
  
  Import_rank <- reactive({
    World_beef_imports %>%
      filter(Year ==input$year) %>%
      mutate(Rank = min_rank(desc(Value_m))) %>%
      arrange(Rank)
  })
  Import_filtered_data <- reactive({
    Import_rank() %>%
      slice_max(Value_m, n = input$top_n)
  })
  output$Beef_import_treemap <- renderPlotly({
    plot_ly(Import_filtered_data(),
            type = "treemap",
            labels = ~Importers,
            parents = "",
            values = ~Value_m,
            text = ~paste0(round(Percentage, 1), "%"),
            textinfo = "label+text",
            customdata = ~Percentage,
            hovertemplate = paste(
              "<b>%{label}</b><br>",
              "Imports: £%{value:,.0f}m<br>",
              "World Share: %{customdata:.1f}%<extra></extra>")) %>%
      layout(title = paste("Top", input$top_n, "Beef Importers,", input$year))
  })
  
  UK_export_row <- reactive({
    Export_rank() %>% filter(Exporters == "United Kingdom")
  })
  
  UK_import_row <- reactive({
    Import_rank() %>% filter(Importers == "United Kingdom")
  })
  
  output$UK_export_rank_box <- renderUI({
    row <- UK_export_row()
    custom_value_box("UK Export Rank", if (nrow(row) == 0) "N/A" else paste0(row$Rank))
  })
  
  output$UK_export_value_box <- renderUI({
    row <- UK_export_row()
    custom_value_box("UK Export Value", if (nrow(row) == 0) "N/A" else paste0("£", scales::comma(row$Value_m, accuracy = 0.1), "m"))
  })
  
  output$UK_import_rank_box <- renderUI({
    row <- UK_import_row()
    custom_value_box("UK Import Rank", if (nrow(row) == 0) "N/A" else paste0(row$Rank))
  })
  
  output$UK_import_value_box <- renderUI({
    row <- UK_import_row()
    custom_value_box("UK Import Value", if (nrow(row) == 0) "N/A" else paste0("£", scales::comma(row$Value_m, accuracy = 0.1), "m"))
  })
  
  #######################  HMRC Beef data   ##########################################
  
  Top_importers_treemap <- reactive({
    Beef_imports %>%
      filter(year == input$tree_year) %>%
      group_by(country_name_dispatch) %>%
      summarise(total = sum(.data[[input$metric]], na.rm = TRUE), .groups = "drop") %>%
      slice_max(total, n = input$tree_top_n)
  })
  
  output$Top_importers_treemap <- renderPlotly({
    df <- Top_importers_treemap()
    
    plot_ly(df,
            type = "treemap",
            labels = ~country_name_dispatch,
            parents = "",
            values = ~total,
            text = ~paste0(
              format(round(total, 1), big.mark = ",", nsmall = 1),
              "<br>",
              round(100 * total / sum(total), 1), "%"
            ),
            textinfo = "label+text",
            hovertemplate = paste0("<b>%{label}</b><br>",
                                   metric_label(), ": %{value:.1f}<br>",
                                   "%{percentParent:.2f}<extra></extra>")) %>%
      layout(title = paste("Top", input$tree_top_n, "UK Beef Import Sources,", input$tree_year),
             margin = list(
               t = 50,
               b = 10,
               l = 10,
               r = 10
             ))
  })
  
  
  metric_label <- reactive({
    if (input$metric == "value") "Value (£m)" else "Net Mass (kt)"
  })
  
  # Total UK imports, all countries combined
  Total_imports_by_year <- reactive({
    Beef_imports %>%
      group_by(year) %>%
      summarise(total = sum(.data[[input$metric]], na.rm = TRUE), 
                .groups = "drop")
  })
  
  group_colors <- c(
    "EU"                        = "#12436D",
    "Brazil"                    = "#28A197",
    "Australia"                 = "#801650",
    "New Zealand"               = "#F46A25",
    "Uruguay"                   = "#3D3D3D",
    "Other"                     = "#A285D1"
  )
  
  Selected_countries <- c("Brazil", "Australia", "New Zealand", "Uruguay")
  
  Total_imports_by_year <- reactive({
    Beef_imports %>%
      mutate(group_label = case_when(
        EU_status == "EU" ~ "EU",
        country_name_dispatch %in% Selected_countries ~ country_name_dispatch,
        TRUE ~ "Other"
      )) %>%
      group_by(year, group_label) %>%
      summarise(total = sum(.data[[input$metric]], na.rm = TRUE), .groups = "drop") %>%
      complete(year, group_label = names(group_colors), fill = list(total = 0)) %>%
      mutate(group_label = factor(group_label, levels = names(group_colors)))
  })
  
  output$Total_imports_chart <- renderPlotly({
    df <- Total_imports_by_year()
    
    plot_ly(df, x = ~year, y = ~total, color = ~group_label,
            colors = group_colors, type = "bar",
            hovertemplate = paste0("<b>%{fullData.name}</b><br>","Year: %{x}<br>", metric_label(), ": %{y:,.1f}<extra></extra>")) %>%
      layout(title = "UK Beef Imports by Year",
             xaxis = list(title = "Year", type = "category"),
             yaxis = list(title = metric_label()),
             barmode = "stack",
             legend = list(title = list(text = "Key")))
  })
  
  
  AUSNZ_imports_chart <- reactive({
    AUSNZ_Beef_imports_comb
  })
  
  metric_label2 <- reactive({
    if (input$metric_2 == "value") "Value (£m)" else "Net Mass (kt)"
  })
  
  group_colors_2 <- c(
    "Rest of World"             = "#12436D",
    "Australia"                 = "#801650",
    "New Zealand"               = "#F46A25"
  )
  
  eif_date <- as.Date("2023-05-31")
  
  output$AUSNZ_imports_chart <- renderPlotly({
    df <- AUSNZ_Beef_imports_comb
    
    max_y <- df %>%
      group_by(Date) %>%
      summarise(total = sum(.data[[input$metric_2]], na.rm = TRUE),
                .groups = "drop") %>%
      summarise(max_total = max(total)) %>%
      pull(max_total)
    
    plot_ly(df, x = ~Date, y = ~.data[[input$metric_2]], color = ~country_name_dispatch,
            colors = group_colors_2, type = "bar", hovertemplate = paste0("<b>%{fullData.name}</b><br>","Date: %{x}<br>", metric_label2(), ": %{y:,.1f}<extra></extra>")) %>%
      add_trace(
        x = c(as.Date("2023-06-01"), as.Date("2023-06-01")),
        y = c(0, max_y),
        type = "scatter",
        mode = "lines+text",
        text = c("", "EIF"),
        textposition = "top right",
        inherit = FALSE,
        showlegend = FALSE,
        name = "EIF",
        hovertemplate = "EIF : 31/05/2023",
        line = list(
          color = "black",
          width = 2,
          dash = "dash"
        )
      ) %>%
      layout(title = "Monthly UK Beef Imports from Australia, New Zealand and Rest of World",
             xaxis = list(title = "Date", type = "category",tickangle = 45),
             yaxis = list(title = metric_label2()),
             barmode = "stack",
             legend = list(title = list(text = "Key"))
             )
    
  })
  
  #############  UK Production   ##############
  
  output$UK_Production_chart <- renderPlotly({
    
    plot_ly(UK_beef_production_q, x = ~Year_Qs)%>%
      add_bars(y = ~Domestic_production, type = "bar", name = "UK Beef Production", marker = list(color = "#12436D"), 
               hovertemplate = paste("Quarter: %{x}<br>","Production: %{y:.1f} kt","<extra></extra>"))%>%
      #add_trace(y = ~Price_pkg, type = "scatter", mode = "lines", name = "UK Farmgate Price", yaxis = "y2",
                #line = list(color = "#F46A25", width = 2)) %>%
      layout(title = "UK Domestic Beef Production has remained broadly constant over the last 5 years",
             xaxis = list(title = "Year"),
             yaxis = list(title = "mass, kt"),
             #yaxis2 = list(title = "Price (pound/kg)",
                           #overlaying = "y",
                           #side = "right"),
             barmode = "stack",
             legend = list(x = 1.05,
                           y = 1,
                           title = list(text = "Legend")),
             margin = list(r=100))
  })
  
  output$UK_Production_chart2 <- renderPlotly({
    
    plot_ly(Combined_UK_production_q, x = ~Year_Qs)%>%
      add_bars(y = ~Production_exports, type = "bar", name = "UK Production - UK Beef Exports", marker = list(color = "#801650"),
               hovertemplate = paste0("<b>UK Production - UK Beef Exports</b><br>","Year: %{x}<br>","Mass: %{y:.1f} kt","<extra></extra>"))%>%
      add_bars(y = ~Imports, name = "UK Beef Imports",marker = list(color = "#28A197"),
               hovertemplate = paste0("<b>UK Beef Imports</b><br>","Year: %{x}<br>","Mass: %{y:.1f} kt","<extra></extra>")) %>%
      add_lines(y = ~Domestic_Supply,name = "Total Domestic supply", line = list( color = "#F46A25", width = 3),
                hovertemplate = paste0("<b>Domestic Supply</b><br>","Year: %{x}<br>","Mass: %{y:.1f} kt","<extra></extra>")) %>%
      layout(title = "Domestic Supply of Beef",
             xaxis = list(title = "Year"),
             yaxis = list(title = "mass, kt",
                          rangemode = "tozero"),
             barmode = "stack",
             legend = list(x = 1.05,
                           y = 1,
                           title = list(text = "Legend")),
             margin = list(r=100))
  })
  
  output$UK_Ratio_chart <- renderPlotly({
    
    plot_ly(Combined_UK_production_q, x = ~Year_Qs)%>%
      add_trace(y = ~Ratio, type = "scatter", mode = "lines", name = "Import percentage of UK Beef Supply",
                line = list(color = "#F46A25", width = 2),
                hovertemplate = paste0("<b>Import Ratio</b><br>","Year: %{x}<br>","Percentage: %{y:.1f} %","<extra></extra>")) %>%
      layout(title = "The percentage of imported beef to domestic supply has remained steady since 2022",
             xaxis = list(title = "Year"),
             yaxis = list(title = "Percentage",
                          rangemode = "tozero"),
             legend = list(x = 1.05,
                           y = 1,
                           title = list(text = "Legend")),
             margin = list(r=100),
             shapes = list(
               list(
                 type = "line",
                 x0 = "2021-Q1",
                 x1 = "2021-Q1",
                 y0 = 0,
                 y1 = 1,
                 yref = "paper",
                 line = list(
                   color = "black",
                   width = 2,
                   dash = "dash"
                 )
               )
             ),
             annotations = list(
               list(
                 x = "2021-Q1",
                 y = 0.85,
                 yref = "paper",
                 text = "TCA",
                 showarrow = FALSE,
                 xanchor = "left",
                 yanchor = "bottom"
               )
             ),
             shapes = list(
               list(
                 type = "line",
                 x0 = "2023-Q3",
                 x1 = "2023-Q3",
                 y0 = 0,
                 y1 = 1,
                 yref = "paper",
                 line = list(
                   color = "black",
                   width = 2,
                   dash = "dash"
                 )
               )
             ),
             annotations = list(
               list(
                 x = "2023-Q3",
                 y = 0.85,
                 yref = "paper",
                 text = "AUS/NZ EIF",
                 showarrow = FALSE,
                 xanchor = "left",
                 yanchor = "bottom"
               )
             ))
  })
  
  #############  UK Retail Beef Prices   ##############
  
  group_colors <- c(
    "EU"                        = "#12436D",
    "Brazil"                    = "#28A197",
    "Australia"                 = "#801650",
    "New Zealand"               = "#F46A25",
    "Uruguay"                   = "#3D3D3D",
    "Other"                     = "#A285D1"
  )
  
  output$UK_Retail_chart <- renderPlotly({
    
    plot_ly(retail_beef_prices, x = ~Date)%>%
      add_lines(y = ~all_beef, name = "Average Beef Price", line = list(color = "#F46A25")) %>%
      add_lines(y = ~Steak, name = "Beef steak/joints", line = list(color = "#801650")) %>%
      add_lines(y = ~Minced, name = "Beef minced/diced", line = list(color = "#12436D")) %>%
      layout(title = "UK retail beef prices increased rapidly during 2025",
             xaxis = list(title = "Year"),
             yaxis = list(title = "Price (pound/kg)",
                          rangemode = "tozero"),
             legend = list(x = 1.05,
                           y = 1,
                           title = list(text = "Legend")),
             margin = list(r=100))
  })
  
  #############  Farmgate  ############  
  
  output$Farmgate_chart <- renderPlotly({
    
    plot_ly(Farmgate_comb, x = ~Year_Qs)%>%
      add_lines(y = ~Price_pkg, name = "Great Britain", line = list(color = "#12436D")) %>%
      add_lines(y = ~Price_NZDkg, name = "New Zealand", line = list(color = "#F46A25")) %>%
      add_lines(y = ~Price_AUDkg, name = "Australia*", line = list(color = "#801650")) %>%
      add_lines(y = ~USD_kg, name = "Global Beef Price", line = list(color = "#28A197")) %>%
      layout(title = "The average GB farmgate price for beef has been higher than the global beef price since 2022 Q3",
             xaxis = list(title = "Year"),
             yaxis = list(title = "Price (pound/kg)",
                          rangemode = "tozero"),
             legend = list(x = 1.05,
                           y = 1,
                           title = list(text = "Legend")),
             margin = list(r=100))
  })
}

shinyApp(ui = ui, server = server)