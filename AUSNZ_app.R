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


###################  World Beef #################

World_beef_exports <- read_excel("World beef.xlsx")%>%
  rename("2021" = "Exported value in 2021", 
         "2022" = "Exported value in 2022",
         "2023" = "Exported value in 2023",
         "2024" =  "Exported value in 2024",
         "2025" =  "Exported value in 2025")%>%
  pivot_longer(cols = c("2021","2022","2023","2024", "2025") ,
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
  pivot_longer(cols = c("2021","2022","2023","2024", "2025") ,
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

################### HS4 Data  ###################

imports_monthly_hs4_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_hs4_country_dispatch`")

AusNZ_Beef_df_HS4 <- imports_monthly_hs4_country_dispatch_tbl %>%
  filter(country_name_dispatch %in% c("Australia", "New Zealand"),
         hs4_code %in% c("0201", "0202")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

################### HS6 Data  ###################

imports_monthly_hs6_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_hs6_country_dispatch`")

AusNZ_Beef_df_HS6 <- imports_monthly_hs6_country_dispatch_tbl %>%
  filter(country_name_dispatch %in% c("Australia", "New Zealand"),
         hs6_code %in% c("021020", "160250")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

################### CN8 Data  ###################

imports_monthly_com_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_com_country_dispatch`")

AusNZ_Beef_df_CN8 <- imports_monthly_com_country_dispatch_tbl %>%
  filter(country_name_dispatch %in% c("Australia", "New Zealand"),
         com_code %in% c("02061095", "02062991", "02109951", "02109959", "16029061", "16029069")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

################### COMBINED BEEF DATA ###################

AUSNZ_Beef_imports <- rbind(AusNZ_Beef_df_HS4, AusNZ_Beef_df_HS6, AusNZ_Beef_df_CN8)%>%
  group_by(year, country_name_dispatch)%>%
  summarise(value = sum(value),
            net_mass = sum(net_mass))%>%
  rename('value, £m' = 'value',
         'Net mass, kg' = 'net_mass')
  
  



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
  font-size: 1rem;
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
      "The aim of this dashboard is to monitor the impact of increasing imports from Australia and New Zealand on UK beef production. "
    )
  ),
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "The World of Beef"),
       p(class = "section-description",
         "Trademap data 2021-2025"),
       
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
                  plotlyOutput("Beef_export_treemap", height = "500px")
                  ),
         tabPanel("Imports",
                  fluidRow(
                    column(6, uiOutput("UK_import_rank_box")),
                    column(6, uiOutput("UK_import_value_box"))
                  ),
                  br(),
           plotlyOutput("Beef_import_treemap", height = "500px"))
       )
       
  ),
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "Beef Imports"),
       p(class = "section-description",
         "HMRC OTS pivot data")
       
       # plotlyOutput("chart", height = "600px")
  ),
  
  ######################   INDEXED COMPARISON  ############################  
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "UK domestic beef production"),
       p(class = "section-description",
         "Compare multiple economic indicators after rebasing them to a common base year."),
       
       p(h4("Using the drop downs below you can compare between multiple varables overtime, choosing a year of comparison to index the variables. " )),
       
       helpText(
         "Log scale makes it easier to compare growth paths when variables have very different growth rates. Equal vertical distances represent equal percentage changes rather than equal absolute index changes."
       ),
       helpText(
         "This is recommended when comparing variables such as GDP, debt, exports and population over long periods. A log scale highlights relative (%) growth rather than absolute increases."
       )
       #selectInput("CompareVars", "Choose variables to compare:",
       #            choices  = title_choices,
       #            multiple = TRUE),
       #numericInput("BaseYear", "Index base year:",
       #             value = 2000, min = 1970, max = 2023, step = 1),
       #plotlyOutput("chart_comparison", width = "100%", height = "600px")
       
  ), # close div
  
  ######################   CORRELATION COMPARISON  ############################   
  div(
    class = "analysis-card",
    h2(
      class = "section-title",
      "Relationship Analysis"
    ),
    p(
      class = "section-description",
      "Investigate the relationship between two variables using a
    dynamic scatter plot and correlation statistics."
    ),
    
    p(style = "font-size: 18px;",
      "Compare two variables directly against each other over time."),
    helpText(
      "Each point is one year. The line connecting points follows chronological order, so you can see the path the relationship has taken over time rather than just a static scatter. The grey trend line is a simple linear fit (OLS) and the correlation coefficient below the chart summarises how closely the two variables move together on a scale from -1 (perfectly opposite) to +1 (perfectly aligned)."
    )
    
    #checkboxInput(
    #  "standardise_vs",
    #  "Standardise variables (z-scores)",
    #  value = FALSE),
    #helpText(
    #  "Rescales both variables to the same units - standard deviations from their own mean - so a variable measured in billions and one measured in percentage points can be compared on the same axes without one visually dominating the other. This changes the scale of the chart but does not change the correlation coefficient itself."
    #),
    
    #checkboxInput(
    # "diff_vs",
    # "Use year-on-year changes (removes spurious trend correlation)",
    # value = FALSE),
    #helpText(
    #  "Two series that both trend over time (e.g. GDP and population) can show a high correlation purely because they share a common upward trend, not because they're actually related. Ticking this box correlates year-on-year changes instead of raw levels, which strips out shared trends and reveals whether the variables genuinely move together from one year to the next. This answers a different question to the levels correlation ('do they move together year to year?' vs 'do they trend together over time?') - it isn't strictly more correct, just a different, trend-robust lens, and it will typically show a lower r than the levels version."
    #),
    
    #selectInput(
    #  inputId = "x_var",
    #  label = "Choose x axis variable:",
    #  choices = title_choices),
    #
    #selectInput(
    #  inputId = "y_var",
    #  label = "Choose y axis variable:",
    #  choices = title_choices),
    
    #br(),
    
    #plotlyOutput("chart2", width = "100%", height = "600px"),
    #verbatimTextOutput("corr_text")
  ), # close div
  
  div(class = "footer-section",
      h4("Data sources & caveats", class = "footer-heading"),
      div(class = "footer-content",
          p(strong("Data sources:"), "All the data presented is taken from the Bank of England, ONS and Institue for fiscal studies"),
          p(strong("Caveats:"), "Think of something"),
          p(em("Created by Aadam Akbar 25/08/2026 | For any further questions please get in contact."))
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
              "Exports: £%{value}m<br>",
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
              "Imports: £%{value}m<br>",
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
    custom_value_box("UK Export Rank", if (nrow(row) == 0) "N/A" else paste0("#", row$Rank))
  })
  
  output$UK_export_value_box <- renderUI({
    row <- UK_export_row()
    custom_value_box("UK Export Value", if (nrow(row) == 0) "N/A" else paste0("£", scales::comma(row$Value_m, accuracy = 0.1), "m"))
  })
  
  output$UK_import_rank_box <- renderUI({
    row <- UK_import_row()
    custom_value_box("UK Import Rank", if (nrow(row) == 0) "N/A" else paste0("#", row$Rank))
  })
  
  output$UK_import_value_box <- renderUI({
    row <- UK_import_row()
    custom_value_box("UK Export Value", if (nrow(row) == 0) "N/A" else paste0("£", scales::comma(row$Value_m, accuracy = 0.1), "m"))
  })
  
  
  
  #Beef_data_reactive({
    
    
  #})
  
  #AusNZ_Beef_plot <- AUSNZ_Beef_imports%>%
  #  select(-"net_mass")%>%
   # group_by(year)%>%
   # summarise(value = sum(value))
  
  #ggplot(data = AusNZ_Beef_plot, aes(x = year, y = value))+
   # geom_line()
  
}

shinyApp(ui = ui, server = server)
