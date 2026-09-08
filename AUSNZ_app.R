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

Beef_df_HS4 <- imports_monthly_hs4_country_dispatch_tbl %>%
  filter(hs4_code %in% c("0201", "0202")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

################### HS6 Data  ###################

imports_monthly_hs6_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_hs6_country_dispatch`")

Beef_df_HS6 <- imports_monthly_hs6_country_dispatch_tbl %>%
  filter(hs6_code %in% c("021020", "160250")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

################### CN8 Data  ###################

imports_monthly_com_country_dispatch_tbl <- tbl(sc,"`prd_dash_lab`.`euit_unrestricted`.`imports_monthly_com_country_dispatch`")

Beef_df_CN8 <- imports_monthly_com_country_dispatch_tbl %>%
  filter(com_code %in% c("02061095", "02062991", "02109951", "02109959", "16029061", "16029069")) %>%
  group_by(country_name_dispatch, year)%>%
  summarise(value     = sum(value)    / 1e6,
            net_mass  = sum(net_mass) / 1e6,
            .groups = "drop")%>%
  collect()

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
      "The aim of this dashboard is to monitor the impact of increasing imports from Australia and New Zealand on UK beef production. "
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
         "This section uses HMRC OTS pivot data. Here 'Beef' is defined as the following codes:
         0201, 0202, 021020, 160250, 02061095, 02062991, 02109951, 02109959, 16029061 and 16029069."),
       
       h3(class = "subsection-title",
          "Where does UK beef come from?"),
       
       fluidRow(column(6,
                       sliderInput("tree_year", "Year:",
                                   min = min(Beef_imports$year), max = max(Beef_imports$year),
                                   value = max(Beef_imports$year), step = 1, sep = ""),
                       
                       sliderInput("tree_top_n", "Number of countries shown:",
                                   min = 3, max = 15, value = 10)),
                column(12,
                       plotlyOutput("Top_importers_treemap", height = "300px"))
                ),
       
       fluidRow(column(6,
                       selectInput("metric", "Measure",
                                     choices = c( "Value (£m)" = "value",
                                                  "Net Mass (kt)" = "net_mass")))),
       fluidRow(
         column(12, plotlyOutput("Total_imports_chart", height = "350px"))
       )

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
    custom_value_box("UK Export Value", if (nrow(row) == 0) "N/A" else paste0("£", scales::comma(row$Value_m, accuracy = 0.1), "m"))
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
            textinfo = "label+value+percent parent",
            hovertemplate = paste0("<b>%{label}</b><br>",
                                   metric_label(), ": %{value}<br>",
                                   "%{percentParent}<extra></extra>")) %>%
      layout(title = paste("Top", input$tree_top_n, "UK Beef Import Sources,", input$tree_year))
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
            colors = group_colors, type = "bar") %>%
      layout(title = "Total UK Beef Imports by Year",
             xaxis = list(title = "Year", type = "category"),
             yaxis = list(title = metric_label()),
             barmode = "stack",
             legend = list(title = list(text = "Source")))
  })

}

shinyApp(ui = ui, server = server)
