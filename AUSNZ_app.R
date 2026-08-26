library(tidyverse)
library(afcharts)
library(shiny)
library(plotly)
library(rsconnect)
library(dplyr)
library(sparklyr)
library(pysparklyr)
library(TradeDataTools)

# Connect to Databricks
sc <- TradeDataTools::connect_databricks()
###################   Data  ###################




###################  APP ######################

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
      font-size: 1.15rem;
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
      font-size: 1.8rem;
      font-weight: 600;
      color: #1f2937;
      margin-bottom: 10px;
      padding-left: 15px;
      border-left: 5px solid #012169;
      }
      
      .section-description {
      color: #6b7280;
      font-size: 1rem;
      line-height: 1.6;
      margin-bottom: 25px;
      }
      
      /* Inputs */
      
      .control-section {
      margin-bottom: 25px;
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
       "Australia / New Zealand Beef imports monitoring"
    ),
    
    p(
      class = "hero-subtitle",
      "The aim of this dashboard is to monitor the impact of increasing imports from Australia and New Zealand on UK beef production. "
    )
  ),
  
  div( ### Title and description ####
       class = "analysis-card",
       h2(class = "section-title",
          "Beef Imports"),
       p(class = "section-description",
         "HMRC OTS pivot data")
       
       #selectInput(
       #  "Variable",
       #  "Choose a variable:",
       #  choices = title_choices
       #),
       
       #h3(textOutput("var_title")),
       
       #p(class = "section-description",
       #textOutput("var_description")
       #),
       
       #tags$small(
       #  strong("Source: "),
       #  textOutput("var_source", inline = TRUE)
       #),
       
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
  
}

shinyApp(ui = ui, server = server)
