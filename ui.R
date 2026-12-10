#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(bsicons)
library(shinydashboard)



# Define UI for application that draws a histogram

dashboardPage(skin = "yellow",
  dashboardHeader(title = "Statistical Analysis"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Load data", tabName = "DataLoad", icon = icon("th")),
      menuItem("Data Exploration", tabName = "DataExploration", icon = icon("th")),
      menuItem("Data Analysis", tabName = "DataAnalysis", icon = icon("th")),
      menuItem("Correlation", tabName = "DataCorr", icon = icon("th")),
      menuItem("Data Visualization", tabName = "DataViz", icon = icon("th"))#,
      # menuItem("Charts", icon = icon("dashboard"), startExpanded = TRUE,
      #          menuSubItem("Variables", tabName = "Variable"),
      #          menuSubItem("Plot", tabName = "Plots")
      # )
    )

  ),
  
  
  dashboardBody(
 
    tabItems(
      tabItem(tabName = "DataLoad",
            fileInput("file1", "Choose a File", accept = ".csv", width = 900),
            verbatimTextOutput("file1_contents"),
            DT::dataTableOutput("table")
      
       ),
    
    
      
      tabItem(tabName = "DataExploration",
  
              box(width = 100,
                radioButtons(inputId = "logarithm",
                             label = "log transformation",
                             choices = list("None", "log2",
                                            "log10")
                ),
                
                radioButtons(inputId = "scaling",
                             label = "Scale",
                             choices = list("None", "Unit Variance",
                                            "Pareto")
                )
              ),
              
              
              box(title = "Principal Component Analysis",
                  solidHeader = TRUE,
                  collapsible = TRUE, width = 100,
                  plotOutput("displayPCA", height = 450),
                  downloadButton("downloadPCA_png", "PNG"),
                  downloadButton("downloadPCA_pdf", "PDF")
                  
                  )#,
              
              # box(title = "Heatmap",
              #     solidHeader = TRUE,
              #     collapsible = TRUE, width = 100,
              # 
              #     sliderInput("slider_samples", "Samples",
              #                 min = 1, max = 100, value = 5),
              # 
              #     sliderInput("slider_var", "Features",
              #                 min = 1, max = 100, value = 10),
              # 
              #     plotOutput("displayHeatmap", height = 450),
              #     downloadButton("downloadHeatmap_pdf", "PDF"),
              #     downloadButton("downloadHeatmap_png", "PNG")
              #     )
                  
              
              ),
    
    

      tabItem(tabName = "DataAnalysis",
              box(title = "Tests Statistiques",
                  solidHeader = TRUE,
                  collapsible = TRUE, width = 100,
                  
                radioButtons(inputId = "questions",
                             label = "What is your question?",
                             choices = list("Compare 2 groups", "Compare more than 2 groups"#,
                                            # "Proportion"
                                            )
                             ),
                
               
                selectInput("analysis", "Choose your Analysis:", 
                            choices = NULL
                            ),
                verbatimTextOutput("message"),
                
                selectInput("variablesStats", "Select variables:", #width = 100,
                            choices = NULL, multiple = FALSE),
                
                selectInput("Biological_Factor", "Select Biological factor:",
                            choices = NULL, multiple = TRUE)
               ),
              
              
              conditionalPanel(
                condition = "input.analysis == 'ANOVA'",
                box(title = "Histogram",
                    solidHeader = TRUE,
                    collapsible = TRUE, width = 50,
                    plotOutput("histo_anov")
                ),
                
                box(title = "Q-Q plot",
                    solidHeader = TRUE,
                    collapsible = TRUE, width = 50,
                    plotOutput("normal_anov"), 
                    tableOutput("resultStats_anov"),
                    verbatimTextOutput("resultStats_conclu_anov")
                ),
                
                
                box(title = "Equality of variances",
                    solidHeader = TRUE,
                    collapsible = TRUE, width = 100,
                    # plotOutput("homogeneityVar"),
                    tableOutput("resultStats_var_anov"),
                    verbatimTextOutput("resultStats_varConclu_anov")
                )
                
              
              ),
              
              
              conditionalPanel(
                condition = "input.analysis == 'T-test'",
                box(title = "Histogram",
                    solidHeader = TRUE,
                    collapsible = TRUE, width = 50,
                    plotOutput("histo")
                ),
                
                box(title = "Q-Q plot",
                    solidHeader = TRUE,
                    collapsible = TRUE, width = 50,
                    plotOutput("normal"),
                    tableOutput("resultStats"),
                    verbatimTextOutput("resultStats_conclu")
                ),
                
                
                
                box(title = "Equality of variances",
                    solidHeader = TRUE,
                    collapsible = TRUE, width = 100,
                    # plotOutput("homogeneityVar"),
                    tableOutput("resultStats_var"),
                    verbatimTextOutput("resultStats_varConclu")
                )
                
                
              ),
              
             
              box(title = "Results",
                  solidHeader = TRUE,
                  collapsible = TRUE, width = 100,
                  tableOutput("results_stats"),
                  downloadButton("downloadStats_res", "CSV")
                  
              ),
              

              box(title = "Plot",
                  solidHeader = TRUE,
                  collapsible = TRUE, width = 100,
                  selectInput("visualizationStats",
                              "Select plot:", width = 100,
                              list("Boxplot", "Violinplot")),
                  plotOutput("displayStats", height = 350),
                  downloadButton("downloadStats_res_png", "PNG"),
                  downloadButton("downloadStats_res_pdf", "PDF")
              )

       ),
      
      
      
    
    
    tabItem(tabName = "DataCorr",
            box(title = "Correlation",
                solidHeader = TRUE,
                collapsible = TRUE, width = 100,
                
                selectInput("variablesCorr", "Select 2 or more variables:",
                            choices = NULL, multiple = TRUE),
                
                radioButtons(inputId = "typeCorr",
                             label = "Which correlation",
                             choices = list("Pearson", 
                                            "Spearman")
                ),
               
            ),
           
            box(title = "Data",
                solidHeader = TRUE,
                collapsible = TRUE, width = 100,
                tableOutput("data_corr")
            ),

            
            box(title = "Plot",
                solidHeader = TRUE,
                collapsible = TRUE, width = 100,
                plotOutput("displayCorr", height = 450),
                downloadButton("downloadCorr_pdf", "PDF"),
                downloadButton("downloadCorr_png", "PNG")
            ),
            
            # box(title = "Plot",
            #     solidHeader = TRUE,
            #     collapsible = TRUE, width = 100,
            #     plotOutput("displayCorr", height = 450),
            #     downloadButton("downloadCorr_pdf_2", "PDF"),
            #     downloadButton("downloadCorr_png_2", "PNG")
            # )

            
    ),

      tabItem(tabName = "DataViz",
              
              box(collapsible = TRUE, width = 100,
                  
                selectInput("variables", "Select variables:", #width = 100,
                            choices = NULL, multiple = FALSE),
                
                selectInput("Biological_Factor", "Select Biological factor:", #width = 100,
                            choices = NULL, multiple = TRUE),
                
                selectInput("visualizations",
                            "Select plot:", #width = 100,
                            list("Boxplot",  "Violinplot", "RidgePlot",
                                 "Barplot", "Histogram")
                            #  "PieChart",
                             )
              ),
  
                box(title = "Summary",
                    solidHeader = TRUE,
                    collapsible = TRUE, width = 100,
                    tableOutput("tableSummay")
                ),
  
  
                
              box(title = "Plot",
                solidHeader = TRUE,
                collapsible = TRUE, width = 100,
                plotOutput("displayPlot", height = 350),
                downloadButton("downloadViz_pdf", "PDF"),
                downloadButton("downloadViz_png", "PNG")
              )

  
      )     
     )

  )
)


