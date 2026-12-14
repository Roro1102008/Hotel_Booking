library(shiny)
shinyUI(navbarPage(
  title = tags$span("Hotel Booking",
      style = "font-size: 28px; font-weight: bold; color: black;"),
  
  tabPanel("Raw Data",
    sidebarLayout(
      sidebarPanel(
        fileInput(
          "csv_file",
          "Upload a CSV file:",
          accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv")
        ),
      verbatimTextOutput("raw_rows")
      ),
      mainPanel(
        tableOutput("data")
      )
      )
    ),
    tabPanel("Cleaned Data",
      sidebarLayout(
        sidebarPanel(
          h4("Cleaning Summary"),
          verbatimTextOutput("clean_rows")
        ),
        mainPanel(
          tableOutput("clean")
        )
      )
    ),
    tabPanel("Visualization",
      sidebarLayout(
        sidebarPanel(
          selectInput(inputId ="vis",label = "Choose the vis"
                      ,choices = c("Booking & Cancellation By Hotel"="ch1","Lead Time By Cancellation"="ch2","Price By Hotel"="ch3"
                                   ,"Weekday vs Weekend"="ch4","Outliers in Lead Time & Price"="ch5") )
        ),
        mainPanel(
          uiOutput("vis_panel")
        )
      )),
    tabPanel("Algorithms",
      sidebarLayout(
        sidebarPanel(
          selectInput(inputId ="alg",label = "Choose Algorithm"
                      ,choices = c("K-Means Clustering"="k","Decision Tree"="t"))
        ),
        mainPanel(
          uiOutput("alg_panel")
        )
      ))
  
    
  )
)