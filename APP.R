library(shiny)
library(shinythemes)
ui<-shinyUI(navbarPage(
  title = tags$span("Hotel Booking",
                    style = "font-size: 28px; font-weight: bold; color: white;"),
  theme = shinytheme("flatly"),
  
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
))
server<-shinyServer(function(input,output){
  data <- reactive({
    req(input$csv_file)
    read.csv(input$csv_file$datapath, stringsAsFactors = FALSE)
  })
  output$data <- renderTable({
    data()
  })
  cleaned_data <- reactive({
    data <- data()
    data = unique(data)
    data = na.omit(data)
    
    data <- subset(data,Adults!=0)
    data <- subset(data,Daily_Room_Rate!=0)
    
  })
  output$clean <- renderTable({
    cleaned_data()
  })
  output$raw_rows <- renderText({
    paste("Total Raw Data Rows: ",nrow(data()))
  })
  output$clean_rows <- renderText({
    paste("Total Cleaned Data Rows: ",nrow(cleaned_data()))
  })
  output$vis_panel <- renderUI({
    if(input$vis == "ch1"){
      tagList(
        h3("Booking & Cancellation By Hotel"),
        plotOutput("ch1_out"))
    }else if(input$vis == "ch2"){
      tagList(
        h3("Lead Time By Cancellation"),
        plotOutput("ch2_out", height = "750px", width = "100%"))
    }else if(input$vis == "ch3"){
      tagList(
        h3("Price By Hotel"),
        plotOutput("ch3_out", height = "750px", width = "100%"))
    }else if(input$vis == "ch4"){
      tagList(
        h3("Weekday vs Weekend"),
        plotOutput("ch4_out"))
    }else if(input$vis == "ch5"){
      tagList(
        h3("Outliers in Lead Time & Price"),
        plotOutput("ch5_out", height = "750px", width = "100%"))
    }
  })
  output$ch1_out <- renderPlot({data <- cleaned_data()
  hotel_cancel <- table(data$Canceled,data$Hotel_Type)
  cancel_percent <- round(
    prop.table(hotel_cancel, margin = 2) * 100,1)
  bp <- barplot(
    hotel_cancel,
    main = "Hotel booking vs canceling",
    xlab = "hotel type",
    ylab = "number of booking",
    col = c("green", "red"),
    legend = rownames(hotel_cancel),
    beside = TRUE,
    ylim = c(0,max(hotel_cancel) * 1.2))
  # Percentage Labels
  text(bp,hotel_cancel,
       labels = paste0(cancel_percent, "%"),pos = 3,cex = 0.8)
  })
  output$ch2_out <- renderPlot({data <- cleaned_data()
  par(mfrow=c(2,1))
  boxplot(Booking_Lead_Days ~ Canceled, data = data,
          main = "Lead Time by Cancellation Status",
          xlab = "Canceled",
          ylab = "Days before arrival")
  
  hist(data$Booking_Lead_Days, breaks = 50,
       col = "lightblue", border = "white",
       main = "Lead Time Distribution",
       xlab = "Days before arrival",
       ylab = "Number of bookings"
  )})
  output$ch3_out <- renderPlot({data <- cleaned_data()
  par(mfrow=c(2,1))
  hist(data$Daily_Room_Rate,
       col="pink",
       border = "darkgray",
       main ="ADR Histogram",
       xlab = "Daily room rate",
       ylab = "Num of bookings")
  boxplot(
    Daily_Room_Rate ~ Hotel_Type,
    data = data,
    col = "pink",
    main = "Daily Room Rate By Hotel Type",
    xlab = "Hotel Type",
    ylab = "Daily Room Rate"
  )
  })
  output$ch4_out <- renderPlot({data <- cleaned_data()
  plot(data$Weekday_Nights,
       data$Weekend_Nights,
       xlab = "Weekday Nights",ylab ="Weekend Nights",
       main = "Weekdays vs Weekend Nights",
       col = "hotpink",
       pch= 19
  )})
  output$ch5_out <- renderPlot({data <- cleaned_data()
  par(mfrow=c(2,1))
  boxplot(data$Daily_Room_Rate,
          main="Outliers in daily room rate (ADR)"
          ,xlab="Daily Room Rate")
  
  outliers <- boxplot(data$Booking_Lead_Days, plot =FALSE )$out
  length(outliers)
  round(length(outliers) / nrow(data) * 100, 2)
  boxplot(data$Booking_Lead_Days,plot = TRUE ,
          main = "Unique data",
          xlab = "Days before arrival")
  })
  output$alg_panel <- renderUI({
    if(input$alg == "k"){
      tagList(
        h3("K-Means Clustering"),
        plotOutput("k_out", height = "750px", width = "100%"))
    }else if(input$alg == "t"){
      tagList(
        h3("Decision Tree"),
        plotOutput("t_out"))
    }
  })
  output$k_out <- renderPlot({data <- cleaned_data()
  par(mfrow=c(2,1))
  robust_scale<-function(x){
    med<-median(x,na.rm=TRUE)
    iqr_val<-IQR(x,na.rm = TRUE)
    if(is.na(iqr_val)||iqr_val==0){
      return(x-med)
    }
    (x-med)/iqr_val
  }
  data2<-as.data.frame(lapply(data[,c(2,3,4,5,6,7)],robust_scale))
  set.seed(42)
  wss<-sapply(1:10, function(k){
    kmeans(data2,centers=k)$tot.withinss
  })
  plot(1:10,wss,type="b",pch=19,frame=FALSE,
       xlab="numper of cluster (k)",
       ylab="Total Within-Cluster Sum of Squares (WSS)",
       main="Elbow Method for Optimal k")
  Data<-kmeans(data2,centers = 4)
  Data$size
  Data$centers
  
  library(cluster)
  clusplot(data2, Data$cluster,
           color = TRUE, shade = FALSE,
           labels = 4, lines = 0,
           cex = 0.5,
           main = "Cluster Plot (K-Means)")
  })
  
  output$t_out <- renderPlot({data <- cleaned_data()
  library(rpart)
  library(rpart.plot)
  library(readxl)
  new_data<-rpart(Canceled~.,data =data,minsplit=3)
  rpart.plot(new_data)
  # training & testing  عشان نشوف الشجرة فهمت البيانات ولا لا
  set.seed(123)
  n<-nrow(data)
  train_index<-sample(1:n,size = 0.7*n)
  train_data<-data[train_index,]
  test_data<-data[-train_index,]
  train_tree<-rpart(Canceled~.,train_data,minsplit=3)
  rpart.plot(train_tree)
  #بندي للشجرة صفوف الاختبار من غير اجابات 
  prediction<-predict(train_tree,test_data,type = "class")
  prediction
  ac<-table(prediction,test_data$Canceled)  #بنقارن اجابتها بالاجابات الحقيقيى الصح اللي كنا شايلينها 
  accuracy<-(sum(diag(ac)))/(sum(ac))
  accuracy})
  
})
shinyApp(ui=ui,server=server)

