#سهيلة


data<-read.csv(file.choose())
data
summary(data)
dim(data)
str(data)

sum(duplicated(data))
data = unique(data)
sum(duplicated(data))
data
sum(is.na(data))

outlier = boxplot(data$Booking_Lead_Days)$out
data = data[-which(data$Booking_Lead_Days%in%outlier),]
outlier2 = boxplot(data$Daily_Room_Rate)$out
data = data[-which(data$Daily_Room_Rate%in%outlier2),]
boxplot(data$Booking_Lead_Days)
boxplot(data$Daily_Room_Rate)
outlier3 = boxplot(data$Weekday_Nights)$out
data = data[-which(data$Weekday_Nights%in%outlier3),]
boxplot(data$Weekday_Nights)

data <- subset(data,Adults!=0)
data <- subset(data,Daily_Room_Rate!=0)

write.csv(data,"Cleaned_Data",row.names = FALSE)
data <-read.csv("Cleaned_Data")

#روان


install.packages("rpart")
install.packages("rpart.piot")
install.packages("readxl")
library(rpart)
library(rpart.plot)
library(readxl)
cleaned_data<- read.csv(file.choose())
View(cleaned_data)
new_data<-rpart(Canceled~.,data =cleaned_data,minsplit=3)
rpart.plot(new_data)
# training & testing  عشان نشوف الشجرة فهمت البيانات ولا لا
set.seed(123)
n<-nrow(cleaned_data)
train_index<-sample(1:n,size = 0.7*n)
train_data<-cleaned_data[train_index,]
test_data<-cleaned_data[-train_index,]
train_tree<-rpart(Canceled~.,train_data,minsplit=3)
rpart.plot(train_tree)
#بندي للشجرة صفوف الاختبار من غير اجابات 
prediction<-predict(train_tree,test_data,type = "class")
prediction
table(prediction,test_data$Canceled)  #بنقارن اجابتها بالاجابات الحقيقيى الصح اللي كنا شايلينها 
accuracy<-(1195+69)/(1195+69+32+551)
accuracy
#عزة


data<-read.csv(file.choose())
data2 <- scale(data[, c("Booking_Lead_Days", "Weekend_Nights", "Weekday_Nights","Adults","Children","Daily_Room_Rate")])

set.seed(42)
wss <- sapply(1:10, function(k) {
  kmeans(data2, centers = k, nstart = 25)$tot.withinss
})

plot(1:10, wss, type = "b", pch = 19, frame = FALSE,
     xlab = "number of cluster (k)",
     ylab = "Total Within-Cluster Sum of Squares (WSS)",
     main = "Elbow Method for Optimal k")

Data <- kmeans(data2, centers = 4, nstart = 25)
Data$size
Data$centers

#------------------------------------------------
library(cluster)
clusplot(data2, Data$cluster, color = TRUE, shade = FALSE, labels = 4,
         lines = 0, cex = 0.5, main = "cluster plot(kmean)")

#------------------------------------------------
plot(data[, 2], data[, 7],
     col = Data$cluster,
     pch = 19, cex = 0.6,
     xlab = names(data)[2],
     ylab = names(data)[7],
     main = "K-Means Clusters")

legend("topright",
       legend = paste("Cluster", 1:length(Data$size)),
       col = 1:length(Data$size),
       pch = 19, cex = 0.8)

#--------------------------------------------------------------------------------
library(shiny)

ui <- fluidPage(
  titlePanel("البيانات بعد التنظيف"),
  tableOutput("my_table"),
  plotOutput("my_plot")
  
)
server <- function(input, output) {
  output$my_plot <- renderPlot({
    plot(
      x = data$Booking_Lead_Days,
      y = data$Daily_Room_Rate,
      pch = 19,
      cex = 0.6,
      col = "steelblue",
      xlab = "Booking Lead Days",
      ylab = "Daily Room Rate",
      main = "Booking Lead Days vs Daily Room Rate"
    )
  })
  
  output$my_table <- renderTable({
    data
  })

}
shinyApp(ui = ui, server = server)


#سچى


data <- read.csv("Cleaned_Data.csv")
View (data)
colnames(data)

summary(data$Daily_Room_Rate)
hist(data$Daily_Room_Rate,
     col="pink",
     border = "darkgray",
     main ="ADR Histogram",
     xlab = "Daily room rate",
     ylab = "Num of bookings"
       )



summary(data$Weekday_Nights)
summary (data$Weekend_Nights)
plot(data$Weekday_Nights,
     data$Weekend_Nights,
  xlab = "Weekday Nights",ylab ="Weekend Nights",
     main = "Weekdays vs Weekend Nights",
  col = "hotpink",
  pch= 19
  )


#خديجه

cleaned_data<-read.csv("Cleaned_Data")
dim(cleaned_data)
str(cleaned_data)
summary(cleaned_data)
hotel_cancel<-table(cleaned_data$Canceled,cleaned_data$Hotel_Type)
hotel_cancel
barplot(hotel_cancel,
        main = "Hotel booking vs canceling",
        xlab="hotel type",
        ylab="number of booking",
        col=c("green","red"),
        legend=c("not canceled","canceled"),
        beside =TRUE)

# زينة
df <- read.csv("Hotel_Booking.csv")

names(df)
str(df)
sum(is.na(df$Booking_Lead_Days))

sum(duplicated(df))
df <- unique(df)
#par(mfrow=c(2,2))
outliers <- boxplot(df$Booking_Lead_Days, plot = TRUE,
                    main="Unique booking")$out
length(outliers)
round(length(outliers) / nrow(df) * 100, 2)
boxplot(df$Booking_Lead_Days,plot = FALSE,
        main = "Lead Time (Deduplicated Data)",
        ylab = "Days before arrival")

boxplot(Booking_Lead_Days ~ Canceled, data = df,
        main = "Lead Time by Cancellation Status",
        xlab = "Canceled",
        ylab = "Days before arrival")

hist(df$Booking_Lead_Days, breaks = 50,
     col = "lightblue", border = "white",
     main = "Lead Time Distribution",
     xlab = "Days before arrival",
     ylab = "Number of bookings")






