#سهيلة

data<-read.csv("C:/Users/Enter Computer/Downloads/Hotel_Booking.csv"
               ,na.strings = c("", " ", "NA", "NaN"), strip.white = TRUE)
data
dim(data)
str(data)
summary(data)

sum(duplicated(data))
data = unique(data)
sum(duplicated(data))
data
sum(is.na(data))

data <- subset(data,Adults!=0)
data <- subset(data,Daily_Room_Rate!=0)

write.csv(data,"Cleaned_Data",row.names = FALSE)
cleaned_data <-read.csv("Cleaned_Data")

################################################################################

#روان
# install.packages("rpart")
# install.packages("rpart.plot")
library(rpart)
library(rpart.plot)

#cleaned_data <- read.csv(file.choose())
#View(cleaned_data)
# تحويل عمود Canceled إلى factor لضمان إن الشجرة تشتغل Classification
cleaned_data$Canceled <- as.factor(cleaned_data$Canceled)

# training & testing - عشان نشوف الشجرة فهمت البيانات ولا لا
set.seed(123)
n <- nrow(cleaned_data)
train_index <- sample(1:n, size = 0.7 * n)
train_data <- cleaned_data[train_index, ]
test_data <- cleaned_data[-train_index, ]

# بناء ورسم شجرة القرار على بيانات التدريب
train_tree <- rpart(Canceled ~ ., data = train_data, minsplit = 3)
rpart.plot(train_tree,nn=TRUE)

# بندي للشجرة صفوف الاختبار من غير إجابات
prediction <- predict(train_tree, test_data, type = "class")
#prediction
# عرض الـ Confusion Matrix
ac <- table(prediction, test_data$Canceled)
ac

# حساب الدقة (Accuracy)
accuracy <- sum(diag(ac)) / sum(ac)
accuracy

################################################################################

#عزة

robust_scale<-function(x){
  med<-median(x,na.rm=TRUE)
  iqr_val<-IQR(x,na.rm = TRUE)
  if(is.na(iqr_val)||iqr_val==0){
    return(x-med)
  }
  (x-med)/iqr_val
}
data2<-as.data.frame(lapply(cleaned_data[,c(2,3,4,5,6,7)],robust_scale))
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

################################################################################

#سچى

View (cleaned_data)
colnames(cleaned_data)

summary(cleaned_data$Daily_Room_Rate)
hist(cleaned_data$Daily_Room_Rate,
     col="pink",
     border = "darkgray",
     main ="ADR Histogram",
     xlab = "Daily room rate",
     ylab = "Num of bookings"
)



summary(cleaned_data$Weekday_Nights)
summary (cleaned_data$Weekend_Nights)
plot(cleaned_data$Weekday_Nights,
     cleaned_data$Weekend_Nights,
     xlab = "Weekday Nights",ylab ="Weekend Nights",
     main = "Weekdays vs Weekend Nights",
     col = "hotpink",
     pch= 19
)

boxplot(data$Daily_Room_Rate~data$Hotel_Type,
        main = "Daily room rates in different hotels",
       xlab = "Hotel type",
       ylab = "Daily room rate",
        col = "pink"
)

################################################################################

#خديجه

dim(cleaned_data)
str(cleaned_data)
summary(cleaned_data)
hotel_cancel<-table(cleaned_data$Canceled,cleaned_data$Hotel_Type)
hotel_cancel
cancel_percent<-round(prop.table(hotel_cancel,margin=2)*100,1)
cancel_percent 
bp<-barplot(hotel_cancel,
        main = "Hotel booking vs canceling",
        xlab="hotel type",
        ylab="number of booking",
        col=c("green","red"),
        legend=c("not canceled","canceled"),
        beside =TRUE,
        ylim=c(0,4500)
           )
text(bp,hotel_cancel,labels=c("62.5%","37.5%","73.2%","26.8%"),pos=3)
################################################################################

# زينة

outliers <- boxplot(cleaned_data$Booking_Lead_Days, plot =FALSE )$out
length(outliers)
round(length(outliers) / nrow(cleaned_data) * 100, 2)
boxplot(cleaned_data$Booking_Lead_Days,plot = TRUE ,
        main = "Unique data",
        ylab = "Days before arrival")

boxplot(Booking_Lead_Days ~ Canceled, data = cleaned_data,
        main = "Lead Time by Cancellation Status",
        xlab = "Canceled",
        ylab = "Days before arrival")

hist(cleaned_data$Booking_Lead_Days, breaks = 50,
     col = "lightblue", border = "white",
     main = "Lead Time Distribution",
     xlab = "Days before arrival",
     ylab = "Number of bookings")

################################################################################

#رفيدة

boxplot(cleaned_data$Daily_Room_Rate,
        main="Outliers in daily room rate (ADR) - original data"
        ,xlab="Daily Room Rate")
