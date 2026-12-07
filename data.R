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







