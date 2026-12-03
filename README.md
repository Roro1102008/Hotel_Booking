# Hotel_Booking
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
