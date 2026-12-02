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









