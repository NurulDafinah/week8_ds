#week 8
install.packages("dplyr")
install.packages("readxl")
library(dplyr)
library(readxl)
student_data <- read.csv("C:/Users/User/Downloads/student_data.csv")
Student_fail<- Student_fail<- student_data[student_data$final_exam_mark< 40,]
View(Student_fail)
View(student_data)

Student_fail<- student_data %>% filter(final_exam_mark< 40)
View(Student_fail)

mydata1<-student_data%>% filter(final_exam_mark> 40) %>% arrange(desc(final_exam_mark))
View(mydata1)

mydata2 <- student_data%>% select(student_id,coursework_mark,final_exam_mark)
View(mydata2)

mydata4 = student_data%>% mutate(Total_Mark=(coursework_mark +
                                               final_exam_mark/200*100))
View(mydata4)

#descriptive statistic
data <- iris
head(data)
tail(data)
str(data)

min(data$Sepal.Length) #this produces 4.3
max(data$Sepal.Length) #this produces 7.9

range(data$Sepal.Length)

range(data$Sepal.Length)[1] #this produces 4.3
range(data$Sepal.Length) [2] #this produces 7.9

range_val <- range(data$Sepal.Length)
range_val[1]
range_val[2]

sd(data$Sepal.Length) #this produces 0.8280661
var(data$Sepal.Length) #this produces 0.6856935

mean(data$Sepal.Length) #this produces 5.843333
median(data$Sepal.Length) #this produces 5.8

summary(data)

summary(data$Sepal.Length)

A<-c(170.2, 181.5, 188.9, 163.9, 166.4, 163.7, 160.4, 175.8, 181.5)
quantile(A)
sort(A)
quantile(A,0.25)
quantile(A,0.75)

hist(iris$Sepal.Length,
     main = "Histogram of Sepal Length",
     xlab = "Sepal Length (cm)",
     ylab = "Frequency",
     col = "lightblue",
     border = "black")

data<-c(30,24,26,28,29,28,27,26,32,34,13,15,14,31,29,28,24,25,30,34,35,27,30,34,44,48)
boxplot(data, main = "Boxplot")
first_q<-quantile(data,0.25) #this is 26
third_q<-quantile(data,0.75) #this is 31.75
inter_q<-quantile(data,0.5)

#quartile
iqr<-IQR(data)

#lower xtreme
lower_extreme<-first_q - 1.5 * iqr
upper_extreme<-third_q + 1.5 * iqr

#how to deal with outlier
#remove the outlier
data_new <-data
data_new <- data_new[!data_new<lower_extreme]
data_new <- data_new[!data_new>upper_extreme]
data_new

#replace the outlier
data_new<- data
avg <- round(mean(data_new))#for the purpose of example we round up value
data_new[data_new<lower_extreme] <- avg
data_new[data_new>upper_extreme] <- avg
data_new

#replace with upper and lower value
data_new <- data
data_new[data_new<lower_extreme] <- lower_extreme
data_new[data_new>upper_extreme] <- upper_extreme
data_new
