# Data Import
library(readr)
my_data <- read_csv("People Fitness in different lifestyles (Responses).csv",
                    + col_types = cols(`Overall how would you rate your mental health?` =
                                         col_number()))
View(my_data)

# Data Viewing
names(my_data)
head(my_data)
tail(my_data)

# nstalling Packages
install.packages("tidyr")
library(tidyr)

# clean data
clean<-drop_na(my_data)
View(clean)
str(clean)
clean$AGE<-as.factor(clean$AGE)
mean(clean$`Overall how would you rate your mental health?`)
x<-mean(clean$`Overall how would you rate your mental health?`)
clean$MENTAL_CONDITION<-as.factor((ifelse(clean$`Overall how would you rate your
                                          mental health?`>x,"bad","good")))
str(clean)
View(clean)
Logistic Regreesion

# To install Package
install.packages("caTools")
install.packages("caret")
install.packages("ggplot2")
install.packages("lattice")

# Load necessary libraries
library(caTools)
library(caret)
library(ggplot2)
library(lattice)

# Load the data set
data<- read.csv (My_Project, fileEncoding = "ISO-8859-1")

# Remove rows with missing values
data<-na.omit(clean)

# Convert categorical variables into factors
data$Age <-as.factor(data$Age)
data$Gender <- as.factor(data$Gender)
data$Email<-as.factor(data$Email)
data$Phone Number <-as.factor(data$Phone Number)

#Split the data into training and test sets (70% training, 30% testing)
set.seed(123)
split <-sample.split(data$Age, SplitRatio = 0.7)
train <- subset(data, split == TRUE)
test <- subset(data, split == FALSE)

#Build the Logistic Regression model
model <- glm(Age + Gender + Email, data = train, family = "binomial")

# Predict on test data
predictions <- predict(model, newdata = test, type = "response")
predicted_classes <- ifelse(predictions > 0.5, 1, 0)

#Convert actual and predicted to factors for accuracy comparison
test$Age <-as.numeric(as.factor(test$Age)) - 1
predicted_classes <- as.numeric(predicted_classes)

#Calculate accuracy
confusionMatrix <-table(Predicted = predicted_classes, Actual = test$Age)
accuracy <- sum(diag(confusionmatrix))/sum(confusionMatrix)
print(paste("Accuracy: ", accuracy))

#To Demonstruate The Linear Equation In R

# Create the scatter plot
plot(data$Years_Exp, data$Salary,
     xlab = "Years Experienced",
     ylab = "Salary",
     main = "Scatter Plot of Years Experienced vs Salary")

install.packages('caTools')
library(caTools)

split = sample.split(data$Salary, SplitRatio = 0.7)
trainingset = subset(data, split == TRUE)
testset = subset(data, split == FALSE)

# Fitting Simple Linear Regression to the Training set
lm.r= lm(formula = Salary ~ Years_Exp,
         data = trainingset)

#Summary of the model
summary(lm.r)


# Create a data frame with new input values
new_data <- data.frame(Years_Exp = c(4.0, 4.5, 5.0))

# Predict using the linear regression model
predicted_salaries <- predict(lm.r, newdata = new_data)

# Display the predicted salaries
print(predicted_salaries)
