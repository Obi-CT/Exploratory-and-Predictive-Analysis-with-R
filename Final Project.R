#Name: Obinna Onyedum
#R Final Project
#11-22-2024

#TASK 1 - Data Exploration
#loading packages and datasets
library(ggplot2)
library(pastecs)
library(tidyverse)

df<-read.csv("C:/Users/Obinna Onyedum/Documents/SHP RUTGERS/COURSE WORK/FALL 2024/R/Project/splicing_data.csv",header=TRUE)

#Descriptive Statistics of variables in dataset
stat.desc(df)

#Identifying missing variables and outliers
sapply(df, function(x) sum(is.na(x)))
sum(is.na(df))

ggplot(df, aes(y=SplicingFactor1)) +
  geom_boxplot(fill = "grey", color = "black", outlier.color = "red")+
  labs(title = "Box Plot of Splicing Factor 1")
ggplot(df, aes(y=SplicingFactor2)) +
  geom_boxplot(fill = "grey", color = "black", outlier.color = "red")+
  labs(title = "Box Plot of Splicing Factor 2")
ggplot(df, aes(y=SplicingFactor3)) +
  geom_boxplot(fill = "grey", color = "black", outlier.color = "red")+
  labs(title = "Box Plot of Splicing Factor 3")
ggplot(df, aes(y=SplicingEvent)) +
  geom_boxplot(fill = "grey", color = "black", outlier.color = "red")+
  labs(title = "Box Plot of Splicing Event")

boxplot.stats(df$SplicingFactor1)$out
boxplot.stats(df$SplicingFactor2)$out

#Generating correlation matrix between splicing factors and splicing event
cor_df<- subset(df,select=c(SplicingFactor1,SplicingFactor2,SplicingFactor3,SplicingEvent))
cor(cor_df,use="complete.obs", method = "pearson")
cor.test(df$SplicingEvent,df$SplicingFactor1)
cor.test(df$SplicingEvent,df$SplicingFactor2)
cor.test(df$SplicingEvent,df$SplicingFactor3)

##TASK 2 - Data Visualization
#Exploring Distribution of Variables

ggplot(df, aes(SplicingFactor1)) +
  geom_histogram(aes(y = ..density..), fill = "grey", color = "black", binwidth = 0.5) +
  geom_density(color = "blue", size = 1) +
  labs(title = "Distribution of Splicing Factor 1", 
       x = "Splicing Factor 1", 
       y = "Density")


ggplot(df, aes(SplicingFactor2)) +
  geom_histogram(aes(y = ..density..), fill = "grey", color = "black", binwidth = 0.5) +
  geom_density(color = "blue", size = 1) +
  labs(title = "Distribution of Splicing Factor 2", 
       x = "Splicing Factor 2", 
       y = "Density")

ggplot(df, aes(SplicingFactor3)) +
  geom_histogram(aes(y = ..density..), fill = "grey", color = "black", binwidth = 0.5) +
  geom_density(color = "blue", size = 1) +
  labs(title = "Distribution of Splicing Factor 3", 
       x = "Splicing Factor 3", 
       y = "Density")

ggplot(df, aes(SplicingEvent)) +
  geom_histogram(aes(y = ..density..), fill = "grey", color = "black", binwidth = 0.5) +
  geom_density(color = "blue", size = 1) +
  labs(title = "Distribution of Splicing Event", 
       x = "Splicing Event", 
       y = "Density")


#Exploring Relationship between Splicing Event and Splicing Factors
ggplot(df,aes(x=SplicingFactor1, y=SplicingEvent))+
  geom_point() +
  geom_smooth(method = "lm", se = TRUE,  color = "red", alpha=0.1) +
  labs(title = "Splicing Factor 1 vs Splicing Event",  x = "Splicing Factor 1", y = "Splicing Event")

ggplot(df,aes(x=SplicingFactor2, y=SplicingEvent))+
  geom_point() +
  geom_smooth(method = "lm", se = TRUE,  color = "red", alpha=0.1) +
  labs(title = "Splicing Factor 2 vs Splicing Event",  x = "Splicing Factor 2", y = "Splicing Event")

ggplot(df,aes(x=SplicingFactor3, y=SplicingEvent))+
  geom_point() +
  geom_smooth(method = "lm", se = TRUE,  color = "red", alpha=0.1) +
  labs(title = "Splicing Factor 3 vs Splicing Event",  x = "Splicing Factor 3", y = "Splicing Event")

#TASK 3 - Predictive Modeling
#Splitting dataset
set.seed(1)
train_df<- df %>% dplyr::sample_frac(0.7)
test_df<- dplyr::anti_join(df, train_df, by = 'SubjectID')

# linear regression model with the training set
model <- lm(SplicingEvent ~ SplicingFactor1 + SplicingFactor2 + SplicingFactor3, data = train_df)
summary(model)

# Making predictions on the testing set
predictions <- predict(model, newdata = test_df)
predictions
#Model Performance evaluation
mse <- mean((test_df$SplicingEvent - predictions)^2)
mse
test_df$predicted_values <- predictions

ggplot(test_df, aes(x = predicted_values, y = SplicingEvent)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "red", alpha = 0.1) +
  labs(title = "Predicted vs Actual Splicing Event", x = "Predicted Values", y = "Actual Splicing Event")
