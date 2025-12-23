#cleaning the screen
rm(list=ls())

#loading libraries
library(tidyverse)
library(modelsummary)
library(ggplot2)
library(estimatr)
library(rlang)

#reading dataset
setwd("~/Desktop/R Project")
medins_data <- read.csv("Medical_Insurance.csv", stringsAsFactors = FALSE)

#viewing and checking the dataset variable types
view(medins_data)
summary(medins_data)
str(medins_data)

# Factor the categorical variables
medins_data$sex <- as.factor(medins_data$sex)
medins_data$smoker <- as.factor(medins_data$smoker)
medins_data$region <- as.factor(medins_data$region)
medins_data$children <- as.factor(medins_data$children)

# Check the structure to confirm
str(medins_data)

#checking for empty values
colSums (is.na (medins_data))

#plotting histogram
hist(medins_data$charges, breaks=40, main = "Insurance Premium", xlab = "$ Charges")

#log-transformation
medins_data$log_charges <- log(medins_data$charges)
hist(medins_data$log_charges,breaks=20, main = " Log Insurance Premium", xlab = "log of $")


#to check outliers if they are for a reason
Q1 <- quantile(medins_data$charges, 0.25)
Q3 <- quantile(medins_data$charges, 0.75)
IQR <- Q3 - Q1

outliers <- medins_data[medins_data$charges > (Q3 + 1.5 * IQR) | 
                          medins_data$charges < (Q1 - 1.5 * IQR), ]
print(outliers)

#correlation
cor(medins_data[ c("log_charges", "age", "bmi")])

explanatory_vars <- c("age", "bmi")

for (var in explanatory_vars) {
  p <- ggplot(medins_data, aes(x = !!sym(var), y = log_charges)) + 
    geom_point() + 
    geom_smooth(method = "lm", color = "blue") + 
    labs(title = paste(var, "vs. Log(charges)"), 
         x = var, 
         y = "Log(charges)")
  print(p)
  cat("Correlation between", var, "and Log of charges:", 
      cor(medins_data[[var]], medins_data$log_charges), "\n")
}

model <- lm_robust(log_charges ~ age + sex + bmi + children + smoker + region, 
                   data = medins_data)
summary(model)

library(ggplot2)
medins_data$Predicted <- predict(model, medins_data)
ggplot(medins_data, aes(x = Predicted, y = log_charges)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  ggtitle("Predicted vs. Actual Log(charges)") +
  theme_minimal()

# Remove outliers from the dataset
clean_data <- medins_data[medins_data$charges <= (Q3 + 1.5 * IQR) & 
                            medins_data$charges >= (Q1 - 1.5 * IQR), ]
clean_data$log_charges <- log(clean_data$charges)
model1 <- lm_robust(log_charges ~ age + sex + bmi + children + smoker + region, 
                   data = clean_data)
summary(model1)

library(ggplot2)
clean_data$Predicted <- predict(model1, clean_data)
ggplot(clean_data, aes(x = Predicted, y = log_charges)) +
  geom_point() +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  ggtitle("Predicted vs. Actual Log(charges) of clean data") +
  theme_minimal()
# After fitting your model on clean_data
clean_data$Predicted <- predict(model1, clean_data)
clean_data$Residuals <- clean_data$log_charges - clean_data$Predicted

# Residual plot: Predicted vs Residual
library(ggplot2)
ggplot(clean_data, aes(x = Predicted, y = Residuals)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red") +
  labs(title = "Residuals vs Predicted", x = "Predicted Log(charges)", y = "Residuals") +
  theme_minimal()