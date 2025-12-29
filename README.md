library(ggplot2)
library(dplyr)
library(car)

#Import Original Data set 
Data <- read.csv("300_companies.csv")
Data

#Assigning numerical values for non-numeric values
State_Data <- c("California"=1,"Florida"=2,"New York" = 3)
Data$State <- as.numeric(factor(Data$State))
Data$State

Data <- na.omit(Data)
Data
View(Data)
names(Data)

#Check for missing values in the entire data set
missing_values <- sum(is.na(Data))
missing_values

#Check the number of null values in the entire data set
all_null_values <- is.null(Data)
all_null_values 

#summary of data set
summary(Data)

#Standeerd deviation
sd_values <- apply(Data, 2, sd)
sd_values

#Check correlation original data set
original_correlation <- cor(Data)  
original_correlation

#boxplots
New_Data <- Data[,-4]  #remove categorical variable
All_plot <- boxplot(New_Data)

#After get boxplot we can see outliers in dataset
#Function to remove outlines based on IQR
remove_outliers <- function(Data, columns) {
  for (col in columns) {
    Q1 <- quantile(Data[[col]], 0.25)
    Q3 <- quantile(Data[[col]], 0.75)
    IQR <- Q3 - Q1
    Data <- Data %>% filter(Data[[col]] >= (Q1 - 1.5 * IQR) & Data[[col]] <= (Q3 + 1.5 * IQR))
  }
  return(Data)
}

# List of numerical columns to check for outliers
num_columns <- c("R.D.Spend", "Administration", "Marketing.Spend", "Profit")
num_columns

# Remove outliers dataset
cleaned_Data <- remove_outliers(Data, num_columns)
cleaned_Data
View(cleaned_Data)

#boxplots After remove outliers
New_cleaned_Data <- cleaned_Data [,-4]  #remove catogerical variable
All_plot_remove_out <- boxplot(New_cleaned_Data)

#get VIF values for check 
Mod1 <- lm(Profit ~ R.D.Spend + Administration + Marketing.Spend + Data$State , data = Data)
Mod1
vif(Mod1)

Mod2 <- lm(Profit ~ R.D.Spend + Administration + Marketing.Spend + Data$State , data = cleaned_Data)
Mod2
vif(Mod2)

#histogram
hist_R.D.Spend <- hist(New_Data$R.D.Spend,  
                       main = "Histogram of R & D Spend",  
                       xlab = "R & D Spend ($)",
                       col = "skyblue",  
                       border = "black")

hist_Administration <- hist(New_Data$Administration,  
                            main = "Histogram of Administration cost",  
                            xlab = "Administration cost ($)",
                            col = "skyblue",  
                            border = "black")


hist_Marketing.Spend  <- hist(New_Data$Marketing.Spend ,  
                               main = "Histogram of Marketing Spend ",  
                               xlab = "Marketing Spend ($)",
                               col = "skyblue",  
                               border = "black")

hist_Profit <- hist(New_Data$Profit,  
                    main = "Histogram of Profit",  
                    xlab = "Profit($)",
                    col = "skyblue",  
                    border = "black")

#check assumption 
#Linearity
# Create scatter plot for independent variable 
scatter_plot_R.D.Spend <- ggplot(Data, aes(x=R.D.Spend, y= Profit)) + geom_point() + 
  geom_smooth(method="lm", se=FALSE, color="blue") + 
  labs(title="Scatter Plot of R & D Spend vs. Profit")

scatter_plot_Administration <- ggplot(Data, aes(x=Administration, y= Profit)) + geom_point() + 
  geom_smooth(method="lm", se=FALSE, color="blue") + 
  labs(title="Scatter Plot of Administration cost vs. Profit")

scatter_plot_Marketing.Spend <- ggplot(Data, aes(x=Marketing.Spend, y= Profit)) + geom_point() + 
  geom_smooth(method="lm", se=FALSE, color="blue") + 
  labs(title="Scatter Plot of Marketing Spend vs. Profit")

#multicollinearity
original_correlation <- cor(Data)  
original_correlation

# Extract standardized residuals
standardized_residuals <- rstandard(Mod1)
standardized_residuals

#(identify outliers in a regression model is known as a standardized residual. In practice, we often consider any standardized residual with an absolute value greater than 3 to be an outlier.)

# Extract predicted values(Fitted values)
predicted_values <- predict(Mod1)
predicted_values
# Plot standardized residuals against predicted values
plot(predicted_values, standardized_residuals, xlab = "Predicted Values", ylab = "Standardized Residuals", main = "Plot of Predicted Values vs. Standardized Residuals", pch = 16, col = "blue") 
abline(h = 0, col = "red")  # Add horizontal line at y = 0

#Check the normality
Mod1_residual <- Mod1$residuals
Mod1_residual
qqnorm((Mod1_residual))
qqline((Mod1_residual))
hist(Mod1_residual)
shapiro_test <- shapiro.test(Mod1_residual)


#create the full model and get summary and Anova table
full_Mod <- lm(Profit ~ R.D.Spend + Administration + Marketing.Spend + Data$State , data = Data)
full_Mod
summary(full_Mod)
Anova_table_mod1 <- Anova(full_Mod)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       <- Anova(Mod_1)

#create the reduced model1  
reduced_model1  <- lm(Profit ~ R.D.Spend + Administration + Marketing.Spend , data = Data)
reduced_model1

#check anova test to full model and reduced model1
anova(full_Mod,reduced_model1)

#create the reduced model1 and get summary and Anova table 
reduced_model1  <- lm(Profit ~ R.D.Spend + Administration + Marketing.Spend , data = Data)
reduced_model1
summary(reduced_model1)
Anova_table_mod2 <- Anova(reduced_model1)

#create the reduced model2  
reduced_model2  <- lm(Profit ~ R.D.Spend +  Marketing.Spend , data = Data)
reduced_model2

#check anova test to full model and reduced model1
anova(reduced_model1,reduced_model2)

#create the reduced model1 and get summary and Anova table 
reduced_model2  <- lm(Profit ~ R.D.Spend +  Marketing.Spend , data = Data)
reduced_model2
summary(reduced_model2)
Anova_table_mod2 <- Anova(reduced_model2)
