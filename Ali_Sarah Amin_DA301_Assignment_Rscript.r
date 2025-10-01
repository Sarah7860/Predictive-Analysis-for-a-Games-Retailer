## LSE Data Analytics Online Career Accelerator 
# DA301:  Advanced Analytics for Organisational Impact

###############################################################################

# Assignment 5 scenario
## Turtle Games’s sales department has historically preferred to use R when performing 
## sales analyses due to existing workflow systems. As you’re able to perform data analysis 
## in R, you will perform exploratory data analysis and present your findings by utilising 
## basic statistics and plots. You'll explore and prepare the data set to analyse sales per 
## product. The sales department is hoping to use the findings of this exploratory analysis 
## to inform changes and improvements in the team. (Note that you will use basic summary 
## statistics in Module 5 and will continue to go into more detail with descriptive 
## statistics in Module 6.)

################################################################################

## Assignment 5 objective
## Load and wrangle the data. Use summary statistics and groupings if required to sense-check
## and gain insights into the data. Make sure to use different visualisations such as scatterplots, 
## histograms, and boxplots to learn more about the data set. Explore the data and comment on the 
## insights gained from your exploratory data analysis. For example, outliers, missing values, 
## and distribution of data. Also make sure to comment on initial patterns and distributions or 
## behaviour that may be of interest to the business.

################################################################################

# Module 5 assignment: Load, clean and wrangle data using R

## It is strongly advised that you use the cleaned version of the data set that you created and 
##  saved in the Python section of the course. Should you choose to redo the data cleaning in R, 
##  make sure to apply the same transformations as you will have to potentially compare the results.
##  (Note: Manual steps included dropping and renaming the columns as per the instructions in module 1.
##  Drop ‘language’ and ‘platform’ and rename ‘remuneration’ and ‘spending_score’) 

## 1. Open your RStudio and start setting up your R environment. 
## 2. Open a new R script and import the turtle_review.csv data file, which you can download from 
##      Assignment: Predicting future outcomes. (Note: You can use the clean version of the data 
##      you saved as csv in module 1, or, can manually drop and rename the columns as per the instructions 
##      in module 1. Drop ‘language’ and ‘platform’ and rename ‘remuneration’ and ‘spending_score’) 
## 3. Import all the required libraries for the analysis and view the data. 
## 4. Load and explore the data.
##    - View the head the data.
##    - Create a summary of the new data frame.
## 5. Perform exploratory data analysis by creating tables and visualisations to better understand 
##      groupings and different perspectives into customer behaviour and specifically how loyalty 
##      points are accumulated. Example questions could include:
##    - Can you comment on distributions, patterns or outliers based on the visual exploration of the data?
##    - Are there any insights based on the basic observations that may require further investigation?
##    - Are there any groupings that may be useful in gaining deeper insights into customer behaviour?
##    - Are there any specific patterns that you want to investigate
## 6. Create
##    - Create scatterplots, histograms, and boxplots to visually explore the loyalty_points data.
##    - Select appropriate visualisations to communicate relevant findings and insights to the business.
## 7. Note your observations and recommendations to the technical and business users.

###############################################################################

# 1. Prepare your workstation

# import libraries
library(tidyverse)
library(dplyr)
library(ggplot2)

# import dataset
turtle <- read.csv(file.choose(), header=TRUE)

# view the data
head(turtle)
str(turtle)
summary(turtle)
dim(turtle)
glimpse(turtle)

###############################################################

# 2. Data cleaning

# check for missing values
sum(is.na(turtle))

# check for duplicates
sum(duplicated(turtle))

#--------------------------------------------------------------
# 2a. Data manipulation

turtle_1 <- turtle

# convert categorical variables to factor for analysis
turtle_1 <- turtle %>%
  mutate(
    gender = factor(gender),
    education = factor(education),
  )

# check all the unique values of a variable
levels(turtle_1$education)

# create categories for age for grouping in analysis
turtle_1 <- turtle_1 %>%
  mutate(age_group = case_when(
    age >= 17 & age <= 24 ~ "Teen/Young Adult",
    age >= 25 & age <= 34 ~ "Young Adult",
    age >= 35 & age <= 44 ~ "Adult",
    age >= 45 & age <= 54 ~ "Middle Aged",
    age >= 55 ~ "Senior"
  ))
turtle_1$age_group <- as.factor(turtle_1$age_group)

# create categories for income for grouping in analysis
turtle_1 <- turtle_1 %>%
  mutate(income_group = case_when(
    remuneration <= 25 ~ "Low",
    remuneration <=50 ~ "Middle",
    remuneration <=75 ~ "High",
    remuneration <=113 ~ "Wealthy",
  ))
turtle_1$income_group <- as.factor(turtle_1$income_group)

###############################################################
# 3. Data exploration

# sense check the distributions of the variables to check whether they are normal
# age
qplot(age, data=turtle_1)  # use quick plot to see distribution

# gender
qplot(gender, data=turtle_1)

# remuneration
# Smoothed density plot.
ggplot(turtle_1, aes(x = remuneration)) + 
  geom_density(color = "red", fill = "pink", alpha = 0.5)

# spending score
qplot(spending_score, data=turtle_1)

# loyalty points
qplot(loyalty_points, data=turtle_1)

# education
qplot(education, data=turtle_1)

# product
qplot(product, data=turtle_1)

# check how many unique values are in product
length(unique(turtle_1$product))

#----------------Do Normality tests to double check----------------------------#
shapiro.test(turtle_1$age) # not normally distributed
shapiro.test(turtle_1$remuneration) # not normally distributed
shapiro.test(turtle_1$loyalty_points) # not normally distributed
shapiro.test(turtle_1$spending_score) # not normally distributed
#-----------------------------------------------------------------
# Box plots to see spreads

# box plot of age, remuneration, spending_score, loyalty points
ggplot(turtle_1, aes(y = age)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "Distribution of Age",
       y = "Age (years)")

ggplot(turtle_1, aes(y = remuneration)) +
  geom_boxplot(fill = "lightgreen", color = "black") +
  labs(title = "Distribution of Remuneration",
       y = "Remuneration")

ggplot(turtle_1, aes(y = spending_score)) +
  geom_boxplot(fill = "lightpink", color = "black") +
  labs(title = "Distribution of Spending Score",
       y = "Spending Score")

ggplot(turtle_1, aes(y = loyalty_points)) +
  geom_boxplot(fill = "lightcoral", color = "black") +
  labs(title = "Distribution of Loyalty Points",
       y = "Loyalty Points")

## there are outliers in loyalty_points

# check how many points are above 3220 (outlier threshold)
sum(turtle_1$loyalty_points > 3220)

# box plots to see relationsips between loyalty_points and categorical values
# gender & loyalty points
ggplot(turtle_1, aes(x = gender, y = loyalty_points)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "Loyalty Points by Gender",
       x = "Gender",
       y = "Loyalty Points")

# education & loyalty points
ggplot(turtle_1, aes(x = education, y = loyalty_points)) +
  geom_boxplot(fill = "lightgreen", color = "black") +
  labs(title = "Loyalty Points by Education Level",
       x = "Education Level",
       y = "Loyalty Points")

#-----------------------------------------------------------------------------
# scatter plots to see relationships between variables and answer questions
#----------------Loyalty points----------------------#
## what relationship does age have with loyalty points?
ggplot(turtle_1, aes(x = age, y = loyalty_points)) + 
  geom_point(color = "steelblue", alpha = 0.7) + 
  geom_smooth(method = lm, color = "red", se = TRUE) +
  labs(
    title = "Relationship Between Age and Loyalty Points",
    subtitle = "A linear model shows how loyalty points change with age",
    x = "Age (years)",
    y = "Loyalty Points"
  ) +
  theme_minimal()

# check the same using age groups
ggplot(turtle_1, aes(x = age_group, y = loyalty_points)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "loyalty points by age group",
       x = "age_group",
       y = "loyalty points")

## what relationship does remuneration have with loyalty points?
ggplot(turtle_1, aes(x = remuneration, y = loyalty_points)) + 
  geom_point(color = "steelblue", alpha = 0.7) + 
  geom_smooth(method = lm, color = "red", se = TRUE) +
  labs(
    title = "Relationship Between Remuneration and Loyalty Points",
    subtitle = "A linear model shows how loyalty points change with remuneration",
    x = "Remuneration (£, 000s, annual)",
    y = "Loyalty Points"
  ) +
  theme_minimal()

## remuneration and loyalty_points without outliers
ggplot(turtle_1[turtle_1$loyalty_points < 3200, ], 
       aes(x = remuneration, y = loyalty_points)) + 
  geom_point(color = "steelblue", alpha = 0.7) + 
  geom_smooth(method = lm, color = "red", se = TRUE) +
  labs(
    title = "Relationship Between Remuneration and Loyalty Points (< 3200)",
    subtitle = "A linear model shows how loyalty points change with remuneration",
    x = "Remuneration (£, 000s, annual)",
    y = "Loyalty Points"
  ) +
  theme_minimal()

## check with income groups
ggplot(turtle_1, aes(x = income_group, y = loyalty_points)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "loyalty points by income group",
       x = "income",
       y = "loyalty points")


## what relationship do spending scores have with loyalty points?
ggplot(turtle_1, aes(x = spending_score, y = loyalty_points)) + 
  geom_point(color = "steelblue", alpha = 0.7) + 
  geom_smooth(method = lm, color = "red", se = TRUE) +
  labs(
    title = "Relationship Between Spending Score and Loyalty Points",
    subtitle = "A linear model shows how loyalty points change with spending score",
    x = "spending score",
    y = "Loyalty Points"
  ) +
  theme_minimal()
#-------------------Spending Score----------------------#
## what relationship does remuneration have with spending score?
ggplot(turtle_1, aes(x = remuneration, y = spending_score)) + 
  geom_point(color = "steelblue", alpha = 0.7) + 
  geom_smooth(method = lm, color = "red", se = TRUE) +
  labs(
    title = "Relationship Between remuneration and spending score",
    subtitle = "A linear model shows how remuneration changes with loyalty points",
    x = "remuneration(000s, £, annual)",
    y = "spending score"
  ) +
  theme_minimal()

# check using income groups
ggplot(turtle_1, aes(x = income_group, y = spending_score)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "spending score by income group",
       x = "income_group",
       y = "spending score")

# do men or women spend more?
ggplot(turtle_1, aes(x = gender, y = spending_score)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "Spending score by Gender",
       x = "Gender",
       y = "spending score")

# do older people spend more?
ggplot(turtle_1, aes(x = age, y = spending_score)) + 
  geom_point(color = "steelblue", alpha = 0.7) + 
  geom_smooth(method = lm, color = "red", se = TRUE) +
  labs(
    title = "Relationship Between age and spending score",
    subtitle = "A linear model shows how spending score changes with age",
    x = "Age",
    y = "spending score"
  ) +
  theme_minimal()

# use age groups to check relationship between age and spending
ggplot(turtle_1, aes(x = age_group, y = spending_score)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "Spending score by age group",
       x = "age_group",
       y = "spending score")

# do educated people spend more?
ggplot(turtle_1, aes(x = education, y = spending_score)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "Spending score by education",
       x = "education level",
       y = "spending score")

#---------------calculate correlations to double check--------------#
# Spearman correlation between two variables - as data not normal
cor(turtle_1$loyalty_points, turtle_1$age, method = "spearman") # weak
cor(turtle_1$loyalty_points, turtle_1$remuneration, method = "spearman") # moderate
cor(turtle_1$loyalty_points, turtle_1$spending_score, method = "spearman") # strong

###############################################################################

#----------------- Summary of findings-------------------------#

# Gender: for both loyalty points and spending score, gender did not appear
# to have any meaningful differences. So it's easy to rule it out as a variable

# Age: it appears that young adults (25-34) generally have higher loyalty points
# and spending scores but the strength of the relationship appears to be weak

# remuneration: appears to have a moderate positive relationship with loyalty points
# up to 60k. Beyond that rich folks tend to have opposite reactions. Some have high
# loyalty points while others have low. This creates a clear group 
# which can be explored further. With spending score, remuneration has
# clear clusters of different behaviour. 

# spending score and loyalty points: a strong and positive correlation up to 60 points
# then there are some customers with high spending score but not many loyalty points
# this should be investigated more.

# education: people with basic education tend to accumulate more loyalty points
# they don't have higher spending scores though. not good enough difference to be considered.

# Key takeaway: we will focus our analysis on remuneration and spending scores
# to see their influence on loyalty points. 

##############################################################################

# Assignment 6 scenario

## In Module 5, you were requested to redo components of the analysis using Turtle Games’s preferred 
## language, R, in order to make it easier for them to implement your analysis internally. As a final 
## task the team asked you to perform a statistical analysis and create a multiple linear regression 
## model using R to predict loyalty points using the available features in a multiple linear model. 
## They did not prescribe which features to use and you can therefore use insights from previous modules 
## as well as your statistical analysis to make recommendations regarding suitability of this model type,
## the specifics of the model you created and alternative solutions. As a final task they also requested 
## your observations and recommendations regarding the current loyalty programme and how this could be 
## improved. 

################################################################################

## Assignment 6 objective
## You need to investigate customer behaviour and the effectiveness of the current loyalty program based 
## on the work completed in modules 1-5 as well as the statistical analysis and modelling efforts of module 6.
##  - Can we predict loyalty points given the existing features using a relatively simple MLR model?
##  - Do you have confidence in the model results (Goodness of fit evaluation)
##  - Where should the business focus their marketing efforts?
##  - How could the loyalty program be improved?
##  - How could the analysis be improved?

################################################################################

## Assignment 6 assignment: Making recommendations to the business.

## 1. Continue with your R script in RStudio from Assignment Activity 5: Cleaning, manipulating, and 
##     visualising the data.
## 2. Load and explore the data, and continue to use the data frame you prepared in Module 5.
## 3. Perform a statistical analysis and comment on the descriptive statistics in the context of the 
##     review of how customers accumulate loyalty points.
##  - Comment on distributions and patterns observed in the data.
##  - Determine and justify the features to be used in a multiple linear regression model and potential
##.    concerns and corrective actions.
## 4. Create a Multiple linear regression model using your selected (numeric) features.
##  - Evaluate the goodness of fit and interpret the model summary statistics.
##  - Create a visual demonstration of the model
##  - Comment on the usefulness of the model, potential improvements and alternate suggestions that could 
##     be considered.
##  - Demonstrate how the model could be used to predict given specific scenarios. (You can create your own 
##     scenarios).
## 5. Perform exploratory data analysis by using statistical analysis methods and comment on the descriptive 
##     statistics in the context of the review of how customers accumulate loyalty points.
## 6. Document your observations, interpretations, and suggestions based on each of the models created in 
##     your notebook. (This will serve as input to your summary and final submission at the end of the course.)

################################################################################

# Check whether assumptions for MLS is being met

# ---- 1. The relationship between each IV and DV should be linear

# we looked at the scatter plots of relationships between all varaibles above
# age is the one with a non-linear relationship. We can either transform it or 
# make a model without it. We have a categorical group for age so can use that if we want. 

# -----2. Determine if data is normally distributed
# Measure normality in loyalty points.
# Q-Q plot:
qqnorm(turtle_1$loyalty_points)
# Add a reference line:
qqline(turtle_1$loyalty_points, col='red')

# loyalty points are not normally distributed. We can try a log or a tree-based 
# model

# Shapiro-Wilk test:
shapiro.test((turtle_1$loyalty_points))
# loyalty_points variable is not normally distributed — 
# it’s heavily skewed. This means residuals will also be not normal.

# Check for skewness.
# First import the moments package and library.
library(moments)

# Now we can check for skewness.
skewness(turtle_1$loyalty_points)
# Our output suggests a positive skewness.

#Check for kurtosis.
kurtosis(turtle_1$loyalty_points)
# Our kurtosis value is higher than 3 → this means the distribution is leptokurtic

#----3. check multicolinearity of variables
# Select only numeric predictor columns
predictors <- turtle_1[, c("remuneration", "spending_score", "age")]

# Spearman correlation matrix
cor(predictors, method = "spearman")

#----------------------------------Summary--------------------------------#

# Loyalty_points are not normally distributed, there is skewness therefore we
# will use a log transformation in the MLS. We have also used a tree model which can 
# help us verify our analysis. As for age, we will make a model without it. 

# no multicollinearity so okay to proceed

################################################################################

#-------------------------------MLS MODEL---------------------------------#

# --- Packages
library(ggplot2)
library(broom)

# --- Model: log-transform the target
# Use log1p to handle zeros safely; back-transform later with expm1
m_log <- lm(log1p(loyalty_points) ~ remuneration + spending_score, data = turtle_1)

# --- Summary (coeffs, p-values, R^2)
summary(m_log)

# --- Visual depiction --- #

# Get predicted values
turtle_1$predicted <- predict(m_log)

# Plot predicted vs actual
plot(turtle_1$predicted, log(turtle_1$loyalty_points),
     main = "Predicted vs Actual (Log Loyalty Points)",
     xlab = "Predicted Log Loyalty Points",
     ylab = "Actual Log Loyalty Points",
     pch = 19, col = "steelblue")

# Add perfect-fit line
abline(a = 0, b = 1, col = "red", lwd = 2)

# --- New scenario testing --- #
# 1) New customer scenarios (same columns as in the model, same names)
new_customers <- data.frame(
  remuneration   = c(25, 50, 85),
  spending_score = c(30, 65, 90)
)

# 2) Predict on the log scale, then back-transform to points
pred_log  <- predict(m_log, newdata = new_customers)
pred_pts  <- expm1(pred_log)  # because we used log1p() in the model

# 3) Neat output
cbind(new_customers, predicted_loyalty_points = round(pred_pts))

#---------------------Assessment of the model-------------------------------#

#The model explains about 80% of the variation in loyalty points which is very strong
#for behavioural data, making it a useful tool for predicting loyalty based on 
# remuneration and spending score.

# Both predictors are highly significant (p < 2e-16), indicating they meaningfully 
#influence loyalty points — suggesting marketing teams can use these factors to tailor 
#strategies and forecast programme performance.

# The relatively low residual standard error (0.4551) shows that predictions are
# fairly accurate and consistent across the dataset.

# A decision tree or random forest could capture non-linear relationships and
#interaction effects automatically.

# ---------------------Implications for business----------------------------#
# Our decision tree shows that spending score is the best predictor for loyalty points. 

# To improve customers' spending score, the marketing team can consider targeting certain groups
# Our clustering analysis shows that there are a few key groups:
#--- 1. High income, high score - these are good customers to have and should be valued
#--- 2. High income, low score - they should be lured in with promotions
#--- 3. Low income, high score - offer them discounts
#--- 4. mid income, mid score - offer them deals 
# ---5. Low income, low spenders - can be deprioritised

# Loyalty points also depend on how often the points are recorded. A lot of customers
# may not collect points or tap their cards/QR codes to collect points. Improvements 
# in uptake of points and ensuring that points are recorded can help the quality of data


