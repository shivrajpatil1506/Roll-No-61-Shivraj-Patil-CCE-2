# 1. IMPORT DATASET
data <- read.csv("bank-additional-full.csv",
                 sep = ";",
                 stringsAsFactors = FALSE)

# 2. BASIC DATA EXPLORATION
head(data)
dim(data)
names(data)
str(data)
summary(data)
# Check missing values
colSums(is.na(data))

# TASK 1: CUSTOMER SUBSCRIPTION RATE
# One-Sample Proportion Test
subscribed <- sum(data$y == "yes")
total <- nrow(data)
subscription_rate <- (subscribed / total) * 100
subscribed
total
subscription_rate
prop.test(
  subscribed,
  total,
  p = 0.10,
  alternative = "two.sided",
  correct = FALSE)

# TASK 2: DIFFERENCE IN CUSTOMER AGE
# Independent Two-Sample t-test
# Average age of subscribed customers
mean(data$age[data$y == "yes"])
# Average age of non-subscribed customers
mean(data$age[data$y == "no"])
# Perform t-test
t.test(age ~ y, data = data)

# TASK 3: OCCUPATION AND SUBSCRIPTION
# Chi-Square Test
occupation_table <- table(data$job, data$y)
occupation_table
chi_result <- chisq.test(occupation_table)
chi_result
# Check expected frequencies
chi_result$expected 

# TASK 4: AGE AND CAMPAIGN CONTACTS
# Spearman Correlation
plot(data$age, data$campaign,
     main = "Age vs Campaign Contacts",
     xlab = "Customer Age",
     ylab = "Number of Campaign Contacts",
     pch = 16) 

cor.test(data$age, data$campaign,
         method = "spearman",
         exact = FALSE)

# TASK 5: CALL DURATION ACROSS OCCUPATIONS
# One-Way ANOVA
# Average duration by occupation
aggregate(duration ~ job, data = data, mean)
# Boxplot
boxplot(duration ~ job, data = data,
        main = "Call Duration Across Occupation Groups",
        xlab = "Occupation",
        ylab = "Call Duration (Seconds)",
        las = 2)
# Perform One-Way ANOVA
anova_result <- aov(duration ~ job, data = data)
summary(anova_result) 

# TASK 6: INTERACTION EFFECTS
# Two-Way ANOVA
interaction_result <- aov(
  duration ~ contact * poutcome,
  data = data
)
summary(interaction_result)