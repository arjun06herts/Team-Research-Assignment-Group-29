#1.Reading the dataset

data <- read.csv(
  "AI_SocialMedia_Student_Dataset.csv",
  sep = ",",
  header = TRUE,
  stringsAsFactors = FALSE
)

#2.Check dataset dimensions and original column names
cat("Dataset dimensions:\n")
print(dim(data))

cat("\nOriginal column names:\n")
print(names(data))

#3. Renaming the columns
names(data) <- c(
  "Student_ID",
  "Age",
  "Gender",
  "Education",
  "Social_Media_Hours",
  "AI_Tool_Hours",
  "Sleep_Hours",
  "Physical_Activity",
  "Mental_Health",
  "Physical_Health"
)

#4. Checking the structure of the dataset
cat("\nDataset structure:\n")
str(data)

#5. Checking and validating the missing values
cat("\nMissing values in each column:\n")
print(colSums(is.na(data)))

cat("\nTotal missing values:\n")
print(sum(is.na(data)))

data_clean <- na.omit(data)
cat("\nRows after removing missing values:\n")
print(nrow(data_clean))

#6. Checking and validating duplicate rows
cat("\nNumber of duplicate rows:\n")
print(sum(duplicated(data_clean)))

data_clean <- data_clean[!duplicated(data_clean), ]
cat("\nRows after removing duplicates:\n")
print(nrow(data_clean))

#7. Coverting categorical variables to factors
data_clean$Gender <- factor(
  data_clean$Gender,
  levels = c("Male", "Female", "Non-binary")
)

data_clean$Education <- factor(
  data_clean$Education,
  levels = c("High School", "College", "University")
)


# 8. Normality validation, Skewness and Shapiro-Wilk test

skew_mh <- mean(((data_clean$Mental_Health - mean(data_clean$Mental_Health)) /
                   sd(data_clean$Mental_Health))^3)
cat("\nSkewness of Mental_Health:", round(skew_mh, 2), "\n")

skew_sm <- mean(((data_clean$Social_Media_Hours - mean(data_clean$Social_Media_Hours)) /
                   sd(data_clean$Social_Media_Hours))^3)
cat("Skewness of Social_Media_Hours:", round(skew_sm, 2), "\n")

set.seed(123)
cat("\nShapiro-Wilk normality test for Mental_Health (sample n = 5000):\n")
print(shapiro.test(sample(data_clean$Mental_Health, 5000)))

cat("\nShapiro-Wilk normality test for Social_Media_Hours (sample n = 5000):\n")
print(shapiro.test(sample(data_clean$Social_Media_Hours, 5000)))

# 9. Statistical test: Spearman's rank correlation (for non-normal data)

cat("\nSpearman correlation test: Social Media Hours vs Mental Health\n")
result <- cor.test(
  data_clean$Mental_Health,
  data_clean$Social_Media_Hours,
  method = "spearman",
  exact = FALSE
)
print(result)

cat("\nLinear trendline coefficients (descriptive):\n")
trend_model <- lm(Mental_Health ~ Social_Media_Hours, data = data_clean)
print(round(coef(trend_model), 2))


