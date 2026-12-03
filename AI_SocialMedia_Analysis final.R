
# 1. Read the dataset from the same folder as the R script

data <- read.csv(
  "AI_SocialMedia_Student_Dataset.csv",
  sep = ",",
  header = TRUE,
  stringsAsFactors = FALSE
)


# 2. Check dataset dimensions and original column names

cat("Dataset dimensions:\n")
print(dim(data))

cat("\nOriginal column names:\n")
print(names(data))


# 3. Rename the columns (shorter names are easier to work with)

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


# 4. Display the first five rows of selected columns

cat("\nFirst five rows of selected columns:\n")

selected_data <- data[
  ,
  c(
    "Age",
    "Gender",
    "Education",
    "Social_Media_Hours",
    "AI_Tool_Hours",
    "Mental_Health"
  )
]

print(head(selected_data, 5))


# 5. Check the structure of the dataset

cat("\nDataset structure:\n")
str(data)


# 6. Check missing values

cat("\nMissing values in each column:\n")
print(colSums(is.na(data)))

cat("\nTotal missing values:\n")
print(sum(is.na(data)))


# 7. Remove rows with missing values, if any

data_clean <- na.omit(data)

cat("\nRows after removing missing values:\n")
print(nrow(data_clean))


# 8. Check duplicate rows

cat("\nNumber of duplicate rows:\n")
print(sum(duplicated(data_clean)))


# 9. Remove duplicate rows, if any

data_clean <- data_clean[!duplicated(data_clean), ]

cat("\nRows after removing duplicates:\n")
print(nrow(data_clean))


# 10. Convert categorical variables to factors (with a sensible order)

data_clean$Gender <- factor(
  data_clean$Gender,
  levels = c("Male", "Female", "Non-binary")
)

data_clean$Education <- factor(
  data_clean$Education,
  levels = c("High School", "College", "University")
)


# 11. Calculate descriptive statistics

cat("\nSummary of the dataset:\n")
print(summary(data_clean[, -1]))   # -1 leaves out Student_ID

numeric_data <- data_clean[
  ,
  c(
    "Age",
    "Social_Media_Hours",
    "AI_Tool_Hours",
    "Sleep_Hours",
    "Physical_Activity",
    "Mental_Health",
    "Physical_Health"
  )
]

cat("\nMean:\n")
print(round(sapply(numeric_data, mean, na.rm = TRUE), 2))

cat("\nMedian:\n")
print(round(sapply(numeric_data, median, na.rm = TRUE), 2))

cat("\nStandard deviation:\n")
print(round(sapply(numeric_data, sd, na.rm = TRUE), 2))

cat("\nMinimum:\n")
print(sapply(numeric_data, min, na.rm = TRUE))

cat("\nMaximum:\n")
print(sapply(numeric_data, max, na.rm = TRUE))


# 12. Frequency tables for categorical variables

cat("\nStudents by gender:\n")
gender_counts <- table(data_clean$Gender)
print(gender_counts)
print(round(prop.table(gender_counts) * 100, 1))   # percentages

cat("\nStudents by education level:\n")
education_counts <- table(data_clean$Education)
print(education_counts)
print(round(prop.table(education_counts) * 100, 1))

cat("\nGender by education level (cross table):\n")
print(table(data_clean$Gender, data_clean$Education))


# 13. Group means: average usage and health scores by group

cat("\nAverage values by education level:\n")
means_by_education <- aggregate(
  cbind(Social_Media_Hours, AI_Tool_Hours, Mental_Health, Physical_Health)
  ~ Education,
  data = data_clean,
  FUN = mean
)
means_by_education[, -1] <- round(means_by_education[, -1], 2)
print(means_by_education)

cat("\nAverage values by gender:\n")
means_by_gender <- aggregate(
  cbind(Social_Media_Hours, AI_Tool_Hours, Mental_Health, Physical_Health)
  ~ Gender,
  data = data_clean,
  FUN = mean
)
means_by_gender[, -1] <- round(means_by_gender[, -1], 2)
print(means_by_gender)


# 14. Calculate correlation between numerical variables

cat("\nCorrelation matrix:\n")

correlation_matrix <- cor(
  numeric_data,
  use = "complete.obs"
)

print(round(correlation_matrix, 2))


# 15. Statistical tests

# 15a. Is social media use correlated with mental health?
cat("\nCorrelation test: Social Media Hours vs Mental Health\n")
print(cor.test(data_clean$Social_Media_Hours, data_clean$Mental_Health))

# 15b. Does mental health differ by education level? (one-way ANOVA)
cat("\nANOVA: Mental Health by Education Level\n")
anova_model <- aov(Mental_Health ~ Education, data = data_clean)
print(summary(anova_model))

# 15c. Is gender related to education level? (chi-square test)
cat("\nChi-square test: Gender vs Education Level\n")
print(chisq.test(table(data_clean$Gender, data_clean$Education)))

# 15d. Multiple linear regression: what predicts mental health?
cat("\nLinear regression: predictors of Mental Health\n")
regression_model <- lm(
  Mental_Health ~ Social_Media_Hours + AI_Tool_Hours +
    Sleep_Hours + Physical_Activity,
  data = data_clean
)
print(summary(regression_model))


# =====================================================================
# VISUAL PRESENTATION
# Each chart appears in the Plots pane. Use the arrows in RStudio to
# move between them, or "Export" to save any chart as an image.
# =====================================================================


# 16. Bar chart: students by education level

barplot(
  education_counts,
  main = "Students by Education Level",
  xlab = "Education Level",
  ylab = "Number of Students",
  col = c("skyblue", "lightgreen", "orange"),
  ylim = c(0, max(education_counts) * 1.15)
)


# 17. Pie chart: gender distribution

gender_pct <- round(prop.table(gender_counts) * 100, 1)

pie(
  gender_counts,
  labels = paste0(names(gender_counts), " (", gender_pct, "%)"),
  main = "Gender Distribution of Students",
  col = c("skyblue", "pink", "plum")
)


# 18. Histograms: distribution of daily usage hours

par(mfrow = c(1, 2))   # two charts side by side

hist(
  data_clean$Social_Media_Hours,
  main = "Daily Social Media Hours",
  xlab = "Hours per Day",
  ylab = "Number of Students",
  col = "skyblue",
  border = "white",
  breaks = 30
)

hist(
  data_clean$AI_Tool_Hours,
  main = "Daily AI Tool Usage Hours",
  xlab = "Hours per Day",
  ylab = "Number of Students",
  col = "lightgreen",
  border = "white",
  breaks = 30
)

par(mfrow = c(1, 1))   # reset to one chart per page


# 19. Histogram: mental health score with normal curve

hist(
  data_clean$Mental_Health,
  main = "Distribution of Mental Health Scores",
  xlab = "Mental Health Score",
  col = "lightyellow",
  border = "grey60",
  breaks = 30,
  freq = FALSE
)

curve(
  dnorm(x,
        mean = mean(data_clean$Mental_Health),
        sd = sd(data_clean$Mental_Health)),
  add = TRUE,
  col = "red",
  lwd = 2
)


# 20. Boxplots: usage hours by education level

par(mfrow = c(1, 2))

boxplot(
  Social_Media_Hours ~ Education,
  data = data_clean,
  main = "Social Media Hours\nby Education Level",
  xlab = "Education Level",
  ylab = "Hours per Day",
  col = c("skyblue", "lightgreen", "orange")
)

boxplot(
  AI_Tool_Hours ~ Education,
  data = data_clean,
  main = "AI Tool Hours\nby Education Level",
  xlab = "Education Level",
  ylab = "Hours per Day",
  col = c("skyblue", "lightgreen", "orange")
)

par(mfrow = c(1, 1))


# 21. Boxplot: mental health score by gender

boxplot(
  Mental_Health ~ Gender,
  data = data_clean,
  main = "Mental Health Score by Gender",
  xlab = "Gender",
  ylab = "Mental Health Score",
  col = c("skyblue", "pink", "plum")
)


# 22. Scatter plot: social media hours vs mental health (with trend line)

# A random sample of 2,000 points keeps the chart readable
set.seed(123)
sample_rows <- sample(nrow(data_clean), 2000)
plot_sample <- data_clean[sample_rows, ]

plot(
  plot_sample$Social_Media_Hours,
  plot_sample$Mental_Health,
  main = "Social Media Hours vs Mental Health Score",
  xlab = "Daily Social Media Hours",
  ylab = "Mental Health Score",
  pch = 16,
  col = rgb(0.2, 0.4, 0.8, 0.3)
)

abline(
  lm(Mental_Health ~ Social_Media_Hours, data = data_clean),
  col = "red",
  lwd = 2
)


# 23. Scatter plot: physical activity vs physical health

plot(
  plot_sample$Physical_Activity,
  plot_sample$Physical_Health,
  main = "Physical Activity vs Physical Health Score",
  xlab = "Daily Physical Activity Hours",
  ylab = "Physical Health Score",
  pch = 16,
  col = rgb(0.2, 0.6, 0.3, 0.3)
)

abline(
  lm(Physical_Health ~ Physical_Activity, data = data_clean),
  col = "red",
  lwd = 2
)


# 24. Grouped bar chart: average mental and physical health by education

health_by_edu <- aggregate(
  cbind(Mental_Health, Physical_Health) ~ Education,
  data = data_clean,
  FUN = mean
)

health_matrix <- t(as.matrix(health_by_edu[, -1]))
colnames(health_matrix) <- as.character(health_by_edu$Education)

barplot(
  health_matrix,
  beside = TRUE,
  main = "Average Health Scores by Education Level",
  xlab = "Education Level",
  ylab = "Average Score",
  col = c("skyblue", "lightgreen"),
  ylim = c(0, 110),
  legend.text = c("Mental Health", "Physical Health"),
  args.legend = list(x = "topright", bty = "n")
)


# 25. Correlation heatmap

n_vars <- ncol(correlation_matrix)
heat_colours <- colorRampPalette(c("firebrick", "white", "steelblue"))(21)

par(mar = c(9, 9, 3, 2))   # extra margin space for long labels

image(
  1:n_vars, 1:n_vars,
  correlation_matrix[, n_vars:1],
  col = heat_colours,
  zlim = c(-1, 1),
  axes = FALSE,
  xlab = "",
  ylab = "",
  main = "Correlation Heatmap"
)

axis(1, at = 1:n_vars, labels = colnames(correlation_matrix),
     las = 2, cex.axis = 0.8)
axis(2, at = 1:n_vars, labels = rev(colnames(correlation_matrix)),
     las = 1, cex.axis = 0.8)

# Write the correlation value inside each cell
for (i in 1:n_vars) {
  for (j in 1:n_vars) {
    text(i, j, round(correlation_matrix[i, n_vars - j + 1], 2), cex = 0.8)
  }
}

par(mar = c(5, 4, 4, 2) + 0.1)   # reset margins

result <- cor.test(mental_health,
                   social_media,
                   method = "spearman",
                   exact = FALSE)
# 26.

print(result)

# Output:
# S = 9.5277e+11, p-value < 2.2e-16
# alternative hypothesis: true rho
#   is not equal to 0
# sample estimates:
#        rho
# -0.3956577


# 27. Regression diagnostic plots (checks the model assumptions)

par(mfrow = c(2, 2))
plot(regression_model)
par(mfrow = c(1, 1))

cat("\nAnalysis complete.\n")
