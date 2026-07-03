# 1. Packages ----------------------------------------------------------------

library(dplyr)
library(readr)

student_data <- read.csv("C:/Users/HASYA ADLEEN/Documents/student_data.csv")

# 3. Filter ------------------------------------------------------------------

Student_fail <- student_data[student_data$final_exam_mark < 40, ]
View(Student_fail)

# Filter students with final_exam_mark less than 40 using dplyr.
Student_fail <- student_data %>%
  filter(final_exam_mark < 40)

View(Student_fail)


# 4. Arrange -----------------------------------------------------------------

# Filter final_exam_mark greater than 40 and arrange in increasing order.
# The PDF has an extra % after 40; this is the corrected R syntax.
mydata <- arrange(
  filter(student_data, final_exam_mark > 40),
  final_exam_mark
)

View(mydata)

# Filter final_exam_mark greater than 40 and arrange in descending order.
mydata1 <- student_data %>%
  filter(final_exam_mark > 40) %>%
  arrange(desc(final_exam_mark))

View(mydata1)

# Arrange using final_exam_mark only.
mydata_arranged <- student_data %>%
  arrange(final_exam_mark)

View(mydata_arranged)

# Arrange using descending final_exam_mark only.
mydata_arranged_desc <- student_data %>%
  arrange(desc(final_exam_mark))

View(mydata_arranged_desc)


# 5. Select ------------------------------------------------------------------

# Select specific columns using dplyr.
mydata2 <- student_data %>%
  select(student_id, coursework_mark, final_exam_mark)

View(mydata2)

# Select specific columns using base R.
mydata3 <- student_data[, c("student_id", "coursework_mark", "final_exam_mark")]

View(mydata3)

# Display the structure of mydata2.
glimpse(mydata2)

# Print mydata2.
print(mydata2)


# 6. Mutate ------------------------------------------------------------------

# Create a new variable called Total_Mark.
# This follows the PDF formula but adds clearer brackets.
mydata4 <- student_data %>%
  mutate(Total_Mark = (coursework_mark + final_exam_mark) / 200 * 100)

View(mydata4)


# 7. Descriptive Statistics With Iris Data -----------------------------------

# Import iris data from R's built-in dataset.
data <- iris

# View first rows.
head(data)

# View last rows.
tail(data)

# Describe the structure of the data.
str(data)

# Minimum and maximum values.
min(data$Sepal.Length)
max(data$Sepal.Length)

# Range of values.
range(data$Sepal.Length)

# Extract minimum and maximum from range.
range(data$Sepal.Length)[1]
range(data$Sepal.Length)[2]

# Store range values first, then extract them.
range_val <- range(data$Sepal.Length)
range_val[1]
range_val[2]

# Standard deviation and variance.
sd(data$Sepal.Length)
var(data$Sepal.Length)

# Mean and median.
mean(data$Sepal.Length)
median(data$Sepal.Length)

# Summary statistics.
summary(data)
summary(data$Sepal.Length)


# 8. Quantiles And IQR --------------------------------------------------------

A <- c(170.2, 181.5, 188.9, 163.9, 166.4, 163.7, 160.4, 175.8, 181.5)

# Quantiles.
quantile(A)

# Sort values to inspect quartiles.
sort(A)

# Specific quartiles.quantile(A, 0.25)
quantile(A, 0.75)

# Interquartile range.
IQR(A)


# 9. Other Descriptive Statistics -------------------------------------------

# Count number of rows.
nrow(data)
nrow(data["Sepal.Length"])

# Count number of columns.
ncol(data)

# Count number of NA values.
sum(is.na(data$Sepal.Length))

# Count number of negative values.
sum(data$Sepal.Length < 0)


# 10. Iris Data Plots ---------------------------------------------------------

# Histogram of Sepal Length.
hist(
  iris$Sepal.Length,
  main = "Histogram of Sepal Length",
  xlab = "Sepal Length (cm)",
  ylab = "Frequency",
  col = "lightblue",
  border = "black"
)

# Boxplot of Sepal Length by Species.
boxplot(
  Sepal.Length ~ Species,
  data = iris,
  main = "Sepal Length by Species",
  xlab = "Species",
  ylab = "Sepal Length (cm)",
  col = c("lightgreen", "lightpink", "lightyellow")
)

# Scatter plot of Sepal Length vs Petal Length.
plot(
  iris$Sepal.Length,
  iris$Petal.Length,
  main = "Sepal Length vs Petal Length",
  xlab = "Sepal Length (cm)",
  ylab = "Petal Length (cm)",
  col = as.numeric(iris$Species),
  pch = 19
)

legend(
  "topleft",
  legend = levels(iris$Species),
  col = 1:3,
  pch = 19
)


# 11. Handle Outliers In Players Data ----------------------------------------

# Change this path if players.csv is stored somewhere else.
dfplayers <- read.csv("student_data.csv")

# Identify and handle outliers in Age.
median_age <- median(dfplayers$Age, na.rm = TRUE)

dfplayers$Age[dfplayers$Age < 18 | dfplayers$Age > 38] <- median_age

View(dfplayers)

# Identify and handle outliers in Weight.
median_weight <- median(dfplayers$Weight, na.rm = TRUE)

dfplayers$Weight[dfplayers$Weight < 135 | dfplayers$Weight > 185] <- median_weight

View(dfplayers)


# 12. Identify Outliers Using Boxplot ----------------------------------------

data_outlier <- c(
  30, 24, 26, 28, 29, 28, 27, 26, 32, 34, 13, 15, 14,
  31, 29, 28, 24, 25, 30, 34, 35, 27, 30, 34, 44, 48
)

boxplot(data_outlier, main = "Boxplot")


# 13. Calculate Outlier Limits -----------------------------------------------

# Calculate quantile values at 25% and 75%.
first_q <- quantile(data_outlier, 0.25)
third_q <- quantile(data_outlier, 0.75)

# Calculate the interquartile range.
iqr <- IQR(data_outlier)

# Calculate the lower and upper extremes.
le <- first_q - 1.5 * iqr
ue <- third_q + 1.5 * iqr

# 14. Handle Outliers By Dropping Values -------------------------------------

data_new_drop <- data_outlier

# Keep values between lower extreme and upper extreme.
data_new_drop <- data_new_drop[data_new_drop >= le]
data_new_drop <- data_new_drop[data_new_drop <= ue]

# 15. Handle Outliers By Replacing With Mean ---------------------------------

data_new_mean <- data_outlier

# For the purpose of the example, round the mean value.
avg <- round(mean(data_new_mean))

data_new_mean[data_new_mean < le] <- avg
data_new_mean[data_new_mean > ue] <- avg

# 16. Handle Outliers By Replacing With Limits -------------------------------

data_new_limits <- data_outlier

data_new_limits[data_new_limits < le] <- le
data_new_limits[data_new_limits > ue] <- ue

# Visualize the treated data.
boxplot(data_new_limits, main = "Boxplot")

