# Project 5: Student Performance Visualization
# Analyze student marks distribution by subject, gender, and school
# Dataset path: C:/Users/NS LAB/Desktop/StudentsPerformance.csv

# Load necessary libraries
library(ggplot2)
library(dplyr)
library(tidyr)

# Load dataset from the specified path
data_path <- "C://Users//premv//OneDrive//Desktop//StudentsPerformance.csv"
students <- read.csv(data_path)

# Preview data structure
head(students)

# Add a new column calculating overall average score across math, reading, and writing
students <- students %>%
  mutate(average_score = (math.score + reading.score + writing.score) / 3)

# Convert categorical variables to factors for plotting
students$race.ethnicity <- as.factor(students$race.ethnicity)  # used as 'school' groups in analysis
students$gender <- as.factor(students$gender)

# Reshape data to long format for subject-wise box plots and grouped bars
subjects <- c("math.score", "reading.score", "writing.score")
students_long <- students %>%
  pivot_longer(cols = all_of(subjects), names_to = "Subject", values_to = "Score")

# 1. Box plots for subject-wise performance (math, reading, writing)
ggplot(students_long, aes(x = Subject, y = Score)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(title = "Subject-wise Performance Distribution (Box Plots)",
       x = "Subject",
       y = "Scores") +
  theme_minimal()

# 2. Grouped bar plots for school-wise (race/ethnicity) average marks comparison by subject
avg_by_school_subject <- students_long %>%
  group_by(race.ethnicity, Subject) %>%
  summarise(Average_Score = mean(Score, na.rm = TRUE), .groups = "drop")

ggplot(avg_by_school_subject, aes(x = race.ethnicity, y = Average_Score, fill = Subject)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "School-wise Average Marks by Subject",
       x = "School (Race/Ethnicity)",
       y = "Average Score") +
  theme_minimal()

# 3. Grouped bar plots for gender-wise average marks comparison by subject
avg_by_gender_subject <- students_long %>%
  group_by(gender, Subject) %>%
  summarise(Average_Score = mean(Score, na.rm = TRUE), .groups = "drop")

ggplot(avg_by_gender_subject, aes(x = gender, y = Average_Score, fill = Subject)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Gender-wise Average Marks by Subject",
       x = "Gender",
       y = "Average Score") +
  theme_minimal()

# 4. Histogram for overall performance (average of all subjects)
ggplot(students, aes(x = average_score)) +
  geom_histogram(binwidth = 5, fill = "coral", color = "black", alpha = 0.7) +
  labs(title = "Histogram of Overall Student Performance",
       x = "Average Score",
       y = "Count of Students") +
  theme_minimal()
