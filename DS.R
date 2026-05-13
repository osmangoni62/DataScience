install.packages("dplyr")   
install.packages("naniar")  

project <-read.csv("C:\\DataScience\\Depression Student Dataset.csv")
head(project)
project

library(dplyr)
library(naniar)
library(ggplot2)

vis_miss(project)       
gg_miss_var(project)    
is.na(project)          
colSums(is.na(project)) 

remove <- na.omit(project)
remove
colSums(is.na(remove))  
#View(project)
sort(table(project$Gender, useNA = "always"), decreasing = FALSE)
which(project$Gender == "Maleee")
project$Gender[33] <- "Male"
which(project$Gender == "Feemale")
project$Gender[40] <- "Female"

project$Gender[project$Gender == "Female"] <- 0
project$Gender[project$Gender == "Male"] <- 1
View(project$Gender)

project$Gender[project$Gender == 0] <- "Female"
project$Gender[project$Gender == 1] <- "Male"
View(project$Gender)


boxplot(project$Age, main = "Age Distribution")

sort(table(project$Age, useNA = "always"), decreasing = TRUE)
Q1 <- quantile(project$Age, 0.25, na.rm = TRUE)
Q3 <- quantile(project$Age, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR
ageoutliers <- project$Age < lower_bound | project$Age > upper_bound
which(ageoutliers)


age_mean <- mean(project$Age[-c(27,47,116,122)], na.rm = TRUE)
project$Age[is.na(project$Age)] <- age_mean
project$Age[c(27,47,116,122)] <- age_mean
project$Age <- floor(project$Age)
project$Age

boxplot(project$Age, main = "Age Distribution")

Q1 <- quantile(project$Academic.Pressure, 0.25, na.rm = TRUE)
Q3 <- quantile(project$Academic.Pressure, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR
pressureoutliers <- project$Age < lower_bound | project$Academic.Pressure > upper_bound
which(pressureoutliers)
pressureoutliers

project <- project[-c(89,95),]

project$Sleep.Duration[project$Sleep.Duration == ""] <- "More than 8 hours"


colnames(project)[7] <- "Suicidal.Thoughts"
project$Suicidal.Thoughts[23] <- "No"
project$Suicidal.Thoughts[15] <- "Yes"
project$Depression[project$Depression == ""] <- "No"

filtering1 <- project %>% group_by(Age) %>% summarise(FinancialStress = mean(Financial.Stress, na.rm = TRUE))
filtering2 <- project %>% filter(Age > 20, Gender == "Female")
project[5:20,]
subset(project, Dietary.Habits == "Unhealthy")

project_distinct <- project %>% distinct()

project_distinct


minority <- project %>% filter(Gender == "Female")
majority <- project %>% filter(Gender == "Male") %>% sample_n(nrow(minority))
balanced_data <- bind_rows(minority, majority)
balanced_data

set.seed(123)
total_rows <- 502
train_size <- floor(0.7 * total_rows)
test_size <- total_rows - train_size
train_indices <- sample(seq_len(total_rows), size = train_size)
train_data <- project[train_indices, ]
test_data <- project[-train_indices, ]
nrow(train_data)
nrow(test_data)


descriptive_stats <- project %>% group_by(Depression) %>% summarize(
  Count = n(),
  Mean_Age = mean(Age, na.rm = TRUE),
  Median_Age = median(Age, na.rm = TRUE),
  SD_Age = sd(Age, na.rm = TRUE),
  Min_Age = min(Age, na.rm = TRUE),
  Max_Age = max(Age, na.rm = TRUE),
  Mean_Hour = mean(Study.Hours, na.rm = TRUE),
  Median_Hour = median(Study.Hours, na.rm = TRUE),
  SD_Hour = sd(Study.Hours, na.rm = TRUE),
  Min_Hour = min(Study.Hours, na.rm = TRUE),
  Max_Hour = max(Study.Hours, na.rm = TRUE)
)
descriptive_stats

project$Sleep.Duration[project$Sleep.Duration == "Less than 5 hours"] <- 4.5
project$Sleep.Duration[project$Sleep.Duration == "5-6 hours"] <- 5.5
project$Sleep.Duration[project$Sleep.Duration == "7-8 hours"] <- 7.5
project$Sleep.Duration[project$Sleep.Duration == "More than 8 hours"] <- 9.0
project$Sleep.Duration <- as.numeric(project$Sleep.Duration)
sleepduration_summary <- project %>% group_by(Depression) %>% summarize(Count = n(), avgsleep = mean(Sleep.Duration, na.rm = TRUE))

print(sleepduration_summary)


studyhours_summary <- project %>% group_by(Study.Satisfaction) %>% summarize(
  Count = n(),
  Mean = mean(Study.Hours, na.rm = TRUE),
  SD = sd(Study.Hours, na.rm = TRUE),
  Min = min(Study.Hours, na.rm = TRUE),
  Max = max(Study.Hours, na.rm = TRUE),
  IQR = IQR(Study.Hours, na.rm = TRUE)
)
print(studyhours_summary)

ggplot(project, aes(x = factor(Study.Satisfaction), y = Study.Hours)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(title = "Spread of Study Hours by Study Satisfaction",
       x = "Study Satisfaction Level",
       y = "Study Hours") +
  theme_minimal()
