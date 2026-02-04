library(tidyverse)
library(mosaic)
library(caret)
library(rpart)
library(randomForest)
library(knitr)
library(ggrepel)
library(dplyr)


# Factors Associated with Student Performance Using UCI Student Performance Dataset

## Objective
#The objective of this project is to analyze the factors influencing students' academic performance, focusing specifically on the final grade (G3).  
#The dataset used is available for download from the UCI Machine Learning Repository at the following link: [Student Performance Data](https://archive.ics.uci.edu/dataset/320/student+performance). It includes variables related to school and demographic details, family background, social and study environment, behavioral and health factors, and academic performance metrics.  
#Through exploratory data analysis and machine learning models, we aim to identify key variables that impact final grade (G3).

## Data
#The data contains information on student performance in math and portugese, as well as various demographic factors. The data is split into two datasets, one for math (395 records) and one for portugese (649 records). Each dataset contains the following 33 variables, including the target variable, G3:

#1. school (qualitative)- student's school (binary: 'GP' - Gabriel Pereira or 'MS' - Mousinho da Silveira)
#2. sex (qualitative)- student's sex (binary: 'F' - female or 'M' - male)
#3. age (quantitative)- student's age (numeric: from 15 to 22)
#4. address (qualitative)- student's home address type (binary: 'U' - urban or 'R' - rural)
#5. famsize (qualitative)- family size (binary: 'LE3' - less or equal to 3 or 'GT3' - greater than 3)
#6. Pstatus (qualitative)- parent's cohabitation status (binary: 'T' - living together or 'A' - apart)
#7. Medu (qualitative/ordinal)- mother's education (numeric: 0 - none,  1 - primary education (4th grade), 2-5th to 9th grade, 3-secondary education or 4-higher education)
#8. Fedu (qualitative/ordinal)- father's education (numeric: 0 - none,  1 - primary education (4th grade), 2-5th to 9th grade, 3-secondary education or 4-higher education)
#9. Mjob (qualitative)- mother's job (nominal: 'teacher', 'health' care related, civil 'services' (e.g. administrative or police), 'at_home' or 'other')
#10. Fjob (qualitative)- father's job (nominal: 'teacher', 'health' care related, civil 'services' (e.g. administrative or police), 'at_home' or 'other')
#11. reason (qualitative)- reason to choose this school (nominal: close to 'home', school 'reputation', 'course' preference or 'other')
#12. guardian (qualitative)- student's guardian (nominal: 'mother', 'father' or 'other')
#13. traveltime (qualitative/ordinal)- home to school travel time (numeric: 1 - <15 min., 2 - 15 to 30 min., 3 - 30 min. to 1 hour, or 4 - >1 hour)
#14. studytime (qualitative/ordinal)- weekly study time (numeric: 1 - <2 hours, 2 - 2 to 5 hours, 3 - 5 to 10 hours, or 4 - >10 hours)
#15. failures (quantitative)- number of past class failures (numeric: n if 1<=n<3, else 4)
##16. schoolsup (qualitative)- extra educational support (binary: yes or no)
#17. famsup (qualitative)- family educational support (binary: yes or no)
#18. paid (qualitative)- extra paid classes within the course subject (Math or Portuguese) (binary: yes or no)
#19. activities (qualitative)- extra-curricular activities (binary: yes or no)
#20. nursery (qualitative)- attended nursery school (binary: yes or no)
#21. higher (qualitative)- wants to take higher education (binary: yes or no)
#22. internet (qualitative)- Internet access at home (binary: yes or no)
#23. romantic (qualitative)- with a romantic relationship (binary: yes or no)
#24. famrel (qualitative)- quality of family relationships (numeric: from 1 - very bad to 5 - excellent)
#25. freetime (qualitative/ordinal)- free time after school (numeric: from 1 - very low to 5 - very high)
#26. goout (qualitative/ordinal)- going out with friends (numeric: from 1 - very low to 5 - very high)
#27. Dalc (qualitative/ordinal)- workday alcohol consumption (numeric: from 1 - very low to 5 - very high)
#28. Walc (qualitative/ordinal)- weekend alcohol consumption (numeric: from 1 - very low to 5 - very high)
##29. health (qualitative/ordinal)- current health status (numeric: from 1 - very bad to 5 - very good)
#30. absences (quantitative)- number of school absences (numeric: from 0 to 93)
##31. **G1** (quantitative)- first period grade (numeric: from 0 to 20)
#31. **G2** (quantitative)- second period grade (numeric: from 0 to 20)
#32. **G3** (quantitative)- final grade (numeric: from 0 to 20, output target)

#The variables were grouped into five main categories:
#  1. **School and Demographic Factors**: school, sex, age, Pstatus, reason, address 
#  2. **Family Background**: Medu, Fedu, guardian, fjob, mjob, famrel, traveltime, nursery, famsize
#  3. **Social and Study Environment**: studytime, schoolsup, famsup, paid, internet, activities, romantic
#  4. **Behavioral and Health Factors**: absences, health, freetime, goout, Dalc, Walc
#  5. **Academic Performance**: failures, higher, G1, G2, G3



### Data Wrangling

# Load the data, using semi-colon as the delimiter
math_data <- read_csv2("student-mat.csv")
portugese_data <- read_csv2("student-por.csv")
# Combine the two datasets
student_data <- bind_rows(math_data, portugese_data)



# check for missing values
sum(is.na(student_data)) # result is 0, so no missing data

# expected ranges for numeric variables
expected_ranges <- list(
  age = c(15, 22), Medu = c(0, 4), Fedu = c(0, 4), 
  traveltime = c(1, 4), studytime = c(1, 4), failures = c(0, 4), 
  absences = c(0, 93), health = c(1, 5), Walc = c(1, 5), freetime = c(1, 5), 
  goout = c(1, 5), Dalc = c(1, 5), Walc = c(1, 5), 
  G1 = c(0, 20), G2 = c(0, 20), G3 = c(0, 20)
)

# expected unique values for character type variables
expected_categories <- list(
  school = c("GP", "MS"), sex = c("F", "M"), address = c("U", "R"), 
  famsize = c("LE3", "GT3"), Pstatus = c("T", "A"), 
  Mjob = c("teacher", "health", "services", "at_home", "other"),
  Fjob = c("teacher", "health", "services", "at_home", "other"),
  reason = c("home", "reputation", "course", "other"), 
  guardian = c("mother", "father", "other"), 
  schoolsup = c("yes", "no"), famsup = c("yes", "no"), 
  paid = c("yes", "no"), activities = c("yes", "no"), 
  nursery = c("yes", "no"), higher = c("yes", "no"), 
  internet = c("yes", "no"), romantic = c("yes", "no")
)

# Check ranges for numeric variables
range_check <- sapply(names(expected_ranges), function(var) {
  min(student_data[[var]]) >= expected_ranges[[var]][1] && max(student_data[[var]]) <= expected_ranges[[var]][2]
})

# Check unique values for categorical variables 
category_check <- sapply(names(expected_categories), function(var) {
  all(unique(student_data[[var]]) %in% expected_categories[[var]])
})

if (all(range_check)) {
  print("All numeric variables are within expected ranges")
} else {
  print("The following numeric variables have values out of range:")
  print(names(range_check)[!range_check])
}

if (all(category_check)) {
  print("All categorical variables have consistent unique values")
} else {
  print("The following categorical variables have inconsistent unique values:")
  print(names(unique_check)[!unique_check])
}

#- We converted categorical variables to factors.
#- The dataset contains no missing values.
#- The data had no inconsistent entries. For example:
#  - There were no variations in capitalization (e.g., "YES", "Yes", "yes").
#  - Numeric variables were within their expected ranges.
#  - Categorical variables had consistent and appropriate values.


# Convert the categorical variables to factors
factored_data <- student_data %>%
  mutate_if(is.character, as.factor)
factored_data <- factored_data %>%
mutate(
Medu = as.factor(Medu),
Fedu = as.factor(Fedu),
failures = as.factor(failures),
famrel = as.factor(famrel),
freetime = as.factor(freetime),
goout = as.factor(goout),
Dalc = as.factor(Dalc),
Walc = as.factor(Walc),
health = as.factor(health),
studytime = as.factor(studytime),
traveltime = as.factor(traveltime)
)
str(factored_data)
(factored_data)


### Exploratory Data Analysis (EDA)  


#### School and Demographic Factors
#The school-related and demographic factors were examined for their correlation with final grades (G3). Based on our analysis, we found that these variables did not show a significant correlation with academic performance. The visualizations for these variables suggest a lack of strong relationships with G3, so they have been excluded from the report.


# School - Final Grade Analysis
school_grade <- factored_data %>% 
    group_by(school) %>% 
    summarise(
        count = n(),
        mean_grade = mean(G3),
        median_grade = median(G3),
        min_grade = min(G3),
        max_grade = max(G3)
    )
(school_grade)

# Box plot for School - Final Grade Analysis
ggplot(factored_data, aes(x = school, y = G3)) +
    geom_boxplot() +
    labs(title = "Box Plot of Final Grades by School",
         x = "School",
         y = "Final Grade (G3)") +
    theme_minimal()


#We can see that students from the 'GP' (Gabriel Pereira) school have higher mean and median final grades compared to students from the 'MS' (Mousinho da Silveira) school. This could be due to various factors such as school resources, teaching quality, etc.

#However, we can also see that the number of students from the 'GP' school is much higher than the 'MS' school, which could also be a factor in the higher mean and median final grades. That could be due to the fact that the 'GP' school has more students compared to the 'MS' school, which could skew the results.



# Sex - Final Grade
sex_grade <- factored_data %>% 
    group_by(sex) %>% 
    summarise(
      count=n(),
        mean_grade = mean(G3),
        median_grade = median(G3),
        min_grade = min(G3),
        max_grade = max(G3)
    )
(sex_grade)

# Box plot
ggplot(factored_data, aes(x = sex, y = G3)) +
    geom_boxplot() +
    labs(title = "Box Plot of Final Grades by Sex",
         x = "Sex",
         y = "Final Grade (G3)") +
    theme_minimal()


#While we can see that the mean and median final grades for females are higher, the difference is not as significant as the school analysis. This is despite the fact that there are more females than male in the dataset.



# Age - Final Grade Analysis
age_grade <- factored_data %>% 
    group_by(age) %>% 
    summarise(
      count=n(),
        mean_grade = mean(G3),
        median_grade = median(G3),
        min_grade = min(G3),
        max_grade = max(G3)
    )
(age_grade)

# Scatter plot of Age vs Final Grade
ggplot(factored_data, aes(x = age, y = G3)) +
    geom_point() +
    geom_smooth(method = "lm", se = FALSE, color = "blue") +
    labs(title = "Scatter Plot of Age vs Final Grade",
         x = "Age",
         y = "Final Grade (G3)") +
    theme_minimal()


#From the scatter plot, we can see that there is a slight negative correlation between age and final grade, with older students tending to have slightly lower final grades. **However**, it is worth pointing out that this can be a misleading observation, because it is possible that not many older students are present in the dataset.
#The count column basically confirms our suspicion that there are not many older students in the dataset, as the distribution is skewed towards younger students.



# Address - Final Grade Analysis
address_grade <- factored_data %>% 
    group_by(address) %>% 
    summarise(
      count=n(),
        mean_grade = mean(G3),
        median_grade = median(G3),
        min_grade = min(G3),
        max_grade = max(G3)
    )
(address_grade)

# Box plot
ggplot(factored_data, aes(x = address, y = G3)) +
    geom_boxplot() +
    labs(title = "Box Plot of Final Grades by Address",
         x = "Address",
         y = "Final Grade (G3)") +
    theme_minimal()


#We can see that students from urban areas have slightly higher mean and median final grades compared to students from rural areas. This could be due to various factors such as access to resources, etc.
#However, we can see that the distribution of students from urban areas is much higher than the distribution of students from rural areas, which could also be a factor in the higher mean and median final grades.



# Pstatus - Final Grade Analysis
Pstatus_grade <- factored_data %>% 
    group_by(Pstatus) %>% 
    summarise(
      count=n(),
        mean_grade = mean(G3),
        median_grade = median(G3),
        min_grade = min(G3),
        max_grade = max(G3)
    )

(Pstatus_grade)
# Box plot
ggplot(factored_data, aes(x = Pstatus, y = G3)) +
    geom_boxplot() +
    labs(title = "Box Plot of Final Grades by Parent's Cohabitation Status",
         x = "Parent's Cohabitation Status",
         y = "Final Grade (G3)") +
    theme_minimal()


#We can see that in general, parents' cohabitation status does not seem to have a significant impact on student performance.
#We can see that there are more students whose parents are living together compared to those whose parents are living apart. So even though there is no significant difference in student performance based on parents' cohabitation status, it is worth noting that there are more students whose parents are living together. So the results could be skewed.


# Reason - Final Grade Analysis
reason_grade <- factored_data %>% 
    group_by(reason) %>% 
    summarise(
      count=n(),
        mean_grade = mean(G3),
        median_grade = median(G3),
        min_grade = min(G3),
        max_grade = max(G3)
    )
(reason_grade)

# Box plot
ggplot(factored_data, aes(x = reason, y = G3)) +
    geom_boxplot() +
    labs(title = "Box Plot of Final Grades by Reason for Choosing School",
         x = "Reason for Choosing School",
         y = "Final Grade (G3)") +
    theme_minimal()


#We can see that students who chose the school based on reputation has higher grades and students who chose the school based on course preference has lower grades.
#However, we can see that the distribution of students who chose the school based on course preference is much higher than the distribution of students who chose the school based on reputation. This could be a factor in the lower mean and median final grades for students who chose the school based on course preference.

#### Family Background

#Of all the family background factors, parental education level and jobs (Medu, Fedu, Mjob, Fjob) seemed to have a significant correlation with academic performance. Higher parental education levels and certain jobs were associated with better final grades.


#Mother's Eduction VS Final Grade(G3)
medu_grade = factored_data %>%
  group_by(Medu) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(medu_grade)


#Boxplot
ggplot(factored_data, aes(x=Medu, y=G3)) +
  geom_boxplot() +
  labs(title="Mother's Eductaion vs Final Grade", x="Mother's Education level", y="Final Grade (G3)"
  ) 



#For Medu, the count for level 0 (no education) is very low, making it unreliable. For levels 1 to 4 (primary education, 5th to 9th grade, secondary education, higher education), the counts are almost equal, and both mean and median G3 scores show an increasing trend. This indicates that higher maternal education correlates with better academic performance.


#Father's Eduction VS Final Grade(G3)
fedu_grade = factored_data %>%
  group_by(Fedu) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(fedu_grade)


#Boxplot
ggplot(factored_data, aes(x=Fedu, y=G3)) +
  geom_boxplot() +
  labs(title="Father's Eductaion vs Final Grade", x="Father's Education level", y="Final Grade (G3)") 


#For Fedu, the count for level 0 is very low, making it unreliable. For levels 1 to 4, the counts are almost equal, and both mean and median G3 scores show an increasing trend. This indicates that higher paternal education correlates with better academic performance.

#For both Medu and Fedu, the count for level 0 (no education) is very low, making it unreliable. For levels 1 to 4 (primary education, 5th to 9th grade, secondary education, higher education), the distributions are almost equal, and both mean and median G3 scores show an increasing trend. This indicates that higher parental education correlates with better academic performance.

#**Guardian VS Final Grade(G3)**
guardian_grade = factored_data %>%
  group_by(guardian) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
guardian_grade

#boxplot
ggplot(factored_data, aes(x = guardian, y = G3)) +
  geom_boxplot() +
  labs(title = "Guardian vs. Final Grades", 
       x = "Guardian", 
       y = "Final Grade (G3)") 


#For the guardian variable, students with "father" as their guardian have a slightly higher median and mean G3 scores than those with "mother." Students with "other" guardians have noticeably lower mean scores. However the difference in the distribution is quite big. So this might not be a strong predictor of G3.



#**Father's Job VS Final Grade(G3)**
fjob_grade = factored_data %>%
  group_by(Fjob) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(fjob_grade)

ggplot(factored_data, aes(x = Fjob, y = G3)) +
  geom_boxplot() +
  labs(title = "Father's Job vs. Final Grades", 
       x = "Father's Job", 
       y = "Final Grade (G3)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Both mean and median G3 is higher for students whose father works in health or as a teacher, suggesting that it affects performance. 



#**Mother's Job VS Final Grade(G3)**
mjob_grade = factored_data %>%
  group_by(Mjob) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(mjob_grade)

ggplot(factored_data, aes(x = Mjob, y = G3)) +
  geom_boxplot() +
  labs(title = "Mother's Job vs. Final Grades", 
       x = "Mother's Job", 
       y = "Final Grade (G3)") 


#Both mean and median G3 is higher for students whose mother works in health or as a teacher, suggesting that it affects performance.

#As per the plots and statistics, both mean and median G3 is higher for students whose parents work in health or as a teacher, suggesting that parental occupation affects performance.

#**Family Relationships VS Final Grade(G3)**
famrel_grade = factored_data %>%
  group_by(famrel) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
famrel_grade


ggplot(factored_data, aes(x = famrel, y = G3)) +
  geom_boxplot() +
  labs(title = "Quality of Family Relationships vs Final Grade(G3)", 
       x = "Quality of Family Relationships (Famrel)", 
       y = "Final Grade (G3)") 

#The mean and median G3 for students with better/higher levels of famrel seem to perform slightly better. However, we can also see that the number of students with better famrel is much higher, which could also be a factor in the higher mean and median final grades.


#Traveltime VS Final Grade(G3)**
traveltime_grade = factored_data %>%
  group_by(traveltime) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
traveltime_grade

ggplot(factored_data, aes(x = traveltime, y = G3)) +
  geom_boxplot() +
  labs(title = "Traveltime vs Final Grade(G3)", 
       x = "Travel Time", 
       y = "Final Grade (G3)") 

#Performance statistics Mean and Median G3 seem to decrease as travel time increases, which could suggest better performance by studnets who live nearby. However, the big differences in distribution, could also be a factor in the higher mean and median final grades.


# Nursery - Final grade
nursery_grade = factored_data %>%
  group_by((nursery)) %>%
  summarise(
    count = n(),
    mean_g3 = mean(G3),
    median_g3 = median(G3),
    min_g3 = min(G3),
    max_g3 = max(G3))
nursery_grade

ggplot(factored_data, aes(x = (nursery), y = G3)) +
  geom_boxplot() +
  labs(title = "(G3) by Nursery", x = "Nursery", y = "G3")

#There's only a slight difference in mean and median grades between students who attended nursery and who did not, suggesting that it might not be a significant predictor of G3


#Family size - Final Grade
famsizebygrade = factored_data %>%
  group_by(famsize) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
famsizebygrade

ggplot(factored_data, aes(x = famsize, y = G3)) +
  geom_boxplot() +
  labs(title = "Family Size VS Final Grade(G3)", 
       x = "Family Size (famsize) ", 
       y = "Final Grade (G3)") 


#### Social and Study Environment
#Study time (studytime) was found to have a slight but positive correlation with G3. Students who spent more time studying tend to achieve higher final grades.

#Study Time - Final Grade
studytimebygrade = factored_data %>%
  group_by(studytime) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(studytimebygrade)

ggplot(factored_data, aes(x = studytime, y = G3)) +
  geom_boxplot() +
  labs(title = "Studytime VS Final Grade(G3)", 
       x = "Studytime", 
       y = "Final Grade (G3)") 

#Students who study for longer seem to have better grades



#**Extra educational school support VS Final Grade(G3)**
schoolsup_grade = factored_data %>%
  group_by(schoolsup) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
schoolsup_grade


ggplot(factored_data, aes(x = schoolsup, y = G3)) +
  geom_boxplot() +
  labs(title = "Extra educational school support VS Final Grade(G3)", 
       x = "Extra educational school support (schoolsup)", 
       y = "Final Grade (G3)") 

#Students with no extra educational support have a higher mean and median. But, the number of students with no extra educational support is much higher which may have skewed the results.



#Family educational support VS Final Grade(G3)**
famsup_grade = factored_data %>%
  group_by(famsup) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
famsup_grade

ggplot(factored_data, aes(x = famsup, y = G3)) +
  geom_boxplot() +
  labs(title = "Family educational support VS Final Grade(G3)", 
       x = "Family educational support (famsup)", 
       y = "Final Grade (G3)") 

#Having family educational support barely affects performance.

# Paid - Final Grade
paid_grade = factored_data %>%
  group_by(paid) %>%
  summarise(
    count = n(),
    mean_g3 = mean(G3, na.rm = TRUE),
    median_g3 = median(G3, na.rm = TRUE),
    min_g3 = min(G3, na.rm = TRUE),
    max_g3 = max(G3, na.rm = TRUE))
paid_grade

ggplot(factored_data, aes(x = (paid), y = G3)) +
  geom_boxplot() +
  labs(title = "Boxplot of G3 by paid", x = "paid", y = "Final Grade (G3)")

internet_grade = factored_data %>%
  group_by(internet) %>%
  summarise(
    count = n(),
    mean_g3 = mean(G3, na.rm = TRUE),
    median_g3 = median(G3, na.rm = TRUE),
    min_g3 = min(G3, na.rm = TRUE),
    max_g3 = max(G3, na.rm = TRUE))
internet_grade

ggplot(factored_data, aes(x = (internet), y = G3)) +
  geom_boxplot() +
  labs(title = "Boxplot of G3 vs internet", x = "internet", y = "Final Grade (G3)")

romantic_grade = factored_data %>%
  group_by(romantic) %>%
  summarise(
    count = n(),
    mean_g3 = mean(G3, na.rm = TRUE),
    median_g3 = median(G3, na.rm = TRUE),
    min_g3 = min(G3, na.rm = TRUE),
    max_g3 = max(G3, na.rm = TRUE))
romantic_grade

ggplot(factored_data, aes(x = (romantic), y = G3)) +
  geom_boxplot() +
  labs(title = "Boxplot of G3 vs romantic", x = "romantic", y = "Final Grade (G3)")


#Activities VS Final Grade(G3)**
activities_grade = factored_data %>%
  group_by(activities) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
activities_grade

ggplot(factored_data, aes(x = activities, y = G3)) +
  geom_boxplot() +
  labs(title = "Extra curricular Activities VS Final Grade(G3)", 
       x = "Activities", 
       y = "Final Grade (G3)") 

#Students who participate in extra curricular activities tend to perform better


#### Behavioral and Health Factors

#Behavioral factors, such as daily alcohol consumption (dalc), social activities (goout), and school absences, were shown to have a noticeable impact on academic performance. 

#*Absences VS Final Grade(G3)*
absences_grade = factored_data %>%
  group_by(absences) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
absences_grade




ggplot(factored_data, aes(x = (absences), y = G3)) +
  geom_point() +
  labs(title = "Absences VS Final Grade(G3)", 
       x = "Absences ", 
       y = "Final Grade (G3)") 

  
  
#Increased school absences were negatively correlated with academic performance. The maximum grades for higher absences is much lower than the maximum grades for students with lower absences.
#*Health VS Final Grade(G3)*
health_grade = factored_data %>%
  group_by(health) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
health_grade



ggplot(factored_data, aes(x = health, y = G3)) +
  geom_boxplot() +
  labs(title = "Health VS Final Grade(G3)", 
       x = "Health", 
       y = "Final Grade (G3)") 



#*Freetime VS Final Grade(G3)*
freetime_grade = factored_data %>%
  group_by(freetime) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
freetime_grade



ggplot(factored_data, aes(x = freetime, y = G3)) +
  geom_boxplot() +
  labs(title = "freetime VS Final Grade(G3)", 
       x = "Freetime ", 
       y = "Final Grade (G3)") 

#*Going out VS Final Grade(G3)*
goout_grade = factored_data %>%
  group_by(goout) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(goout_grade)

ggplot(factored_data, aes(x = goout, y = G3)) +
  geom_boxplot() +
  labs(title = "Going out VS Final Grade(G3)", 
       x = "Going Out (goout)", 
       y = "Final Grade (G3)") 

  
 
#For goout, the count for level 0 (very low engagement is social activities) is very low, making it unreliable. For levels 1 to 4 (low to very high engagement in social activities), the distributions are almost balanced, and both mean and median G3 scores show a decreasing trend with increasing engagement in social activities.


#*Daily Alcohol Consumption VS Final Grade(G3)*
dalc_grade = factored_data %>%
  group_by(Dalc) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(dalc_grade)

ggplot(factored_data, aes(x = Dalc, y = G3)) +
  geom_boxplot() +
  labs(title = "Daily Alcohol Consumption VS Final Grade(G3)", 
       x = "Daily Alcohol Consumption (Dalc)", 
       y = "Final Grade (G3)") 

  
  
#Higher daily alcohol consumption was associated with lower G3 scores.


#*Weekly Alcohol Consumption VS Final Grade(G3)*
walc_grade = factored_data %>%
  group_by(Walc) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
walc_grade

ggplot(factored_data, aes(x = Walc, y = G3)) +
  geom_boxplot() +
  labs(title = "Weekly Alcohol Consumption VS Final Grade(G3)", 
       x = "Weekly Alcohol Consumption (Walc)", 
       y = "Final Grade (G3)") 

#### Academic Performance
#Academic factors such as failures, G1, and G2 were found to be strong contributors to final grades. Additionally, the variable higher was significant in affecting final grades.

#*Failures VS Final Grade(G3)*
failures_grade = factored_data %>%
  group_by(failures) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(failures_grade)

ggplot(factored_data, aes(x = failures, y = G3)) +
  geom_boxplot() +
  labs(title = "Failures VS Final Grade(G3)", 
       x = "Failures", 
       y = "Final Grade (G3)") 

  
  
#Students with more previous failures tend to have lower G3 scores.


#*Higher VS Final Grade(G3)*
higher_grade = factored_data %>%
  group_by(higher) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
kable(higher_grade)

ggplot(factored_data, aes(x = higher, y = G3)) +
  geom_boxplot() +
  labs(title = "Higher VS Final Grade(G3)", 
       x = "Higher", 
       y = "Final Grade (G3)") 

  
  #Students who indicated they wanted to pursue higher education achieved higher grades.

#G1 VS Final Grade(G3)*
G1_grade = factored_data %>%
  group_by(G1) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
G1_grade

ggplot(factored_data, aes(x = G1, y = G3)) +
  geom_point(color = "red", alpha = 0.6) +
  labs(title = "G1 vs G3", x = "(G1)", y = "(G3)")




#G2 VS Final Grade(G3)*
G2_grade = factored_data %>%
  group_by(G2) %>%
  summarise(
    count=n(),
    min = min(G3),
    max = max(G3),
    mean = mean(G3),
    median = median(G3)
  )
G2_grade

ggplot(factored_data, aes(x = G2, y = G3)) +
  geom_point(color = "red", alpha = 0.6) +
  labs(title = "G2 vs G3", x = "(G2)", y = "(G3)")


  
  
#G1 and G2 show a linear relationship with G3, meaning that performance in earlier grades is a strong predictor of final grades.


#### Summary of Key Findings from Exploratory Data Analysis  

#- **School and Demographic Factors**: No significant correlation with G3. 
#- **Family Background**: Parental education (Medu, Fedu) and jobs (Mjob, Fjob) showed a moderate impact on G3.
# **Social and Study Environment**: Study time (studytime) had a slight positive correlation with G3.
#- **Behavioral and Health Factors**: Alcohol consumption (dalc), social activities (goout), and absences noticeably impacted G3.
#- **Academic Performance**: G1 and G2 showed a strong linear relationship with G3; failures and higher also had a significant effect.

### Regression Analysis

#Our next step was to perform regression analysis on the key linear and quantitative data and logistic regression on the binary data to confirm our suspicions and further investigate the relationships between these variables and final grades (G3).

#### Summary

#- **G1,G2**: The R-squared values for G1 and G2 were 65.4% and 82.9%, respectively, indicating that they explain 65.4% and 82.9% of the variability in final grades (G3). These two variables were confirmed to be the most significant contributors.
  
#- **Failures**: The R-squared value for failures was 14.6%, showing it also has a noticeable impact on G3, although less than G1 and G2.
  
#- **Higher, Medu, Fedu, Mjob, Studytime**: The R-squared values for these variables were 5.5%, 4.7%, 2.9%, 2.9%, and 2.6%, respectively. Although their contributions are relatively small, they are still more significant than other less important variables.

#- **Dalc, Fjob**: The R-squared values for dalc and fjob were 1.6% and 1.2%, respectively indicating minimal impact on G3.

#- **Absences, Goout**: The R-squared values for absences and goout were low (0.2% and 0.9%), suggesting a minimal impact on G3.
  
#- **P-values**: All p-values were below 0.05 (or almost 0), confirming that these variables are statistically significant.





# Regression for Mothers education
Medu_model <- lm(G3 ~ factor(Medu), data = student_data)
summary(Medu_model)

#We can see that the R-squared is 4.7%. This means that this model explains 4.7% of variance in G3. Which is not alot but it is still a lot higher than the other variables. This could be possible that when this variable is aggregated with other variables, it can have an impact. However, this variable by itself is not a strong predictor

mplot(Medu_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(Medu_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.


# Regression for Fathers education
Fedu_model <- lm(G3 ~ factor(Fedu), data = student_data)
summary(Fedu_model)


#We can see that the R-squared is 2.9%. This means that this model explains 2.9% of variance in G3. Which is not alot but it is still a lot higher than the other variables. This could be possible that when this variable is aggregated with other variables, it can have an impact. However, this variable by itself is not a strong predictor


mplot(Fedu_model, which = 1)

#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 

mplot(Fedu_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.


# Regression for Fathers job
Fjob_model <- lm(G3 ~ factor(Fjob), data = student_data)
summary(Fjob_model)


#We can see that the adjusted R-squared is 1.2%. This means that this model explains 1.2% of variance in G3. So it is not a good model and the variable is not a strong predictor.


mplot(Fjob_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(Fjob_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.

# Regression for Mothers job
Mjob_model <- lm(G3 ~ factor(Mjob), data = student_data)
summary(Mjob_model)


#We can see that the R-squared is 2.9%. This means that this model explains 2.9% of variance in G3. Which is not alot but it is still a lot higher than the other variables. This could be possible that when this variable is aggregated with other variables, it can have an impact. However, this variable by itself is not a strong predictor


mplot(Mjob_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(Mjob_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.


# Regression for dalc
dalc_model <- lm(G3 ~ Dalc, data = student_data)
summary(dalc_model)


#We can see that the R-squared is 1.6%. This means that this model explains 1.6% of variance in G3. Which is not alot but it is still a lot higher than the other variables. This could be possible that when this variable is aggregated with other variables, it can have an impact. However, this variable by itself is not a strong predictor. However, the p statistic is almost 0 which suggests this is significant


mplot(dalc_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(dalc_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.


# Regression for goout
goout_model <- lm(G3 ~ goout, data = student_data)
summary(goout_model)


#We can see that the R-squared is 0.9%. This means that this model explains 0.9% of variance in G3. So it is not a good model and the variable is not a strong predictor. However, the p statistic is almost 0 which could suggest this is significant


# Regression for studytime
studytime_model <- lm(G3 ~ studytime, data = student_data)
summary(studytime_model)


#We can see that the R-squared is 2.6%. This means that this model explains 2.6% of variance in G3. Which is not alot but it is still a lot higher than the other variables. This could be possible that when this variable is aggregated with other variables, it can have an impact. However, this variable by itself is not a strong predictor. However, the p statistic is almost 0 which suggests this is significant


mplot(studytime_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(studytime_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.


# Regression for absences
absences_model <- lm(G3 ~ absences, data = student_data)
summary(absences_model)


#We can see that the R-squared is 0.2%. This means that this model explains 0.2% of variance in G3. So it is not a good model and the variable is not a strong predictor


mplot(absences_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(absences_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.


# Regression for failures
failures_model <- lm(G3 ~ failures, data = student_data)
summary(failures_model)
plotModel(failures_model)



#We can see that the R-squared is 14.6%. This means that this model explains 14.6% of variance in G3. Which is a lot higher than the other variables. This could be possible that when this variable is aggregated with other variables, it can have an impact. However, this variable by itself is not a very strong predictor. However, the p statistic is almost 0 which suggests this is significant predictor


mplot(failures_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(failures_model, which = 2)


#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.


# logistic model require both x and y to be binary
logistic_student_data <- student_data %>%
  mutate(
    higher = ifelse(higher == "yes", 1, 0),  # Convert higher to 0/1
    G1 = ifelse(G3 < 10, 0, 1),             # Convert G1 to 0/1, fail/pass
    G2 = ifelse(G3 < 10, 0, 1),             # Convert G2 to 0/1, fail/pass
    G3 = ifelse(G3 < 10, 0, 1)              # Convert G3 to 0/1, fail/pass
  )


higher_logmodel <- glm(G3 ~ higher, data = logistic_student_data, family = binomial(link = "logit"))
summary(higher_logmodel)



#p-statistic is lower than 0.05 suggesting it to be a good predictor of G3


#linear model using factor(higher)
higher_model <- lm(G3 ~ factor(higher), data = student_data)
summary(higher_model)


#We can see that the R-squared is 5.5%. This means that this model explains 5.5% of variance in G3. Which is a lot higher than the other variables. This could be possible that when this variable is aggregated with other variables, it can have an impact. However, this variable by itself is not a very strong predictor. However, the p statistic is almost 0 which suggests this is significant predictor


mplot(higher_model, which = 1)


#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 

mplot(higher_model, which = 2)

#This suggests that the residuals is not normally distributed. So this breaks the normality of errors assumption.

#This is not a good regression model.

# Regression for 
G1_model <- lm(G3 ~ G1, data = student_data)
summary(G1_model)

plotModel(G1_model)
labs(x="G1", y="G3", 
title = "G3 vs G1 fitted regression line") 

#We can see that the R-squared is 65.4%. This means that this model explains 65.4% of variance in G3. This variable by itself is a very strong predictor. The p statistic is also almost 0 which suggests this is significant predictor of G3

mplot(G1_model, which = 1)

#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 

mplot(G1_model, which = 2)

#This suggests that the residuals is normally distributed. 

#This is a good regression model.

# Regression for 
G2_model <- lm(G3 ~ G2, data = student_data)
summary(G2_model)


#We can see that the R-squared is 82.9%. This means that this model explains 82.9% of variance in G3. This variable by itself is a very strong predictor. The p statistic is also almost 0 which suggests this is significant predictor of G3

plotModel(G2_model)
labs(x="G2", y="G3", 
title = "G3 vs G2 fitted regression line") 

mplot(G2_model, which = 1)

#The residuals seem to be randomly scattered around 0. So this could indicate homoscedasticity. 


mplot(G2_model, which = 2)


#This suggests that the residuals is normally distributed. 

#This is a good regression model.



### Analysis Using Machine Learning and Linear Regression

#Through our regression analysis, we have confirmed the significance of the following key variables: G1, G2, failures, higher, Medu, Fedu, Mjob, dalc, absences, goout, and studytime. To further explore these relationships, we applied the following models:

##### 1. Linear Regression
#We first employed **Linear Regression** using G1, G2, and failures as predictors, as these variables exhibited a strong linear relationship with the final grades (G3) based on their high individual R-squared values (G1: 65.4%, G2: 82.9%, Failures: 14.6%). 

#- **Reason**: Linear regression is appropriate for identifying relationships between continuous variables and is ideal for exploring the combined predictive power of G1, G2, and failures.
#- **Results**: The adjusted R-squared for this model was 83.32%, indicating that these variables collectively explain a significant proportion(83.32%) of the variability in G3.

##### 2. Decision Tree
#Next, we implemented a **Decision Tree** model using all key variables to capture potential nonlinear relationships and interactions between the predictor variables.

#- **Reason**: Decision trees are effective for understanding variable importance and interactions, especially when the relationship between predictors and outcomes may not be strictly linear.
#- **Results**:
#  - Cross-validation accuracy:
#    - Training data: 51.1%
#    - Test data: 46.1%
#  - The decision tree model showed less accuracy for test data, likely due to overfitting to the training data.

##### 3. Random Forest
#Finally, we applied a **Random Forest** model on all key variables, a method that combines multiple decision trees to enhance prediction accuracy.

#- **Reason**: Random forests solve overfitting by averaging multiple decision trees, making them better for handling high-dimensional data and capturing complex relationships.
#- **Results**:
##  - Cross-validation accuracy:
#    - Training data: approximately 99%
#    - Test data: approximately 41%
#  - While the training accuracy was high, the model underperformed on the test set, indicating overfitting.




# Regression model using G1, G2, and failures 
regression_model1 <- lm(G3 ~ G1+G2+failures, data = student_data)
summary(regression_model1)
# Regression model using G1, G2 
regression_model2 <- lm(G3 ~ G1+G2, data = student_data)
summary(regression_model2)

#We can see that the adjusted R-squared is slighlty higher when using G1, G2, and failures (83.32%) over just using G1 and G2(83.19%). This means that these models explains 83.32% and 83.19% of variance in G3, respectively. The p statistic is also almost 0 (less than 0.05) which suggests this is significant predictor of G3. And thus the linear regression model is a good choice for the given dataset


plotModel(regression_model1)
plotModel(regression_model2)



# Tree Model using all key variables
tree_model <- rpart(G3 ~ G1 + G2 + failures + higher + Medu + Fedu + Mjob + Dalc + studytime+absences+goout, data = student_data, method = "class")

# Predict using model
pred_tree <- predict(tree_model, student_data, type="class")

# Confusion matrix to evaluate performance
ConMat <- confusionMatrix(data = as.factor(pred_tree),
                          reference=as.factor(student_data$G3))

# Calculate accuracy
sum(diag(ConMat$table)) / sum(ConMat$table)


# Cross validation for tree model
#Set a random seed for reproducibility
set.seed(500)
# Split the dataset into training (70%) and testing (30%) subsets
trainIndex <- createDataPartition(student_data$G3, p = 0.7, list = FALSE)
train_data <- student_data[trainIndex,]
test_data <- student_data[-trainIndex,]
train_data$G3 <- factor(train_data$G3)
test_data$G3 <- factor(test_data$G3, levels = levels(train_data$G3))

# Build a decision tree model (M1) 
tree_M1 <- rpart(G3 ~ G1 + G2 + failures + higher + Medu + Fedu + Mjob + Dalc + studytime+absences+goout,
data = train_data, method = "class")

# Predict the G3 on the train data using the decision tree model
pred_train_M1 <- predict(tree_M1, train_data, type = "class")
# Predict the G3 on the test data using the decision tree model
pred_test_M1 <- predict(tree_M1, test_data, type = "class")
# Evaluate the performance of the model

CM_M1_train <- confusionMatrix(data = as.factor(pred_train_M1),
reference = as.factor(train_data$G3))

CM_M1_test <- confusionMatrix(data = as.factor(pred_test_M1),
reference = as.factor(test_data$G3))

sum(diag(CM_M1_train$table)) / sum(CM_M1_train$table)
sum(diag(CM_M1_test$table)) / sum(CM_M1_test$table)

#The model is over-fitting, but not by a lot. The accuracy for predicting the test data is slightly lower than that of the train data.


# Random Forest model using all key variables
tree_model <- randomForest(as.factor(G3) ~ G1 + G2 + failures + higher + Medu + Fedu + Mjob + Dalc + studytime+absences+goout, data = student_data, ntree = 100, mtry = 3)
# Predict using model
pred_tree <- predict(tree_model, student_data)
# Confusion matrix to evaluate performance
ConMat <- confusionMatrix(data = pred_tree,
                          reference=as.factor(student_data$G3))
# Calculate accuracy
sum(diag(ConMat$table)) / sum(ConMat$table)


#A 99% model accuracy is not a good sign because it could indicate over-fitting. This is possible because G1 and G2 are included which are essentially grades themselves



# Cross validation for randomforest model
# Set a random seed for reproducibility
set.seed(500)
model_data <- student_data%>%
  mutate(G3 = as.factor(G3))

# Split the mtcars_new dataset into training (70%) and testing (30%) subsets
trainIndex <- createDataPartition((model_data$G3), p = 0.7, list = FALSE)
train_data <- model_data[trainIndex,]
test_data <- model_data[-trainIndex,]

# Train a random forest model
mod_forest <- randomForest(as.factor(G3) ~  G1+G2+failures + higher + Medu + Fedu + Mjob + Dalc + studytime+absences+goout , data = train_data, ntree = 50, mtry = 4)
# Make predictions
pred_rf_train <- predict(mod_forest, train_data) # Predict on training set
pred_rf_test <- predict(mod_forest, test_data) # Predict on testing set

# Confusion matrix for training set predictions
CM_rf_train <- confusionMatrix(data = as.factor(pred_rf_train), reference = as.factor(train_data$G3))
# Confusion matrix for testing set predictions
CM_rf_test <- confusionMatrix(data = (pred_rf_test), reference = as.factor(test_data$G3))

sum(diag(CM_rf_train$table)) / sum(CM_rf_train$table)
sum(diag(CM_rf_test$table)) / sum(CM_rf_test$table)


#As suspected the model is over-fitting. The accuracy for the test data is far lower than the train data. The model works well on those training data, but not so well on a set of testing data–that the model has never seen–then the model so it is overfit.


### Conclusion and Recommendations

#### Key Findings  

#- Our analysis confirmed that **G1**, **G2**, and **failures** were the most significant predictors of final grades (**G3**).  
#- Linear regression showed that these variables together explained **83.3%** of the variability in G3, with **G1** and **G2** being the strongest predictors due to their linear relationship with G3.  
#- Other variables such as **higher**, **Medu**, **Fedu**,**dalc**, and **Mjob** contributed marginally to the model's performance, while **goout** and **studytime** had very limited predictive power.    

#### Performance of the Best Model  

#- **Linear Regression** seemed to be the best-performing model due to its simplicity and interpretability. It effectively captured the relationships between the key predictors G1, G2, failures and the acemic performance G3.  
#- **Decision tree** models highlighted possible interactions between all key variables (G1, G2, failures, higher, Medu, Fedu, Mjob, dalc, absences, goout, and studytime) but struggled to generalize, with training accuracy at 51% and test accuracy at 46%.   
#- **Random Forest** model achieved very high training accuracy (99%), it overfitted the data and performed poorly on the test set, with an accuracy of 41%.  

#### Challenges Faced  

#- **Large number of variables**: Identifying and selecting the most significant variables was challenging due to the high dimensionality of the data.  
#- **Overfitting in non-linear models**: Both the decision tree and random forest models suffered from overfitting.  
#- **Interpreting interactions**: While some variables were individually significant, understanding their combined effects proved complex due to potential interactions.   
#- **Time constraints**: The scope of the project limited the ability to experiment with advanced models like neural networks.  
#- **Missing potential factors**: Certain variables, such as student engagement or teacher influence, which could significantly affect academic performance, were not included in the dataset.  

#### Future Improvements  
#- **Advanced Models**: Future work could explore more advvanced models, such as neural networks, to improve predictive power and address overfitting.    
#- **Balanced Dataset**: A larger, more representative dataset would reduce bias and enhance generalizability.  
#- **Additional factors**: Using additional variables, such as student engagement, or class sizes, could provide deeper insights.  


