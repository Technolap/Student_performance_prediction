# 🎓 Predicting Student Performance using Machine Learning

> Machine learning project to predict student academic performance and identify key factors influencing final grades.

## 📌 Overview

This project uses machine learning techniques to predict students’ final grades (G3) based on academic, demographic, and behavioral data. Using the **UCI Student Performance Dataset**, the project explores which factors most strongly influence student success and builds predictive models to forecast outcomes.

The goal is both:
- **Predictive** → Accurately forecast final grades  
- **Analytical** → Generate insights for educators and policymakers  

---

## 📂 Dataset

**Source:** UCI Machine Learning Repository  
**Dataset:** Student Performance Dataset  

The dataset includes:
- Demographics (age, gender, family background)
- Academic history (previous grades, failures)
- Study habits (study time, absences)
- Social & behavioral factors (internet access, activities, alcohol use)

**Target Variable:**
- `G3` → Final grade (primary prediction target)

---

## 🛠 Tech Stack

- **Language:** R  
- **Libraries:**
  - `tidyverse` → data cleaning & manipulation  
  - `ggplot2` → data visualization  
  - `caret` → modeling and evaluation  
  - `randomForest` → ensemble modeling  

---

## 🔎 Project Workflow

### 1️⃣ Data Preprocessing
- Cleaned missing and inconsistent values  
- Converted categorical variables to factors  
- Feature selection for relevant predictors  
- Train-test split for fair evaluation  

---

### 2️⃣ Exploratory Data Analysis (EDA)
Key analyses:
- Correlation between prior grades and final grade  
- Impact of failures on academic performance  
- Effect of parental education  
- Study time vs performance  
- Behavioral patterns (absences, activities)

Visualizations created using `ggplot2`.

---

### 3️⃣ Modeling

Built and compared:

### ✅ Linear Regression
- Baseline model  
- Interpretable relationships  

### 🌳 Decision Tree
- Captured non-linear relationships  
- Provided explainable splits  

### 🌲 Random Forest
- Best-performing model  
- Reduced overfitting  
- Identified feature importance  

---

## 📊 Results

### 🎯 Best Accuracy: **83%**

**Top Predictors:**
- Prior grades (G1, G2)
- Number of past failures
- Study time
- Parental education
- Absences

Random Forest delivered the strongest predictive performance.

---

## 💡 Key Insights

✔ Past academic performance is the strongest predictor  
✔ Students with prior failures are at higher risk  
✔ Higher parental education correlates with better outcomes  
✔ Moderate study time improves grades  
✔ Excessive absences negatively impact performance  

---

## 🚀 How to Run the Project

### 1️⃣ Clone the repo
```bash
git clone https://github.com/your-username/student-performance-ml.git
cd student-performance-ml
