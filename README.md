# Customer Churn Prediction

An interactive **R Shiny application** for analyzing customer churn, preparing datasets, training machine learning models, and predicting whether a customer is likely to leave a service.

The application combines data preprocessing, model evaluation, interactive visualizations, and customer-level predictions in a single dashboard.

## Features

### 1. Data Import & Exploration

- Import customer datasets in CSV format.
    
- Explore dataset dimensions, structure, and records.
    
- Visualize customer churn distribution.
    
- Analyze the relationship between customer tenure and churn.
    

### 2. Data Cleaning & Preprocessing

- Remove duplicate records.
    
- Handle missing values.
    
- Convert variables to appropriate data types.
    
- Prepare categorical variables for machine learning.
    
- Explore potential outliers using boxplots.
    

### 3. Machine Learning Models

The application implements and compares four classification algorithms:

- Logistic Regression
    
- Decision Tree
    
- Random Forest
    
- Support Vector Machine (SVM)
    

The dataset is divided into training and testing sets using a 70/30 split.

### 4. Model Evaluation & Comparison

Model performance is evaluated using:

- Accuracy
    
- Precision
    
- Recall
    
- F1-Score
    
- ROC-AUC
    

Additional evaluation features include:

- ROC curve comparisons.
    
- Confusion matrices for each model.
    
- Random Forest feature importance.
    
- Visual comparisons of model performance.
    

### 5. Customer Churn Prediction

Use the trained Random Forest model to predict churn for an individual customer.

Enter customer characteristics and service information to obtain:

- Predicted churn status.
    
- Probability of customer retention.
    
- Probability of customer churn.
    

## Technologies Used

- **Programming Language:** R
    
- **Dashboard:** Shiny, shinydashboard
    
- **Data Manipulation:** dplyr, tidyr
    
- **Data Visualization:** ggplot2
    
- **Machine Learning:** caret, randomForest, rpart, e1071
    
- **Model Evaluation:** pROC
    
- **Interactive Tables:** DT
    

## Installation & Usage

### Prerequisites

- R installed on your computer.
    
- RStudio (recommended).
    

### 1. Clone the repository

```
git clone https://github.com/SirusSnitch/Customer-Churn.git
cd Customer-Churn
```

### 2. Install the required packages

```
install.packages(c(
  "shiny",
  "shinydashboard",
  "DT",
  "ggplot2",
  "dplyr",
  "tidyr",
  "caret",
  "randomForest",
  "rpart",
  "rpart.plot",
  "pROC",
  "e1071"
))
```

### 3. Run the application

Open the project in RStudio and run:

```
shiny::runApp()
```

### 4. Upload a dataset

Upload a CSV dataset containing customer information and a `Churn` target column.

Once the dataset is imported, navigate through the dashboard to explore the data, perform preprocessing, train and evaluate models, and make individual customer predictions.

## Project Objective

The goal of this project is to explore how machine learning can support customer retention strategies by identifying customers who are more likely to discontinue a service.

By combining data analysis, predictive modeling, and interactive visualization, the application provides a practical environment for understanding customer churn.

## License

This project is licensed under the **MIT**. See the [LICENSE](Licence.txt) file for details.
