library(shiny)
library(shinydashboard)
library(DT)
library(ggplot2)
library(dplyr)
library(tidyr)
library(caret)
library(randomForest)
library(rpart)
library(rpart.plot)
library(pROC)
library(xgboost)
library(e1071)
library(shinyscreenshot)

# ===================== UI =====================
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = "Customer Churn Prediction",
    tags$li(class = "dropdown",
            tags$style(HTML("
              .main-header .logo { background-color: #4a7c9e !important; }
              .main-header .navbar { background-color: #5a8bb0 !important; }
            "))
    )
  ),
  dashboardSidebar(
    tags$style(HTML("
      .skin-blue .main-sidebar { background-color: #3d6a89 !important; }
      .skin-blue .sidebar-menu > li.active > a {
        background-color: #7dd3c0 !important;
        border-left: 3px solid #f26b83 !important;
        color: #ffffff !important;
      }
      .skin-blue .sidebar-menu > li:hover > a {
        background-color: #5a8bb0 !important;
        color: #ffffff !important;
      }
      .sidebar-menu > li > a { color: #e8f4f8 !important; }
      .main-sidebar { border-right: 1px solid #7dd3c0 !important; }
    ")),
    sidebarMenu(
      menuItem("Import & Exploration", tabName = "import", icon = icon("upload")),
      menuItem("Data Cleaning", tabName = "etl", icon = icon("broom")),
      menuItem("Modeling", tabName = "model", icon = icon("cogs")),
      menuItem("Comparison", tabName = "compare", icon = icon("chart-bar")),
      menuItem("Customer Prediction", tabName = "predict", icon = icon("user")),
      br(),
      screenshotButton(label = "Take Screenshot", filename = "shiny_app_screenshot", selector = "body", delay = 2)
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side { background-color: #e8f4f8 !important; }
        .box {
          border-radius: 8px;
          box-shadow: 0 2px 6px rgba(74, 124, 158, 0.15);
          border-top: 3px solid #7dd3c0 !important;
        }
        .box.box-solid.box-primary > .box-header { background-color: #4a7c9e !important; }
        .box.box-solid.box-info > .box-header { background-color: #7dd3c0 !important; }
        .box.box-solid.box-success > .box-header { background-color: #5a8bb0 !important; }
        .box.box-solid.box-warning > .box-header { background-color: #a8c5e0 !important; }
        .nav-tabs-custom { border-radius: 8px; }
        body { overflow-x: hidden; }
        .box-body { overflow-x: auto; }

        /* Minimal button styling */
        .btn {
          background-color: #ffffff !important;
          border: 1.5px solid #4a7c9e !important;
          color: #4a7c9e !important;
          border-radius: 6px !important;
          padding: 8px 20px !important;
          font-size: 14px !important;
          font-weight: 500 !important;
          transition: all 0.2s ease !important;
          min-height: 38px !important;
        }
        .btn:hover {
          background-color: #4a7c9e !important;
          color: #ffffff !important;
          border-color: #4a7c9e !important;
        }
        .btn:active, .btn:focus {
          background-color: #3d6a89 !important;
          border-color: #3d6a89 !important;
          color: #ffffff !important;
          box-shadow: none !important;
        }

        /* Center buttons in ETL tab */
        #remove_duplicates, #handle_na, #convert_types, #run_models, #predict_churn {
          display: block !important;
          margin: 10px auto !important;
          width: 90% !important;
          max-width: 250px !important;
        }
      "))
    ),
    tabItems(
      tabItem(
        tabName = "import",
        fluidRow(
          box(
            title = "Upload Dataset",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            fileInput(
              inputId = "file",
              label = "Import CSV File",
              accept = ".csv"
            )
          )
        ),
        fluidRow(
          box(
            title = "General Information",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            verbatimTextOutput("info_data")
          )
        ),
        fluidRow(
          box(
            title = "Data Preview",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            DT::dataTableOutput("table_data")
          )
        ),
        fluidRow(
          box(
            title = "Churn Distribution",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotOutput("plot_churn")
          ),
          box(
            title = "Tenure vs Churn",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotOutput("plot_tenure")
          )
        )
      ),
      tabItem(
        tabName = "etl",
        fluidRow(
          box(
            title = "Data Cleaning Actions",
            status = "primary",
            solidHeader = TRUE,
            width = 4,
            div(style = "padding: 10px;",
                actionButton("remove_duplicates", "Remove Duplicates"),
                actionButton("handle_na", "Handle Missing Values"),
                actionButton("convert_types", "Convert Variables")
            )
          ),
          box(
            title = "Summary After Cleaning",
            status = "info",
            solidHeader = TRUE,
            width = 8,
            verbatimTextOutput("etl_info")
          )
        ),
        fluidRow(
          box(
            title = "Outlier Detection",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            plotOutput("outliers_plot")
          )
        )
      ),
      tabItem(
        tabName = "model",
        fluidRow(
          box(
            title = "Run Modeling",
            status = "primary",
            solidHeader = TRUE,
            width = 4,
            actionButton("run_models", "Train Models")
          ),
          box(
            title = "Performance Metrics",
            status = "info",
            solidHeader = TRUE,
            width = 8,
            DT::dataTableOutput("metrics_table")
          )
        ),
        fluidRow(
          box(
            title = "ROC Curves",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            plotOutput("roc_plot", height = "400px")
          )
        ),
        fluidRow(
          box(
            title = "Variable Importance (Random Forest)",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            plotOutput("varimp_plot", height = "500px")
          )
        ),
        fluidRow(
          box(
            title = "Confusion Matrix (Logistic)",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            verbatimTextOutput("log_cm")
          ),
          box(
            title = "Confusion Matrix (Decision Tree)",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            verbatimTextOutput("tree_cm")
          )
        ),
        fluidRow(
          box(
            title = "Confusion Matrix (Random Forest)",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            verbatimTextOutput("rf_cm")
          ),
          box(
            title = "Confusion Matrix (SVM)",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            verbatimTextOutput("svm_cm")
          )
        )
      ),
      tabItem(
        tabName = "compare",
        fluidRow(
          box(
            title = "Model Comparison Table",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            DT::dataTableOutput("compare_metrics")
          )
        ),
        fluidRow(
          box(
            title = "Model Performance Comparison",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            plotOutput("auc_barplot", height = "500px")
          )
        )
      ),
      tabItem(
        tabName = "predict",
        fluidRow(
          box(
            title = "Enter New Customer Characteristics",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            fluidRow(
              column(6, selectInput("gender", "Gender", choices = c("Male", "Female"))),
              column(6, numericInput("SeniorCitizen", "Senior Citizen (0/1)", value = 0, min = 0, max = 1))
            ),
            fluidRow(
              column(6, selectInput("Partner", "Partner", choices = c("Yes", "No"))),
              column(6, selectInput("Dependents", "Dependents", choices = c("Yes", "No")))
            ),
            numericInput("tenure", "Tenure (months)", value = 1, min = 0),
            fluidRow(
              column(6, selectInput("PhoneService", "Phone Service", choices = c("Yes", "No"))),
              column(6, selectInput("MultipleLines", "Multiple Lines", choices = c("Yes", "No", "No phone service")))
            ),
            selectInput("InternetService", "Internet Service", choices = c("DSL", "Fiber optic", "No")),
            fluidRow(
              column(6, selectInput("OnlineSecurity", "Online Security", choices = c("Yes", "No", "No internet service"))),
              column(6, selectInput("OnlineBackup", "Online Backup", choices = c("Yes", "No", "No internet service")))
            ),
            fluidRow(
              column(6, selectInput("DeviceProtection", "Device Protection", choices = c("Yes", "No", "No internet service"))),
              column(6, selectInput("TechSupport", "Tech Support", choices = c("Yes", "No", "No internet service")))
            ),
            fluidRow(
              column(6, selectInput("StreamingTV", "Streaming TV", choices = c("Yes", "No", "No internet service"))),
              column(6, selectInput("StreamingMovies", "Streaming Movies", choices = c("Yes", "No", "No internet service")))
            ),
            selectInput("Contract", "Contract", choices = c("Month-to-month", "One year", "Two year")),
            fluidRow(
              column(6, selectInput("PaperlessBilling", "Paperless Billing", choices = c("Yes", "No"))),
              column(6, selectInput("PaymentMethod", "Payment Method", choices = c("Electronic check", "Mailed check", "Bank transfer (automatic)", "Credit card (automatic)")))
            ),
            fluidRow(
              column(6, numericInput("MonthlyCharges", "Monthly Charges", value = 50)),
              column(6, numericInput("TotalCharges", "Total Charges", value = 50))
            ),
            br(),
            actionButton("predict_churn", "Predict Churn")
          ),
          box(
            title = "Prediction Result",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            verbatimTextOutput("predict_result")
          )
        )
      )
    )
  )
)

# ===================== SERVER =====================
server <- function(input, output, session) {

  # Data import
  data <- reactive({
    req(input$file)
    df <- read.csv(input$file$datapath, stringsAsFactors = FALSE)
    df$Churn <- as.factor(trimws(df$Churn))
    df$tenure <- as.numeric(df$tenure)
    df
  })

  output$info_data <- renderPrint({
    req(data())
    cat("Dataset Dimensions:\n")
    print(dim(data()))
    cat("\nData Structure:\n")
    str(data())
  })

  output$table_data <- DT::renderDataTable({
    req(data())
    DT::datatable(data(), options = list(pageLength = 5, scrollX = TRUE))
  })

  output$plot_churn <- renderPlot({
    req(data())
    ggplot(data(), aes(x = Churn, fill = Churn)) +
      geom_bar() +
      scale_fill_manual(values = c("#7dd3c0", "#f26b83")) +
      labs(title = "Churn Distribution", x = "Churn", y = "Number of Customers") +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#e8f4f8", color = NA),
        panel.background = element_rect(fill = "#e8f4f8", color = NA),
        panel.grid.major = element_line(color = "#b8d8e8"),
        panel.grid.minor = element_line(color = "#d0e8f0")
      )
  })

  output$plot_tenure <- renderPlot({
    req(data())
    ggplot(data(), aes(x = Churn, y = tenure, fill = Churn)) +
      geom_boxplot() +
      scale_fill_manual(values = c("#7dd3c0", "#f26b83")) +
      labs(title = "Tenure vs Churn", x = "Churn", y = "Tenure (months)") +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#e8f4f8", color = NA),
        panel.background = element_rect(fill = "#e8f4f8", color = NA),
        panel.grid.major = element_line(color = "#b8d8e8"),
        panel.grid.minor = element_line(color = "#d0e8f0")
      )
  })

  # ETL
  data_clean <- reactiveVal()
  observeEvent(input$file, { data_clean(data()) })

  observeEvent(input$remove_duplicates, {
    req(data_clean())
    df <- data_clean()
    df <- df[!duplicated(df), ]
    data_clean(df)
    showNotification("Duplicates removed successfully", type = "message")
  })

  observeEvent(input$handle_na, {
    req(data_clean())
    df <- data_clean()
    df$TotalCharges <- trimws(df$TotalCharges)
    df$TotalCharges[df$TotalCharges == ""] <- NA
    df$TotalCharges <- as.numeric(df$TotalCharges)
    df <- na.omit(df)
    data_clean(df)
    showNotification("Missing values handled successfully", type = "message")
  })

  observeEvent(input$convert_types, {
    req(data_clean())
    df <- data_clean()
    df$Churn <- factor(df$Churn, levels = c("No", "Yes"))
    cat_vars <- names(df)[sapply(df, is.character) & names(df) != "customerID"]
    for (var in cat_vars) {
      df[[var]] <- as.factor(df[[var]])
      levels(df[[var]]) <- gsub(" ", "_", levels(df[[var]]))
    }
    internet_vars <- c("OnlineSecurity", "OnlineBackup", "DeviceProtection", "TechSupport", "StreamingTV", "StreamingMovies")
    for (var in internet_vars) levels(df[[var]])[levels(df[[var]]) == "No_internet_service"] <- "No"
    levels(df$MultipleLines)[levels(df$MultipleLines) == "No_phone_service"] <- "No"
    data_clean(df)
    showNotification("Variables converted successfully", type = "message")
  })

  output$etl_info <- renderPrint({
    req(data_clean())
    cat("Dimensions after cleaning:\n")
    print(dim(data_clean()))
    cat("\nVariable types:\n")
    print(sapply(data_clean(), class))
  })

  output$outliers_plot <- renderPlot({
    req(data_clean())
    par(mfrow = c(1, 3), bg = "#e8f4f8")
    boxplot(data_clean()$tenure, main = "Tenure", col = "#7dd3c0", border = "#5a6988")
    boxplot(data_clean()$MonthlyCharges, main = "Monthly Charges", col = "#a8c5e0", border = "#5a6988")
    boxplot(data_clean()$TotalCharges, main = "Total Charges", col = "#f26b83", border = "#5a6988")
  })

  # MODELING
  models_results <- reactiveVal(NULL)
  rf_model_stored <- reactiveVal(NULL)

  observeEvent(input$run_models, {
    req(data_clean())
    df <- data_clean()
    df <- df %>% select(-customerID) %>% mutate(Churn = factor(trimws(Churn), levels = c("No", "Yes"))) %>% drop_na()

    # Create dummies
    dummies <- caret::dummyVars(Churn ~ ., data = df, fullRank = TRUE)
    df_encoded <- data.frame(Churn = df$Churn, predict(dummies, df))

    set.seed(123)
    index <- caret::createDataPartition(df_encoded$Churn, p = 0.7, list = FALSE)
    train <- df_encoded[index, ]
    test <- df_encoded[-index, ]
    test_no_churn <- test[, -which(names(test) == "Churn")]

    # Logistic
    log_model <- glm(Churn ~ ., data = train, family = binomial, control = glm.control(maxit = 50))
    log_prob <- predict(log_model, test_no_churn, type = "response")
    log_pred <- factor(ifelse(log_prob > 0.5, "Yes", "No"), levels = c("No","Yes"))
    log_cm <- caret::confusionMatrix(log_pred, test$Churn)
    log_roc <- pROC::roc(test$Churn, log_prob, quiet = TRUE)

    # Decision Tree
    tree_model <- rpart(Churn ~ ., data = train, method = "class")
    tree_prob <- predict(tree_model, test_no_churn, type = "prob")[,"Yes"]
    tree_pred <- predict(tree_model, test_no_churn, type = "class")
    tree_cm <- caret::confusionMatrix(tree_pred, test$Churn)
    tree_roc <- pROC::roc(test$Churn, tree_prob, quiet = TRUE)

    # Random Forest - train on ORIGINAL data (not dummy encoded)
    rf_train_original <- df[index, ]
    rf_test_original <- df[-index, ]

    rf_model <- randomForest(Churn ~ ., data = rf_train_original, importance = TRUE)
    rf_model_stored(rf_model)  # Store the model

    rf_prob <- predict(rf_model, rf_test_original, type = "prob")[,"Yes"]
    rf_pred <- predict(rf_model, rf_test_original)
    rf_cm <- caret::confusionMatrix(rf_pred, rf_test_original$Churn)
    rf_roc <- pROC::roc(rf_test_original$Churn, rf_prob, quiet = TRUE)

    # SVM
    svm_model <- svm(Churn ~ ., data = train, probability = TRUE)
    svm_prob <- attr(predict(svm_model, test_no_churn, probability = TRUE), "probabilities")[,"Yes"]
    svm_pred <- predict(svm_model, test_no_churn)
    svm_cm <- caret::confusionMatrix(svm_pred, test$Churn)
    svm_roc <- pROC::roc(test$Churn, svm_prob, quiet = TRUE)

    get_metrics <- function(cm, roc) {
      c(Accuracy = cm$overall["Accuracy"], Precision = cm$byClass["Precision"], Recall = cm$byClass["Recall"], F1 = cm$byClass["F1"], AUC = auc(roc))
    }

    metrics <- data.frame(
      Model = c("Logistic", "Decision Tree", "Random Forest", "SVM"),
      rbind(
        get_metrics(log_cm, log_roc),
        get_metrics(tree_cm, tree_roc),
        get_metrics(rf_cm, rf_roc),
        get_metrics(svm_cm, svm_roc)
      )
    )

    models_results(list(
      metrics = metrics,
      roc = list(log = log_roc, tree = tree_roc, rf = rf_roc, svm = svm_roc),
      rf_model = rf_model,
      cms = list(log = log_cm, tree = tree_cm, rf = rf_cm, svm = svm_cm)
    ))

    showNotification("Modeling completed successfully!", type = "message")
  })

  output$metrics_table <- DT::renderDataTable({
    req(models_results())
    DT::datatable(models_results()$metrics, options = list(pageLength = 10))
  })

  output$roc_plot <- renderPlot({
    req(models_results())
    par(bg = "#e8f4f8")
    plot(models_results()$roc$log, col = "#4a7c9e", main = "ROC Curves", lwd = 3)
    lines(models_results()$roc$tree, col = "#f26b83", lwd = 3)
    lines(models_results()$roc$rf, col = "#7dd3c0", lwd = 3)
    lines(models_results()$roc$svm, col = "#a8c5e0", lwd = 3)
    legend("bottomright", legend = c("Logistic", "Decision Tree", "Random Forest", "SVM"),
           col = c("#4a7c9e", "#f26b83", "#7dd3c0", "#a8c5e0"), lwd = 3, bg = "#ffffff")
  })

  output$varimp_plot <- renderPlot({
    req(models_results())
    par(bg = "#e8f4f8")
    varImpPlot(models_results()$rf_model, main = "Variable Importance", col = "#4a7c9e", pch = 19)
  })

  output$log_cm <- renderPrint({ req(models_results()); models_results()$cms$log })
  output$tree_cm <- renderPrint({ req(models_results()); models_results()$cms$tree })
  output$rf_cm <- renderPrint({ req(models_results()); models_results()$cms$rf })
  output$svm_cm <- renderPrint({ req(models_results()); models_results()$cms$svm })

  output$compare_metrics <- DT::renderDataTable({
    req(models_results())
    DT::datatable(models_results()$metrics, options = list(pageLength = 10))
  })

  output$auc_barplot <- renderPlot({
    req(models_results())

    # Reshape data for grouped bar chart
    metrics_data <- models_results()$metrics
    metrics_long <- data.frame(
      Model = rep(metrics_data$Model, 4),
      Metric = rep(c("Accuracy", "Precision", "Recall", "F1"), each = nrow(metrics_data)),
      Value = c(metrics_data$Accuracy, metrics_data$Precision, metrics_data$Recall, metrics_data$F1)
    )

    ggplot(metrics_long, aes(x = Model, y = Value, fill = Metric)) +
      geom_bar(stat = "identity", position = "dodge", width = 0.7) +
      scale_fill_manual(values = c(
        "Accuracy" = "#4a7c9e",
        "Precision" = "#7dd3c0",
        "Recall" = "#f26b83",
        "F1" = "#a8c5e0"
      )) +
      labs(title = "Model Performance Comparison - All Metrics",
           y = "Score",
           x = "Model",
           fill = "Metric") +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#e8f4f8", color = NA),
        panel.background = element_rect(fill = "#e8f4f8", color = NA),
        panel.grid.major = element_line(color = "#b8d8e8"),
        panel.grid.minor = element_line(color = "#d0e8f0"),
        legend.background = element_rect(fill = "#ffffff"),
        axis.text.x = element_text(angle = 0, hjust = 0.5),
        text = element_text(size = 12)
      ) +
      ylim(0, 1)
  })

  # PREDICTION - FIXED
  observeEvent(input$predict_churn, {
    req(rf_model_stored())

    tryCatch({
      # Prepare input exactly matching training format
      new_data <- data.frame(
        gender = factor(input$gender, levels = c("Female", "Male")),
        SeniorCitizen = as.numeric(input$SeniorCitizen),
        Partner = factor(input$Partner, levels = c("No", "Yes")),
        Dependents = factor(input$Dependents, levels = c("No", "Yes")),
        tenure = as.numeric(input$tenure),
        PhoneService = factor(input$PhoneService, levels = c("No", "Yes")),
        MultipleLines = factor(gsub(" ", "_", input$MultipleLines), levels = c("No", "No_phone_service", "Yes")),
        InternetService = factor(gsub(" ", "_", input$InternetService), levels = c("DSL", "Fiber_optic", "No")),
        OnlineSecurity = factor(gsub(" ", "_", input$OnlineSecurity), levels = c("No", "No_internet_service", "Yes")),
        OnlineBackup = factor(gsub(" ", "_", input$OnlineBackup), levels = c("No", "No_internet_service", "Yes")),
        DeviceProtection = factor(gsub(" ", "_", input$DeviceProtection), levels = c("No", "No_internet_service", "Yes")),
        TechSupport = factor(gsub(" ", "_", input$TechSupport), levels = c("No", "No_internet_service", "Yes")),
        StreamingTV = factor(gsub(" ", "_", input$StreamingTV), levels = c("No", "No_internet_service", "Yes")),
        StreamingMovies = factor(gsub(" ", "_", input$StreamingMovies), levels = c("No", "No_internet_service", "Yes")),
        Contract = factor(gsub(" ", "_", input$Contract), levels = c("Month-to-month", "One_year", "Two_year")),
        PaperlessBilling = factor(input$PaperlessBilling, levels = c("No", "Yes")),
        PaymentMethod = factor(gsub(" ", "_", input$PaymentMethod), levels = c("Bank_transfer_(automatic)", "Credit_card_(automatic)", "Electronic_check", "Mailed_check")),
        MonthlyCharges = as.numeric(input$MonthlyCharges),
        TotalCharges = as.numeric(input$TotalCharges),
        stringsAsFactors = FALSE
      )

      # Apply same transformations as training data
      internet_vars <- c("OnlineSecurity", "OnlineBackup", "DeviceProtection", "TechSupport", "StreamingTV", "StreamingMovies")
      for (var in internet_vars) {
        levels(new_data[[var]])[levels(new_data[[var]]) == "No_internet_service"] <- "No"
      }
      levels(new_data$MultipleLines)[levels(new_data$MultipleLines) == "No_phone_service"] <- "No"

      # Predict
      pred <- predict(rf_model_stored(), new_data)
      pred_prob <- predict(rf_model_stored(), new_data, type = "prob")

      output$predict_result <- renderPrint({
        cat("=== CHURN PREDICTION ===\n\n")
        cat("Prediction:", as.character(pred), "\n\n")
        cat("Probabilities:\n")
        cat("  No Churn: ", round(pred_prob[1, "No"] * 100, 2), "%\n", sep = "")
        cat("  Churn:    ", round(pred_prob[1, "Yes"] * 100, 2), "%\n", sep = "")
        cat("\n")
        if(as.character(pred) == "Yes") {
          cat("⚠️  WARNING: This customer is likely to churn!\n")
        } else {
          cat("✓  This customer is likely to stay.\n")
        }
      })

    }, error = function(e){
      output$predict_result <- renderPrint({
        cat("Error during prediction:\n")
        cat(e$message, "\n\n")
        cat("Please ensure:\n")
        cat("1. Models have been trained (go to Modeling tab)\n")
        cat("2. All fields are filled correctly\n")
      })
    })
  })
}

shinyApp(ui, server)
