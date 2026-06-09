# Minimalist Email Spam Detection App
# Install required packages if needed:
# install.packages(c("shiny", "caret", "e1071", "ggplot2", "DT", "pROC", "ranger", "xgboost", "kernlab"))

library(shiny)
library(caret)
library(e1071)
library(ggplot2)
library(DT)
library(pROC)

# Define column names for spam dataset (58 columns)
spam_cols <- c(
  paste0("word_freq_", c("make","address","all","3d","our","over","remove","internet",
                         "order","mail","receive","will","people","report","addresses",
                         "free","business","email","you","credit","your","font","000",
                         "money","hp","hpl","george","650","lab","labs","telnet","857",
                         "data","415","85","technology","1999","parts","pm","direct","cs",
                         "meeting","original","project","re","edu","table","conference")),
  paste0("char_freq_", c("semicolon","roundBracket","squareBracket",
                         "exclamationMark","dollarSign","hashtag")),
  "capital_run_length_average","capital_run_length_longest","capital_run_length_total",
  "is_spam"
)

# UI
ui <- fluidPage(
  # Custom CSS for Zen Minimalist Design
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600&display=swap');
      
      * {
        font-family: 'Inter', 'Helvetica Neue', Helvetica, Arial, sans-serif;
      }
      
      body {
        background: linear-gradient(135deg, #faf9f7 0%, #f5f3f0 100%);
        color: #3a3a3a;
        font-weight: 300;
        letter-spacing: 0.3px;
      }
      
      .main-header {
        background: transparent;
        border-bottom: 1px solid #e8e6e1;
        padding: 3rem 0 2rem 0;
        margin-bottom: 3rem;
      }
      
      .app-title {
        font-size: 2.5rem;
        font-weight: 300;
        color: #7a9b8e;
        letter-spacing: -0.5px;
        text-align: center;
        margin: 0;
      }
      
      .app-subtitle {
        font-size: 0.95rem;
        color: #9b9b9b;
        text-align: center;
        font-weight: 300;
        margin-top: 0.5rem;
        letter-spacing: 1px;
      }
      
      .sidebar-panel {
        background: #ffffff;
        border-radius: 20px;
        padding: 2rem;
        box-shadow: 0 2px 20px rgba(0,0,0,0.04);
        border: 1px solid #f0eeea;
      }
      
      .main-content {
        background: #ffffff;
        border-radius: 20px;
        padding: 2.5rem;
        box-shadow: 0 2px 20px rgba(0,0,0,0.04);
        border: 1px solid #f0eeea;
        min-height: 600px;
      }
      
      .section-title {
        font-size: 0.75rem;
        text-transform: uppercase;
        letter-spacing: 2px;
        color: #7a9b8e;
        font-weight: 500;
        margin-bottom: 1.5rem;
        border-bottom: 1px solid #e8e6e1;
        padding-bottom: 0.75rem;
      }
      
      .form-group {
        margin-bottom: 2rem;
      }
      
      .form-group label {
        font-size: 0.85rem;
        color: #6b6b6b;
        font-weight: 400;
        margin-bottom: 0.75rem;
        letter-spacing: 0.3px;
      }
      
      .form-control {
        border: 1px solid #e8e6e1;
        border-radius: 12px;
        padding: 0.75rem 1rem;
        font-size: 0.9rem;
        transition: all 0.3s ease;
        background: #fafafa;
      }
      
      .form-control:focus {
        border-color: #7a9b8e;
        box-shadow: 0 0 0 3px rgba(122, 155, 142, 0.1);
        background: #ffffff;
        outline: none;
      }
      
      .btn {
        border-radius: 12px;
        padding: 0.85rem 2rem;
        font-size: 0.9rem;
        font-weight: 400;
        letter-spacing: 0.5px;
        transition: all 0.3s ease;
        border: none;
      }
      
      .btn-primary {
        background: linear-gradient(135deg, #7a9b8e 0%, #6a8a7e 100%);
        color: #ffffff;
        box-shadow: 0 4px 15px rgba(122, 155, 142, 0.2);
      }
      
      .btn-primary:hover {
        background: linear-gradient(135deg, #6a8a7e 0%, #5a7a6e 100%);
        transform: translateY(-2px);
        box-shadow: 0 6px 20px rgba(122, 155, 142, 0.3);
      }
      
      .btn-success {
        background: linear-gradient(135deg, #8baa9d 0%, #7a9b8e 100%);
        color: #ffffff;
        box-shadow: 0 4px 15px rgba(139, 170, 157, 0.2);
      }
      
      .btn-success:hover {
        background: linear-gradient(135deg, #7a9b8e 0%, #6a8a7e 100%);
        transform: translateY(-2px);
        box-shadow: 0 6px 20px rgba(139, 170, 157, 0.3);
      }
      
      .btn-block {
        width: 100%;
        margin-bottom: 1rem;
      }
      
      #download_model {
        background: #f5f3f0;
        color: #6b6b6b;
        border: 1px solid #e8e6e1;
        box-shadow: none;
      }
      
      #download_model:hover {
        background: #eae8e3;
        color: #3a3a3a;
      }
      
      hr {
        border: none;
        height: 1px;
        background: #e8e6e1;
        margin: 2rem 0;
      }
      
      .nav-tabs {
        border-bottom: 1px solid #e8e6e1;
        margin-bottom: 2rem;
      }
      
      .nav-tabs > li > a {
        color: #9b9b9b;
        border: none;
        border-radius: 12px 12px 0 0;
        padding: 1rem 1.5rem;
        font-weight: 400;
        font-size: 0.9rem;
        transition: all 0.3s ease;
        letter-spacing: 0.3px;
      }
      
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: #7a9b8e;
        background: transparent;
        border: none;
        border-bottom: 2px solid #7a9b8e;
        font-weight: 500;
      }
      
      .nav-tabs > li > a:hover {
        background: #fafafa;
        border: none;
        color: #6b6b6b;
      }
      
      .tab-content {
        padding: 1rem 0;
      }
      
      .tab-content h3, .tab-content h4 {
        font-weight: 400;
        color: #3a3a3a;
        letter-spacing: -0.3px;
        margin-bottom: 1.5rem;
      }
      
      .tab-content h3 {
        font-size: 1.5rem;
      }
      
      .tab-content h4 {
        font-size: 1.1rem;
        color: #6b6b6b;
      }
      
      .tab-content p {
        color: #9b9b9b;
        line-height: 1.8;
        font-size: 0.95rem;
      }
      
      .dataTables_wrapper {
        border-radius: 12px;
        overflow: hidden;
      }
      
      table.dataTable {
        border: 1px solid #e8e6e1 !important;
      }
      
      table.dataTable thead {
        background: #fafafa;
      }
      
      table.dataTable thead th {
        color: #6b6b6b;
        font-weight: 500;
        font-size: 0.85rem;
        text-transform: uppercase;
        letter-spacing: 1px;
        border-bottom: 1px solid #e8e6e1 !important;
      }
      
      table.dataTable tbody tr {
        transition: all 0.2s ease;
      }
      
      table.dataTable tbody tr:hover {
        background: #fafafa;
      }
      
      table.dataTable tbody td {
        color: #6b6b6b;
        font-size: 0.9rem;
        padding: 1rem 0.75rem;
      }
      
      .shiny-output-error {
        color: #d88b8b;
        background: #fdf5f5;
        border-radius: 12px;
        padding: 1rem;
        border-left: 3px solid #d88b8b;
      }
      
      .shiny-notification {
        background: #ffffff;
        border-radius: 12px;
        box-shadow: 0 4px 20px rgba(0,0,0,0.1);
        border: 1px solid #e8e6e1;
        padding: 1rem 1.5rem;
        font-size: 0.9rem;
        color: #6b6b6b;
      }
      
      #model_status {
        background: #fafafa;
        border-radius: 12px;
        padding: 1rem;
        text-align: center;
        font-size: 0.9rem;
        color: #6b6b6b;
        border: 1px solid #e8e6e1;
        margin-top: 1rem;
      }
      
      .progress {
        height: 6px;
        border-radius: 10px;
        background: #f5f3f0;
        overflow: hidden;
      }
      
      .progress-bar {
        background: linear-gradient(90deg, #7a9b8e 0%, #8baa9d 100%);
      }
      
      .alert {
        border-radius: 12px;
        border: 1px solid #e8e6e1;
        padding: 1.5rem;
        margin: 2rem 0;
        background: #fafafa;
      }
      
      .alert h3 {
        color: #7a9b8e;
        font-weight: 400;
        margin-bottom: 0.5rem;
      }
      
      .checkbox label {
        font-weight: 300;
        color: #6b6b6b;
      }
      
      .irs--shiny {
        margin-top: 2rem;
      }
      
      .irs--shiny .irs-bar {
        background: linear-gradient(90deg, #7a9b8e 0%, #8baa9d 100%);
      }
      
      .irs--shiny .irs-handle {
        background: #ffffff;
        border: 2px solid #7a9b8e;
        box-shadow: 0 2px 8px rgba(122, 155, 142, 0.2);
      }
      
      .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single {
        background: #7a9b8e;
        border-radius: 8px;
      }
      
      pre, code {
        background: #fafafa;
        border: 1px solid #e8e6e1;
        border-radius: 12px;
        padding: 1.5rem;
        font-size: 0.85rem;
        color: #6b6b6b;
        line-height: 1.6;
      }
      
      .plot-container {
        background: #ffffff;
        border-radius: 12px;
        padding: 1rem;
        margin: 1rem 0;
        border: 1px solid #f0eeea;
      }
      
      .stats-card {
        background: linear-gradient(135deg, #fafafa 0%, #f5f3f0 100%);
        border-radius: 16px;
        padding: 1.5rem;
        margin: 1rem 0;
        border: 1px solid #e8e6e1;
        text-align: center;
        transition: all 0.3s ease;
      }
      
      .stats-card:hover {
        transform: translateY(-4px);
        box-shadow: 0 8px 25px rgba(0,0,0,0.06);
      }
      
      .stats-number {
        font-size: 2rem;
        font-weight: 300;
        color: #7a9b8e;
        margin: 0.5rem 0;
      }
      
      .stats-label {
        font-size: 0.8rem;
        text-transform: uppercase;
        letter-spacing: 1.5px;
        color: #9b9b9b;
        font-weight: 400;
      }
    "))
  ),
  
  div(class = "main-header",
    h1(class = "app-title", "Email Spam Detection"),
    div(class = "app-subtitle", "INTELLIGENT • MINIMAL • PRECISE")
  ),
  
  fluidRow(
    column(3,
      div(class = "sidebar-panel",
        div(class = "section-title", "Load Data"),
        fileInput("file", label = NULL, 
                  accept = ".csv",
                  placeholder = "Choose CSV file",
                  buttonLabel = "Browse"),
        checkboxInput("header", "File has header row", FALSE),
        
        hr(),
        
        div(class = "section-title", "Train Model"),
        selectInput("model_method", "Algorithm",
                    choices = c("Naive Bayes" = "nb",
                                "Logistic Regression" = "glm",
                                "Random Forest" = "ranger",
                                "SVM (Radial)" = "svmRadial",
                                "XGBoost" = "xgbTree"),
                    selected = "ranger"),
        sliderInput("train_split", "Training split", 
                    min = 60, max = 90, value = 70, step = 5,
                    post = "%"),
        actionButton("train_btn", "Train Model", 
                     class = "btn-primary btn-block"),
        
        hr(),
        
        div(class = "section-title", "Status"),
        textOutput("model_status"),
        
        hr(),
        
        downloadButton("download_model", "Download Model", 
                       class = "btn-block")
      )
    ),
    
    column(9,
      div(class = "main-content",
        tabsetPanel(
          # Tab 1: Dashboard
          tabPanel("📊 Dashboard",
                   br(),
                   conditionalPanel(
                     condition = "output.model_status == '❌ No model trained yet'",
                     div(class = "alert",
                         h3("Welcome! Get Started"),
                         p("Upload your email spam dataset and train a model to see analytics.")
                     )
                   ),
                   conditionalPanel(
                     condition = "output.model_status == '✅ Model ready'",
                     # Key Metrics Cards
                     fluidRow(
                       column(3,
                              div(class = "stats-card",
                                  div(class = "stats-label", "Accuracy"),
                                  div(class = "stats-number", textOutput("metric_accuracy"))
                              )
                       ),
                       column(3,
                              div(class = "stats-card",
                                  div(class = "stats-label", "Precision"),
                                  div(class = "stats-number", textOutput("metric_precision"))
                              )
                       ),
                       column(3,
                              div(class = "stats-card",
                                  div(class = "stats-label", "Recall"),
                                  div(class = "stats-number", textOutput("metric_recall"))
                              )
                       ),
                       column(3,
                              div(class = "stats-card",
                                  div(class = "stats-label", "F1 Score"),
                                  div(class = "stats-number", textOutput("metric_f1"))
                              )
                       )
                     ),
                     br(),
                     fluidRow(
                       column(6,
                              div(class = "plot-container",
                                  h4(style = "text-align: center; color: #7a9b8e;", "Classification Results"),
                                  plotOutput("confusion_heatmap", height = "320px")
                              )
                       ),
                       column(6,
                              div(class = "plot-container",
                                  h4(style = "text-align: center; color: #7a9b8e;", "Data Distribution"),
                                  plotOutput("data_distribution", height = "320px")
                              )
                       )
                     ),
                     br(),
                     fluidRow(
                       column(6,
                              div(class = "plot-container",
                                  h4(style = "text-align: center; color: #7a9b8e;", "ROC Curve"),
                                  plotOutput("roc_plot", height = "280px")
                              )
                       ),
                       column(6,
                              div(class = "plot-container",
                                  h4(style = "text-align: center; color: #7a9b8e;", "Variable Importance"),
                                  plotOutput("var_importance", height = "280px")
                              )
                       )
                     ),
                     br(),
                     fluidRow(
                       column(6,
                              div(class = "plot-container",
                                  h4(style = "text-align: center; color: #7a9b8e;", "Top Spam Keywords"),
                                  plotOutput("spam_words_plot", height = "300px")
                              )
                       ),
                       column(6,
                              div(class = "plot-container",
                                  h4(style = "text-align: center; color: #7a9b8e;", "Special Characters Analysis"),
                                  plotOutput("char_freq_plot", height = "300px")
                              )
                       )
                     ),
                     br(),
                     div(class = "plot-container",
                         h4(style = "text-align: center; color: #7a9b8e;", "Model Performance Comparison"),
                         plotOutput("performance_metrics_plot", height = "280px")
                     )
                   )
          ),
          
          # Tab 2: Test Email
          tabPanel("✉️ Test Email",
                   br(),
                   conditionalPanel(
                     condition = "output.model_status == '❌ No model trained yet'",
                     div(class = "alert",
                         h3("Train your model first"),
                         p("Upload a dataset and train the model to test predictions.")
                     )
                   ),
                   conditionalPanel(
                     condition = "output.model_status == '✅ Model ready'",
                     div(style = "max-width: 700px; margin: 0 auto;",
                         div(class = "plot-container",
                             h4(style = "text-align: center; color: #7a9b8e;", "Test Email Classification"),
                             br(),
                             fluidRow(
                               column(8,
                                      numericInput("row_num", "Select Email Number:", 
                                                   value = 1, min = 1, width = "100%")
                               ),
                               column(4,
                                      br(),
                                      actionButton("predict_btn", "🔍 Analyze", 
                                                   class = "btn-success btn-block")
                               )
                             ),
                             br(),
                             uiOutput("prediction_display")
                         ),
                         br(),
                         div(class = "plot-container",
                             h4(style = "text-align: center; color: #7a9b8e;", "Feature Analysis"),
                             plotOutput("feature_analysis", height = "250px")
                         )
                     )
                   )
          ),
          
          # Tab 3: Data Info
          tabPanel("📋 Data Info",
                   br(),
                   conditionalPanel(
                     condition = "output.data_loaded == 'no'",
                     div(class = "alert",
                         h3("No Data Loaded"),
                         p("Please upload a CSV file to view data information.")
                     )
                   ),
                   conditionalPanel(
                     condition = "output.data_loaded == 'yes'",
                     fluidRow(
                       column(4,
                              div(class = "stats-card",
                                  div(class = "stats-label", "Total Emails"),
                                  div(class = "stats-number", textOutput("total_emails"))
                              )
                       ),
                       column(4,
                              div(class = "stats-card",
                                  div(class = "stats-label", "Spam Emails"),
                                  div(class = "stats-number", textOutput("spam_count"))
                              )
                       ),
                       column(4,
                              div(class = "stats-card",
                                  div(class = "stats-label", "Spam Rate"),
                                  div(class = "stats-number", textOutput("spam_rate"))
                              )
                       )
                     ),
                     br(),
                     h4("Dataset Preview (First 50 rows)"),
                     DTOutput("data_table")
                   )
          )
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Reactive values
  data <- reactiveVal(NULL)
  model <- reactiveVal(NULL)
  train_data <- reactiveVal(NULL)
  test_data <- reactiveVal(NULL)
  predictions <- reactiveVal(NULL)
  conf_matrix <- reactiveVal(NULL)
  roc_obj <- reactiveVal(NULL)
  var_imp <- reactiveVal(NULL)
  
  # Load data
  observeEvent(input$file, {
    req(input$file)
    
    df <- read.csv(input$file$datapath, header = input$header)
    
    if(ncol(df) != 58) {
      showNotification("Error: File must have 58 columns!", type = "error")
      return()
    }
    
    colnames(df) <- spam_cols
    df$is_spam <- factor(df$is_spam, levels = c(0, 1), 
                         labels = c("Not Spam", "Spam"))
    
    data(df)
    updateNumericInput(session, "row_num", max = nrow(df))
    showNotification("Data loaded successfully!", type = "message")
  })
  
  # Data Info Tab Outputs
  output$data_loaded <- renderText({
    if(is.null(data())) {
      "no"
    } else {
      "yes"
    }
  })
  outputOptions(output, "data_loaded", suspendWhenHidden = FALSE)
  
  output$total_emails <- renderText({
    req(data())
    format(nrow(data()), big.mark = ",")
  })
  
  output$spam_count <- renderText({
    req(data())
    format(sum(data()$is_spam == "Spam"), big.mark = ",")
  })
  
  output$spam_rate <- renderText({
    req(data())
    paste0(round(sum(data()$is_spam == "Spam") / nrow(data()) * 100, 1), "%")
  })
  
  output$data_table <- renderDT({
    req(data())
    datatable(head(data(), 50), 
              options = list(scrollX = TRUE, pageLength = 10, dom = 'tip'),
              rownames = FALSE)
  })
  
  # Train model
  observeEvent(input$train_btn, {
    req(data())
    
    showNotification("Training model... Please wait.", duration = NULL, id = "train_msg")
    
    df <- data()
    set.seed(123)
    
    tryCatch({
      # Split data
      train_idx <- createDataPartition(df$is_spam, p = input$train_split/100, list = FALSE)
      train_df <- df[train_idx, ]
      test_df <- df[-train_idx, ]
      
      # Train model - Simple Naive Bayes (fastest and most reliable)
      trained_model <- naiveBayes(is_spam ~ ., data = train_df)
      
      # Make predictions
      preds_class <- predict(trained_model, test_df)
      preds_prob <- predict(trained_model, test_df, type = "raw")
      preds_prob_df <- data.frame(
        "Not Spam" = preds_prob[, 1],
        "Spam" = preds_prob[, 2],
        check.names = FALSE
      )
      
      # Confusion matrix
      cm <- confusionMatrix(preds_class, test_df$is_spam, positive = "Spam")
      
      # ROC curve
      roc_result <- tryCatch({
        roc(response = test_df$is_spam, predictor = preds_prob_df$Spam, 
            levels = c("Not Spam", "Spam"))
      }, error = function(e) NULL)
      
      # Variable importance not available for Naive Bayes
      imp <- NULL
      
      # Save results
      model(trained_model)
      train_data(train_df)
      test_data(test_df)
      predictions(preds_class)
      conf_matrix(cm)
      roc_obj(roc_result)
      var_imp(imp)
      
      removeNotification(id = "train_msg")
      showNotification("✓ Model trained successfully!", type = "message", duration = 3)
      
    }, error = function(e) {
      removeNotification(id = "train_msg")
      showNotification(paste("Training failed:", e$message), type = "error", duration = 10)
    })
  })
  
  output$model_status <- renderText({
    if(is.null(model())) {
      "❌ No model trained yet"
    } else {
      "✅ Model ready"
    }
  })
  outputOptions(output, "model_status", suspendWhenHidden = FALSE)
  
  # Dashboard Metric Outputs
  output$metric_accuracy <- renderText({
    req(conf_matrix())
    paste0(round(conf_matrix()$overall["Accuracy"] * 100, 1), "%")
  })
  
  output$metric_precision <- renderText({
    req(conf_matrix())
    paste0(round(conf_matrix()$byClass["Pos Pred Value"] * 100, 1), "%")
  })
  
  output$metric_recall <- renderText({
    req(conf_matrix())
    paste0(round(conf_matrix()$byClass["Sensitivity"] * 100, 1), "%")
  })
  
  output$metric_f1 <- renderText({
    req(conf_matrix())
    paste0(round(conf_matrix()$byClass["F1"] * 100, 1), "%")
  })
  
  # Confusion Matrix Heatmap
  output$confusion_heatmap <- renderPlot({
    req(conf_matrix())
    cm <- conf_matrix()
    cm_df <- as.data.frame(cm$table)
    
    ggplot(cm_df, aes(x = Prediction, y = Reference, fill = Freq)) +
      geom_tile(color = "white", size = 2) +
      geom_text(aes(label = Freq), size = 14, fontface = "bold", color = "#ffffff") +
      scale_fill_gradient(low = "#7a9b8e", high = "#4a6b5e") +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "none",
        panel.grid = element_blank(),
        axis.title = element_text(face = "bold", color = "#6b6b6b"),
        axis.text = element_text(size = 11, color = "#6b6b6b")
      ) +
      labs(x = "Predicted", y = "Actual")
  }, bg = "transparent")
  
  # Data Distribution
  output$data_distribution <- renderPlot({
    req(data())
    df <- data()
    counts <- table(df$is_spam)
    
    plot_df <- data.frame(
      Category = names(counts),
      Count = as.numeric(counts)
    )
    
    ggplot(plot_df, aes(x = Category, y = Count, fill = Category)) +
      geom_bar(stat = "identity", width = 0.6) +
      geom_text(aes(label = Count), vjust = -0.5, size = 6, fontface = "bold", color = "#6b6b6b") +
      scale_fill_manual(values = c("Not Spam" = "#7a9b8e", "Spam" = "#c9ad8f")) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        axis.title.x = element_blank(),
        axis.text = element_text(size = 11, color = "#6b6b6b")
      ) +
      labs(y = "Number of Emails")
  }, bg = "transparent")
  
  # ROC Curve
  output$roc_plot <- renderPlot({
    req(roc_obj())
    roc_data <- roc_obj()
    
    if(is.null(roc_data)) {
      plot.new()
      text(0.5, 0.5, "ROC curve not available", cex = 1.5, col = "#9b9b9b")
      return()
    }
    
    auc_val <- auc(roc_data)
    
    plot(roc_data, col = "#7a9b8e", lwd = 3, 
         main = paste0("AUC = ", round(auc_val, 3)),
         cex.main = 1.2, col.main = "#6b6b6b")
    abline(a = 0, b = 1, lty = 2, col = "#c9ad8f", lwd = 2)
    
  }, bg = "transparent")
  
  # Variable Importance
  output$var_importance <- renderPlot({
    req(var_imp())
    imp_data <- var_imp()
    
    if(is.null(imp_data)) {
      plot.new()
      text(0.5, 0.5, "Variable importance\nnot available for this model", cex = 1.3, col = "#9b9b9b")
      return()
    }
    
    # Extract top 10 variables
    imp_df <- as.data.frame(imp_data$importance)
    imp_df$Variable <- rownames(imp_df)
    colnames(imp_df)[1] <- "Importance"
    imp_df <- imp_df[order(-imp_df$Importance), ]
    imp_df <- head(imp_df, 10)
    imp_df$Variable <- factor(imp_df$Variable, levels = rev(imp_df$Variable))
    
    ggplot(imp_df, aes(x = Variable, y = Importance, fill = Importance)) +
      geom_bar(stat = "identity") +
      coord_flip() +
      scale_fill_gradient(low = "#c9ad8f", high = "#7a9b8e") +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "none",
        panel.grid.major.y = element_blank(),
        axis.title.y = element_blank(),
        axis.text = element_text(size = 10, color = "#6b6b6b")
      ) +
      labs(y = "Importance Score")
  }, bg = "transparent")
  
  # Top Spam Keywords Plot
  output$spam_words_plot <- renderPlot({
    req(data())
    df <- data()
    word_cols <- grep("^word_freq_", names(df), value = TRUE)
    
    spam_means <- colMeans(df[df$is_spam == "Spam", word_cols])
    not_spam_means <- colMeans(df[df$is_spam == "Not Spam", word_cols])
    
    # Calculate difference (spam - not spam)
    diff <- spam_means - not_spam_means
    top_10 <- sort(diff, decreasing = TRUE)[1:10]
    
    plot_df <- data.frame(
      Word = gsub("word_freq_", "", names(top_10)),
      Spam = spam_means[names(top_10)],
      NotSpam = not_spam_means[names(top_10)]
    )
    plot_df$Word <- factor(plot_df$Word, levels = rev(plot_df$Word))
    
    # Reshape for grouped bar chart
    plot_df_long <- data.frame(
      Word = rep(plot_df$Word, 2),
      Frequency = c(plot_df$Spam, plot_df$NotSpam),
      Type = factor(rep(c("Spam", "Not Spam"), each = nrow(plot_df)))
    )
    
    ggplot(plot_df_long, aes(x = Word, y = Frequency, fill = Type)) +
      geom_bar(stat = "identity", position = "dodge") +
      coord_flip() +
      scale_fill_manual(values = c("Spam" = "#d88b8b", "Not Spam" = "#7a9b8e")) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "top",
        legend.title = element_blank(),
        panel.grid.major.y = element_blank(),
        axis.title.y = element_blank(),
        axis.text = element_text(size = 10, color = "#6b6b6b")
      ) +
      labs(y = "Average Frequency")
  }, bg = "transparent")
  
  # Special Characters Frequency Plot
  output$char_freq_plot <- renderPlot({
    req(data())
    df <- data()
    char_cols <- grep("^char_freq_", names(df), value = TRUE)
    
    spam_means <- colMeans(df[df$is_spam == "Spam", char_cols])
    not_spam_means <- colMeans(df[df$is_spam == "Not Spam", char_cols])
    
    plot_df <- data.frame(
      Char = gsub("char_freq_", "", names(spam_means)),
      Spam = spam_means,
      NotSpam = not_spam_means
    )
    
    # Reshape for grouped bar chart
    plot_df_long <- data.frame(
      Char = rep(plot_df$Char, 2),
      Frequency = c(plot_df$Spam, plot_df$NotSpam),
      Type = factor(rep(c("Spam", "Not Spam"), each = nrow(plot_df)))
    )
    
    ggplot(plot_df_long, aes(x = Char, y = Frequency, fill = Type)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("Spam" = "#d88b8b", "Not Spam" = "#7a9b8e")) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "top",
        legend.title = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text = element_text(size = 10, color = "#6b6b6b"),
        axis.text.x = element_text(angle = 45, hjust = 1)
      ) +
      labs(x = "Character", y = "Average Frequency")
  }, bg = "transparent")
  
  # Performance Metrics Comparison Plot
  output$performance_metrics_plot <- renderPlot({
    req(conf_matrix())
    cm <- conf_matrix()
    
    metrics_df <- data.frame(
      Metric = c("Accuracy", "Precision", "Recall", "F1 Score", "Specificity"),
      Value = c(
        cm$overall["Accuracy"],
        cm$byClass["Pos Pred Value"],
        cm$byClass["Sensitivity"],
        cm$byClass["F1"],
        cm$byClass["Specificity"]
      )
    )
    
    ggplot(metrics_df, aes(x = Metric, y = Value, fill = Metric)) +
      geom_bar(stat = "identity", width = 0.7) +
      geom_text(aes(label = paste0(round(Value * 100, 1), "%")), 
                vjust = -0.5, size = 5, fontface = "bold", color = "#6b6b6b") +
      scale_fill_brewer(palette = "Set3") +
      ylim(0, 1.1) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        axis.title.x = element_blank(),
        axis.text = element_text(size = 11, color = "#6b6b6b")
      ) +
      labs(y = "Score")
  }, bg = "transparent")
  
  # Prediction Tab Outputs
  test_row_data <- reactiveVal(NULL)
  
  output$prediction_display <- renderUI({
    "Click 'Analyze' to classify an email."
  })
  
  output$feature_analysis <- renderPlot({
    NULL
  })
  
  # Prediction
  observeEvent(input$predict_btn, {
    req(model(), data())
    
    df <- data()
    row_idx <- input$row_num
    
    if(row_idx < 1 || row_idx > nrow(df)) {
      showNotification("Invalid email number!", type = "error")
      output$prediction_display <- renderUI({
        div(style = "text-align: center; padding: 2rem;",
            h3(style = "color: #d88b8b;", "❌ Invalid Email Number"),
            p(paste("Please select a number between 1 and", nrow(df)))
        )
      })
      return()
    }
    
    test_row <- df[row_idx, -ncol(df)]
    actual <- df[row_idx, ncol(df)]
    
    prediction <- predict(model(), test_row)
    is_correct <- prediction == actual
    
    # Store for feature plot
    test_row_data(test_row)
    
    output$prediction_display <- renderUI({
      div(style = "text-align: center; padding: 2rem;",
          div(style = "font-size: 4rem; margin-bottom: 1rem;",
              if(prediction == "Spam") "⚠️" else "✅"
          ),
          h3(style = paste0("color: ", if(prediction == "Spam") "#d88b8b" else "#7a9b8e", "; margin-bottom: 1rem;"),
             paste("Prediction:", as.character(prediction))
          ),
          p(style = "color: #9b9b9b; font-size: 1.1rem;",
            paste("Actual:", as.character(actual))
          ),
          br(),
          div(style = paste0("display: inline-block; padding: 0.5rem 2rem; border-radius: 12px; background: ",
                            if(is_correct) "#e8f5e9" else "#ffebee", "; color: ",
                            if(is_correct) "#4caf50" else "#f44336", "; font-weight: 500;"),
              if(is_correct) "✓ Correct Classification" else "✗ Incorrect Classification"
          )
      )
    })
    
    # Feature analysis plot
    output$feature_analysis <- renderPlot({
      req(test_row_data())
      
      # Get top features
      word_cols <- grep("^word_freq_", names(test_row_data()), value = TRUE)
      word_values <- as.numeric(test_row_data()[word_cols])
      names(word_values) <- gsub("word_freq_", "", word_cols)
      
      # Get top 8 non-zero values
      non_zero <- word_values[word_values > 0]
      if(length(non_zero) == 0) {
        # If no word frequencies, show message
        plot.new()
        text(0.5, 0.5, "No significant word features found", cex = 1.5, col = "#9b9b9b")
      } else {
        top_features <- sort(non_zero, decreasing = TRUE)[1:min(8, length(non_zero))]
        
        plot_df <- data.frame(
          Word = names(top_features),
          Frequency = as.numeric(top_features)
        )
        plot_df$Word <- factor(plot_df$Word, levels = rev(plot_df$Word))
        
        ggplot(plot_df, aes(x = Word, y = Frequency, fill = Frequency)) +
          geom_bar(stat = "identity") +
          coord_flip() +
          scale_fill_gradient(low = "#c9ad8f", high = "#8b6d4f") +
          theme_minimal(base_size = 12) +
          theme(
            legend.position = "none",
            panel.grid.major.y = element_blank(),
            axis.title.y = element_blank(),
            axis.text = element_text(size = 10, color = "#6b6b6b")
          ) +
          labs(y = "Frequency in Email")
      }
    }, bg = "transparent")
  })
  
  # Download model
  output$download_model <- downloadHandler(
    filename = function() {
      paste0("spam_model_", Sys.Date(), ".rds")
    },
    content = function(file) {
      req(model())
      saveRDS(model(), file)
    }
  )
}

# Run the app
if(interactive()) {
  shinyApp(ui = ui, server = server)
}
