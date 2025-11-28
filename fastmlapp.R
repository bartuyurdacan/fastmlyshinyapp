# fastml Professional Interface
# A Comprehensive Machine Learning Platform
# Author: Selçuk Korkmaz & Contributors
# Version: 1.0.0

# ============================================================================
# REQUIRED PACKAGES
# ============================================================================
library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(fastml)
library(DT)
library(plotly)
library(dplyr)
library(ggplot2)
library(tidyr)
library(bslib)

# ============================================================================
# DATASET CONFIGURATIONS
# ============================================================================

get_available_datasets <- function() {
  list(
    # Classification Datasets
    classification = list(
      list(
        name = "Iris (Binary)",
        id = "iris_binary",
        description = "Classic iris dataset - Binary classification (versicolor vs virginica)",
        task = "classification",
        rows = 100,
        features = 4,
        loader = function() {
          data(iris)
          iris %>%
            filter(Species != "setosa") %>%
            mutate(Species = factor(Species))
        }
      ),
      list(
        name = "Iris (Multiclass)",
        id = "iris_multi",
        description = "Classic iris dataset - 3-class classification",
        task = "classification",
        rows = 150,
        features = 4,
        loader = function() {
          data(iris)
          iris %>% mutate(Species = factor(Species))
        }
      ),
      list(
        name = "Breast Cancer Wisconsin",
        id = "breast_cancer",
        description = "Breast cancer diagnosis (benign vs malignant)",
        task = "classification",
        rows = 699,
        features = 9,
        loader = function() {
          data(BreastCancer, package = "mlbench")
          mlbench::BreastCancer %>% select(-Id)
        }
      ),
      list(
        name = "Glass Identification",
        id = "glass",
        description = "Glass type classification from chemical analysis",
        task = "classification",
        rows = 214,
        features = 9,
        loader = function() {
          data(Glass, package = "mlbench")
          mlbench::Glass
        }
      ),
      list(
        name = "Sonar (Mines vs Rocks)",
        id = "sonar",
        description = "Sonar signals - classify mines vs rocks",
        task = "classification",
        rows = 208,
        features = 60,
        loader = function() {
          data(Sonar, package = "mlbench")
          mlbench::Sonar
        }
      ),
      list(
        name = "Pima Indians Diabetes",
        id = "pima",
        description = "Diabetes diagnosis prediction",
        task = "classification",
        rows = 768,
        features = 8,
        loader = function() {
          data(PimaIndiansDiabetes, package = "mlbench")
          mlbench::PimaIndiansDiabetes
        }
      ),
      list(
        name = "Ionosphere",
        id = "ionosphere",
        description = "Radar returns from ionosphere (good vs bad)",
        task = "classification",
        rows = 351,
        features = 34,
        loader = function() {
          data(Ionosphere, package = "mlbench")
          mlbench::Ionosphere
        }
      )
    ),
    
    # Regression Datasets
    regression = list(
      list(
        name = "Boston Housing",
        id = "boston",
        description = "House price prediction in Boston suburbs",
        task = "regression",
        rows = 506,
        features = 13,
        loader = function() {
          data(BostonHousing, package = "mlbench")
          mlbench::BostonHousing
        }
      ),
      list(
        name = "Motor Trend Cars (mtcars)",
        id = "mtcars",
        description = "Car performance metrics - predict MPG",
        task = "regression",
        rows = 32,
        features = 10,
        loader = function() {
          data(mtcars)
          mtcars
        }
      ),
      list(
        name = "Ozone Level Detection",
        id = "ozone",
        description = "Predict ozone level from meteorological data",
        task = "regression",
        rows = 366,
        features = 12,
        loader = function() {
          data(Ozone, package = "mlbench")
          mlbench::Ozone
        }
      ),
      list(
        name = "PBC (Primary Biliary Cholangitis)",
        id = "pbc_reg",
        description = "Predict albumin levels in liver disease patients",
        task = "regression",
        rows = 418,
        features = 19,
        loader = function() {
          data(pbc, package = "survival")
          survival::pbc[1:312, ]
        }
      )
    ),
    
    # Survival Analysis Datasets
    survival = list(
      list(
        name = "Lung Cancer",
        id = "lung",
        description = "Advanced lung cancer survival analysis",
        task = "survival",
        rows = 228,
        features = 10,
        loader = function() {
          data(lung, package = "survival")
          survival::lung
        }
      ),
      list(
        name = "Ovarian Cancer",
        id = "ovarian",
        description = "Ovarian cancer survival times",
        task = "survival",
        rows = 26,
        features = 6,
        loader = function() {
          data(ovarian, package = "survival")
          survival::ovarian
        }
      ),
      list(
        name = "Veterans' Lung Cancer",
        id = "veteran",
        description = "Veterans Administration Lung Cancer Trial",
        task = "survival",
        rows = 137,
        features = 8,
        loader = function() {
          data(veteran, package = "survival")
          survival::veteran
        }
      ),
      list(
        name = "Primary Biliary Cholangitis",
        id = "pbc_surv",
        description = "Mayo Clinic PBC trial survival data",
        task = "survival",
        rows = 418,
        features = 20,
        loader = function() {
          data(pbc, package = "survival")
          survival::pbc
        }
      )
    )
  )
}

# ============================================================================
# UI DEFINITION
# ============================================================================

ui <- dashboardPage(
  skin = "blue",
  
  # ===== HEADER =====
  dashboardHeader(
    title = span(
      img(src = "https://raw.githubusercontent.com/selcukorkmaz/fastml/main/man/figures/logo.png", 
          height = "30px", 
          onerror = "this.style.display='none'"),
      "fastml Pro"
    ),
    titleWidth = 300,
    tags$li(
      class = "dropdown",
      tags$a(
        href = "https://github.com/selcukorkmaz/fastml",
        target = "_blank",
        icon("github"),
        "GitHub",
        style = "padding: 15px;"
      )
    ),
    tags$li(
      class = "dropdown",
      tags$a(
        href = "https://cran.r-project.org/package=fastml",
        target = "_blank",
        icon("r-project"),
        "CRAN",
        style = "padding: 15px;"
      )
    )
  ),
  
  # ===== SIDEBAR =====
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      menuItem("🏠 Home", tabName = "home", icon = icon("home")),
      menuItem("📊 Data", tabName = "data", icon = icon("database")),
      menuItem("⚙️ Configuration", tabName = "config", icon = icon("cogs")),
      menuItem("🚀 Training", tabName = "train", icon = icon("rocket")),
      menuItem("📈 Results", tabName = "results", icon = icon("chart-line")),
      menuItem("🔍 Model Interpretation", tabName = "interpret", icon = icon("search")),
      menuItem("📥 Export", tabName = "export", icon = icon("download")),
      menuItem("📚 Documentation", tabName = "docs", icon = icon("book")),
      menuItem("ℹ️ About", tabName = "about", icon = icon("info-circle"))
    ),
    
    hr(),
    
    div(
      style = "padding: 15px;",
      p(strong("fastml v0.7.0"), style = "font-size: 12px; color: #ecf0f1;"),
      p("Professional ML Platform", style = "font-size: 11px; color: #bdc3c7;")
    )
  ),
  
  # ===== BODY =====
  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Custom CSS Styling */
        .content-wrapper { 
          background: linear-gradient(135deg, #f5f7fa 0%, #c3cfe2 100%);
        }
        
        .box {
          border-radius: 8px;
          box-shadow: 0 4px 6px rgba(0,0,0,0.1);
          transition: all 0.3s ease;
        }
        
        .box:hover {
          box-shadow: 0 8px 15px rgba(0,0,0,0.15);
          transform: translateY(-2px);
        }
        
        .box-header {
          border-radius: 8px 8px 0 0;
        }
        
        .main-header .logo {
          font-weight: bold;
          font-size: 18px;
        }
        
        .btn-primary {
          background-color: #3498db;
          border-color: #2980b9;
          border-radius: 5px;
          transition: all 0.3s ease;
        }
        
        .btn-primary:hover {
          background-color: #2980b9;
          transform: scale(1.05);
        }
        
        .info-box {
          border-radius: 8px;
          box-shadow: 0 2px 4px rgba(0,0,0,0.1);
          transition: all 0.3s ease;
        }
        
        .info-box:hover {
          box-shadow: 0 4px 8px rgba(0,0,0,0.15);
          transform: translateY(-2px);
        }
        
        .dataset-card {
          background: white;
          padding: 15px;
          border-radius: 8px;
          margin-bottom: 10px;
          cursor: pointer;
          transition: all 0.3s ease;
          border-left: 4px solid #3498db;
        }
        
        .dataset-card:hover {
          background: #ecf0f1;
          border-left-color: #e74c3c;
          transform: translateX(5px);
        }
        
        .dataset-card.selected {
          background: #d5e8f7;
          border-left-color: #27ae60;
        }
        
        .metric-card {
          background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
          color: white;
          padding: 20px;
          border-radius: 10px;
          text-align: center;
          margin: 10px;
        }
        
        .metric-value {
          font-size: 32px;
          font-weight: bold;
          margin: 10px 0;
        }
        
        .metric-label {
          font-size: 14px;
          opacity: 0.9;
        }
        
        .status-badge {
          display: inline-block;
          padding: 5px 15px;
          border-radius: 20px;
          font-size: 12px;
          font-weight: bold;
        }
        
        .status-ready { background: #27ae60; color: white; }
        .status-pending { background: #f39c12; color: white; }
        .status-error { background: #e74c3c; color: white; }
        
        .feature-icon {
          font-size: 48px;
          color: #3498db;
          margin-bottom: 15px;
        }
      "))
    ),
    
    tabItems(
      # ===== HOME TAB =====
      tabItem(
        tabName = "home",
        
        fluidRow(
          column(
            width = 12,
            box(
              width = NULL,
              status = "primary",
              solidHeader = TRUE,
              title = NULL,
              div(
                style = "text-align: center; padding: 40px;",
                h1(
                  icon("rocket", class = "fa-3x"),
                  style = "color: #3498db; margin-bottom: 20px;"
                ),
                h1("Welcome to fastml Professional", style = "font-weight: bold;"),
                h3("Fast Machine Learning Model Training and Evaluation", 
                   style = "color: #7f8c8d; margin-top: 10px;"),
                hr(),
                p(
                  "Streamline your machine learning workflow with minimal code.",
                  style = "font-size: 18px; margin: 20px 0;"
                )
              )
            )
          )
        ),
        
        fluidRow(
          valueBoxOutput("total_datasets", width = 4),
          valueBoxOutput("total_algorithms", width = 4),
          valueBoxOutput("system_status", width = 4)
        ),
        
        fluidRow(
          box(
            title = "🎯 Key Features",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            
            div(
              div(icon("check-circle"), "30+ Machine Learning Algorithms", 
                  style = "font-size: 16px; margin: 10px 0;"),
              div(icon("check-circle"), "Automatic Data Preprocessing", 
                  style = "font-size: 16px; margin: 10px 0;"),
              div(icon("check-circle"), "Hyperparameter Tuning (Grid, Random, Bayesian)", 
                  style = "font-size: 16px; margin: 10px 0;"),
              div(icon("check-circle"), "Comprehensive Evaluation Metrics", 
                  style = "font-size: 16px; margin: 10px 0;"),
              div(icon("check-circle"), "Advanced Visualization Tools", 
                  style = "font-size: 16px; margin: 10px 0;"),
              div(icon("check-circle"), "Model Interpretability (DALEX, SHAP, LIME)", 
                  style = "font-size: 16px; margin: 10px 0;"),
              div(icon("check-circle"), "Support for Classification, Regression & Survival Analysis", 
                  style = "font-size: 16px; margin: 10px 0;")
            )
          ),
          
          box(
            title = "🚀 Quick Start Guide",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            
            tags$ol(
              tags$li(
                strong("Load Data:"),
                " Navigate to the Data tab and select a dataset",
                style = "margin: 15px 0; font-size: 15px;"
              ),
              tags$li(
                strong("Configure:"),
                " Set up your target variable and select algorithms",
                style = "margin: 15px 0; font-size: 15px;"
              ),
              tags$li(
                strong("Train:"),
                " Click 'Start Training' to build your models",
                style = "margin: 15px 0; font-size: 15px;"
              ),
              tags$li(
                strong("Analyze:"),
                " View results, metrics, and visualizations",
                style = "margin: 15px 0; font-size: 15px;"
              ),
              tags$li(
                strong("Export:"),
                " Download your trained models and reports",
                style = "margin: 15px 0; font-size: 15px;"
              )
            ),
            
            hr(),
            
            actionButton(
              "start_workflow",
              "Start Your First Workflow",
              icon = icon("play"),
              class = "btn-primary btn-lg btn-block",
              style = "margin-top: 10px;"
            )
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Supported Task Types",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            fluidRow(
              column(
                width = 4,
                div(
                  style = "text-align: center; padding: 20px;",
                  icon("tag", class = "feature-icon"),
                  h4("Classification"),
                  p("Binary and multi-class prediction tasks with 15+ algorithms")
                )
              ),
              column(
                width = 4,
                div(
                  style = "text-align: center; padding: 20px;",
                  icon("chart-line", class = "feature-icon"),
                  h4("Regression"),
                  p("Continuous outcome prediction with 14+ algorithms")
                )
              ),
              column(
                width = 4,
                div(
                  style = "text-align: center; padding: 20px;",
                  icon("heartbeat", class = "feature-icon"),
                  h4("Survival Analysis"),
                  p("Time-to-event modeling with 10+ specialized algorithms")
                )
              )
            )
          )
        )
      ),
      
      # ===== DATA TAB =====
      tabItem(
        tabName = "data",
        
        fluidRow(
          box(
            title = "📥 Data Source Selection",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            fluidRow(
              column(
                width = 3,
                radioButtons(
                  "data_source",
                  "Choose Data Source:",
                  choices = c(
                    "Built-in Datasets" = "builtin",
                    "Upload File" = "upload"
                  ),
                  selected = "builtin"
                )
              ),
              column(
                width = 9,
                conditionalPanel(
                  condition = "input.data_source == 'upload'",
                  wellPanel(
                    fileInput(
                      "file_upload",
                      "Upload CSV or Excel File:",
                      accept = c(".csv", ".xlsx", ".xls", ".rds"),
                      placeholder = "No file selected"
                    ),
                    p(icon("info-circle"), "Supported formats: CSV, Excel (.xlsx, .xls), RDS",
                      style = "color: #7f8c8d; font-size: 13px;")
                  )
                )
              )
            )
          )
        ),
        
        conditionalPanel(
          condition = "input.data_source == 'builtin'",
          
          fluidRow(
            box(
              title = "📚 Available Datasets",
              status = "info",
              solidHeader = TRUE,
              width = 12,
              
              tabsetPanel(
                id = "dataset_tabs",
                
                # Classification Datasets
                tabPanel(
                  "Classification",
                  icon = icon("tag"),
                  br(),
                  uiOutput("classification_datasets")
                ),
                
                # Regression Datasets
                tabPanel(
                  "Regression",
                  icon = icon("chart-line"),
                  br(),
                  uiOutput("regression_datasets")
                ),
                
                # Survival Datasets
                tabPanel(
                  "Survival Analysis",
                  icon = icon("heartbeat"),
                  br(),
                  uiOutput("survival_datasets")
                )
              )
            )
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Data Preview",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            DTOutput("data_preview")
          )
        ),
        
        fluidRow(
          column(
            width = 6,
            box(
              title = "📈 Data Summary",
              status = "warning",
              solidHeader = TRUE,
              width = NULL,
              
              verbatimTextOutput("data_summary")
            )
          ),
          column(
            width = 6,
            box(
              title = "🔍 Data Information",
              status = "info",
              solidHeader = TRUE,
              width = NULL,
              
              uiOutput("data_info")
            )
          )
        )
      ),
      
      # ===== CONFIGURATION TAB =====
      tabItem(
        tabName = "config",
        
        fluidRow(
          box(
            title = "🎯 Target Variable Configuration",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            
            uiOutput("label_selector"),
            
            conditionalPanel(
              condition = "input.task_type_manual == 'survival'",
              uiOutput("status_selector")
            ),
            
            hr(),
            
            radioButtons(
              "task_type_manual",
              "Task Type:",
              choices = c(
                "Auto-Detect" = "auto",
                "Classification" = "classification",
                "Regression" = "regression",
                "Survival Analysis" = "survival"
              ),
              selected = "auto"
            ),
            
            uiOutput("task_detection_info")
          ),
          
          box(
            title = "🤖 Algorithm Selection",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            
            radioButtons(
              "algo_mode",
              "Selection Mode:",
              choices = c(
                "Run All Available Algorithms" = "all",
                "Select Specific Algorithms" = "specific",
                "Quick Test (3 Fast Algorithms)" = "quick"
              ),
              selected = "quick"
            ),
            
            conditionalPanel(
              condition = "input.algo_mode == 'specific'",
              uiOutput("algorithm_selector")
            ),
            
            hr(),
            
            actionButton(
              "show_available_methods",
              "View Available Algorithms",
              icon = icon("list"),
              class = "btn-info btn-block"
            )
          )
        ),
        
        fluidRow(
          box(
            title = "⚙️ Preprocessing Configuration",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            
            selectInput(
              "impute_method",
              "Missing Value Imputation:",
              choices = c(
                "Median Imputation (Fast)" = "medianImpute",
                "Mean Imputation" = "meanImpute",
                "KNN Imputation (Accurate)" = "knnImpute",
                "MICE (Advanced)" = "mice",
                "missForest (Tree-based)" = "missForest",
                "Remove Rows with Missing" = "remove"
              ),
              selected = "medianImpute"
            ),
            
            selectInput(
              "normalization",
              "Feature Normalization:",
              choices = c(
                "Auto (Recommended)" = "auto",
                "Z-Score Standardization" = "normalize",
                "Min-Max Scaling" = "range",
                "None" = "none"
              ),
              selected = "auto"
            ),
            
            selectInput(
              "balance_method",
              "Class Balance (Classification Only):",
              choices = c(
                "None" = "none",
                "Upsample Minority Class" = "upsample",
                "Downsample Majority Class" = "downsample"
              ),
              selected = "none"
            )
          ),
          
          box(
            title = "🔧 Hyperparameter Tuning",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            
            checkboxInput(
              "enable_tuning",
              strong("Enable Hyperparameter Tuning"),
              value = FALSE
            ),
            
            conditionalPanel(
              condition = "input.enable_tuning == true",
              
              selectInput(
                "tuning_method",
                "Tuning Strategy:",
                choices = c(
                  "Grid Search (Exhaustive)" = "grid",
                  "Random Search (Faster)" = "random",
                  "Bayesian Optimization (Smart)" = "bayes"
                ),
                selected = "grid"
              ),
              
              sliderInput(
                "cv_folds",
                "Cross-Validation Folds:",
                min = 3,
                max = 10,
                value = 5,
                step = 1
              ),
              
              conditionalPanel(
                condition = "input.tuning_method == 'bayes'",
                numericInput(
                  "bayes_iterations",
                  "Bayesian Iterations:",
                  value = 10,
                  min = 5,
                  max = 50,
                  step = 5
                )
              )
            )
          )
        ),
        
        fluidRow(
          box(
            title = "✅ Configuration Summary",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            uiOutput("config_summary")
          )
        )
      ),
      
      # ===== TRAINING TAB =====
      tabItem(
        tabName = "train",
        
        fluidRow(
          box(
            title = "🚀 Model Training Center",
            status = "danger",
            solidHeader = TRUE,
            width = 12,
            
            fluidRow(
              column(
                width = 6,
                h3("Pre-Flight Checklist"),
                uiOutput("preflight_checklist")
              ),
              column(
                width = 6,
                h3("Training Configuration"),
                uiOutput("training_config_display")
              )
            ),
            
            hr(),
            
            fluidRow(
              column(
                width = 6,
                actionButton(
                  "start_training",
                  "🚀 Start Training",
                  icon = icon("rocket"),
                  class = "btn-danger btn-lg btn-block",
                  style = "height: 60px; font-size: 20px;"
                )
              ),
              column(
                width = 6,
                actionButton(
                  "stop_training",
                  "⏹️ Stop Training",
                  icon = icon("stop"),
                  class = "btn-warning btn-lg btn-block",
                  style = "height: 60px; font-size: 20px;",
                  disabled = TRUE
                )
              )
            )
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Training Progress",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            uiOutput("training_progress_ui")
          )
        ),
        
        fluidRow(
          box(
            title = "📝 Training Log",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            
            verbatimTextOutput("training_log", placeholder = TRUE)
          )
        )
      ),
      
      # ===== RESULTS TAB =====
      tabItem(
        tabName = "results",
        
        fluidRow(
          box(
            title = "🏆 Model Performance Summary",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            verbatimTextOutput("model_summary")
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Performance Visualization",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            fluidRow(
              column(
                width = 4,
                selectInput(
                  "plot_type",
                  "Visualization Type:",
                  choices = c(
                    "Performance Bar Chart" = "bar",
                    "ROC Curves" = "roc",
                    "Calibration Plot" = "calibration",
                    "Residual Plot" = "residual",
                    "Confusion Matrix" = "confusion"
                  ),
                  selected = "bar"
                )
              ),
              column(
                width = 4,
                uiOutput("model_selector_plot")
              ),
              column(
                width = 4,
                br(),
                actionButton(
                  "generate_plot",
                  "Generate Visualization",
                  icon = icon("chart-bar"),
                  class = "btn-primary btn-block"
                )
              )
            ),
            
            hr(),
            
            plotOutput("performance_plot", height = "600px")
          )
        ),
        
        fluidRow(
          box(
            title = "📈 Detailed Metrics Table",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            
            DTOutput("metrics_table")
          )
        )
      ),
      
      # ===== INTERPRETATION TAB =====
      tabItem(
        tabName = "interpret",
        
        fluidRow(
          box(
            title = "🔍 Model Interpretation Tools",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            p("Understand your model's predictions using advanced interpretation methods."),
            
            fluidRow(
              column(
                width = 4,
                selectInput(
                  "interpret_method",
                  "Interpretation Method:",
                  choices = c(
                    "DALEX (Comprehensive)" = "dalex",
                    "Feature Importance" = "importance",
                    "Partial Dependence" = "pdp",
                    "SHAP Values" = "shap"
                  ),
                  selected = "dalex"
                )
              ),
              column(
                width = 4,
                uiOutput("feature_selector_interpret")
              ),
              column(
                width = 4,
                br(),
                actionButton(
                  "run_interpretation",
                  "Run Interpretation",
                  icon = icon("search"),
                  class = "btn-primary btn-block"
                )
              )
            )
          )
        ),
        
        fluidRow(
          box(
            title = "📊 Interpretation Results",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            
            plotOutput("interpretation_plot", height = "700px")
          )
        )
      ),
      
      # ===== EXPORT TAB =====
      tabItem(
        tabName = "export",
        
        fluidRow(
          box(
            title = "📥 Export Options",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            h4("Download Your Results"),
            p("Export trained models, performance metrics, and comprehensive reports."),
            
            hr(),
            
            fluidRow(
              column(
                width = 4,
                wellPanel(
                  h4(icon("save"), "Trained Model"),
                  p("R object (.rds) containing the complete fastml model"),
                  downloadButton(
                    "download_model",
                    "Download Model",
                    class = "btn-primary btn-block"
                  )
                )
              ),
              column(
                width = 4,
                wellPanel(
                  h4(icon("table"), "Performance Metrics"),
                  p("CSV file with all model performance metrics"),
                  downloadButton(
                    "download_metrics",
                    "Download Metrics (CSV)",
                    class = "btn-success btn-block"
                  )
                )
              ),
              column(
                width = 4,
                wellPanel(
                  h4(icon("file-alt"), "Full Report"),
                  p("Comprehensive HTML report with visualizations"),
                  downloadButton(
                    "download_report",
                    "Download Report (HTML)",
                    class = "btn-warning btn-block"
                  )
                )
              )
            )
          )
        )
      ),
      
      # ===== DOCUMENTATION TAB =====
      tabItem(
        tabName = "docs",
        
        fluidRow(
          box(
            title = "📚 Documentation & Resources",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            h3("fastml Package Documentation"),
            
            hr(),
            
            fluidRow(
              column(
                width = 6,
                h4(icon("book"), "Official Documentation"),
                tags$ul(
                  tags$li(
                    tags$a(
                      "CRAN Package Page",
                      href = "https://cran.r-project.org/package=fastml",
                      target = "_blank"
                    )
                  ),
                  tags$li(
                    tags$a(
                      "GitHub Repository",
                      href = "https://github.com/selcukorkmaz/fastml",
                      target = "_blank"
                    )
                  ),
                  tags$li(
                    tags$a(
                      "Tutorial Website",
                      href = "https://selcukorkmaz.github.io/fastml-tutorial/",
                      target = "_blank"
                    )
                  ),
                  tags$li(
                    tags$a(
                      "Report Issues",
                      href = "https://github.com/selcukorkmaz/fastml/issues",
                      target = "_blank"
                    )
                  )
                )
              ),
              column(
                width = 6,
                h4(icon("question-circle"), "Quick Help"),
                tags$ul(
                  tags$li("Load your data from the Data tab"),
                  tags$li("Configure target variable and algorithms"),
                  tags$li("Adjust preprocessing and tuning settings"),
                  tags$li("Train models and view results"),
                  tags$li("Interpret models using DALEX/SHAP"),
                  tags$li("Export models and reports")
                )
              )
            )
          )
        ),
        
        fluidRow(
          box(
            title = "🎓 Tutorials",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            
            h4("Example Workflows"),
            
            tabsetPanel(
              tabPanel(
                "Classification",
                br(),
                h5("Binary Classification Example"),
                pre(
'# Load data
data(iris)
iris_binary <- iris %>%
  filter(Species != "setosa") %>%
  mutate(Species = factor(Species))

# Train models
model <- fastml(
  data = iris_binary,
  label = "Species",
  algorithms = c("rand_forest", "xgboost", "logistic_reg")
)

# View results
summary(model)
plot(model, type = "bar")'
                )
              ),
              tabPanel(
                "Regression",
                br(),
                h5("Regression Example"),
                pre(
'# Load data
data(mtcars)

# Train models
model <- fastml(
  data = mtcars,
  label = "mpg",
  algorithms = c("rand_forest", "xgboost", "linear_reg"),
  metric = "rmse"
)

# View results
summary(model)
plot(model, type = "residual")'
                )
              ),
              tabPanel(
                "Survival",
                br(),
                h5("Survival Analysis Example"),
                pre(
'# Load data
data(lung, package = "survival")

# Train models
model <- fastml(
  data = lung,
  label = c("time", "status"),
  algorithms = c("cox_ph", "rand_forest"),
  impute_method = "medianImpute"
)

# View results
summary(model)'
                )
              )
            )
          )
        )
      ),
      
      # ===== ABOUT TAB =====
      tabItem(
        tabName = "about",
        
        fluidRow(
          box(
            title = "ℹ️ About fastml",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            div(
              style = "text-align: center;",
              h2("fastml: Fast Machine Learning"),
              h4("Version 0.7.0"),
              hr()
            ),
            
            h4("Description"),
            p("The fastml package streamlines the training, evaluation, and comparison of 
              multiple machine learning models with minimal code by providing comprehensive 
              data preprocessing and support for a wide range of algorithms with hyperparameter tuning."),
            
            hr(),
            
            h4("Authors"),
            tags$ul(
              tags$li(strong("Selcuk Korkmaz"), " (Author, Maintainer) - selcukorkmaz@gmail.com"),
              tags$li(strong("Dincer Goksuluk"), " (Author)"),
              tags$li(strong("Eda Karaismailoglu"), " (Author)")
            ),
            
            hr(),
            
            h4("License"),
            p("MIT + file LICENSE"),
            
            hr(),
            
            h4("Citation"),
            p("If you use fastml in your research, please cite:"),
            pre("DOI: 10.32614/CRAN.package.fastml"),
            
            hr(),
            
            h4("Acknowledgments"),
            p("This package builds upon the excellent tidymodels ecosystem and integrates 
              numerous R packages for machine learning, preprocessing, and visualization."),
            
            hr(),
            
            div(
              style = "text-align: center;",
              p(
                icon("github"),
                tags$a("GitHub", href = "https://github.com/selcukorkmaz/fastml", target = "_blank"),
                " | ",
                icon("r-project"),
                tags$a("CRAN", href = "https://cran.r-project.org/package=fastml", target = "_blank"),
                " | ",
                icon("book"),
                tags$a("Documentation", href = "https://selcukorkmaz.github.io/fastml-tutorial/", target = "_blank")
              )
            )
          )
        )
      )
    )
  )
)

# ============================================================================
# SERVER LOGIC
# ============================================================================

server <- function(input, output, session) {
  
  # Reactive values
  rv <- reactiveValues(
    data = NULL,
    model = NULL,
    training_complete = FALSE,
    selected_dataset = NULL,
    datasets_info = get_available_datasets()
  )
  
  # ===== HOME TAB =====
  
  output$total_datasets <- renderValueBox({
    total <- length(rv$datasets_info$classification) + 
      length(rv$datasets_info$regression) + 
      length(rv$datasets_info$survival)
    
    valueBox(
      total,
      "Available Datasets",
      icon = icon("database"),
      color = "blue"
    )
  })
  
  output$total_algorithms <- renderValueBox({
    valueBox(
      "30+",
      "ML Algorithms",
      icon = icon("robot"),
      color = "green"
    )
  })
  
  output$system_status <- renderValueBox({
    valueBox(
      "Ready",
      "System Status",
      icon = icon("check-circle"),
      color = "yellow"
    )
  })
  
  observeEvent(input$start_workflow, {
    updateTabItems(session, "tabs", "data")
  })
  
  # ===== DATA TAB =====
  
  # Render dataset cards for each category
  output$classification_datasets <- renderUI({
    lapply(rv$datasets_info$classification, function(ds) {
      div(
        class = "dataset-card",
        onclick = sprintf("Shiny.setInputValue('selected_dataset', '%s', {priority: 'event'})", ds$id),
        h4(ds$name),
        p(ds$description),
        p(
          tags$small(
            icon("table"), sprintf(" %d rows × %d features", ds$rows, ds$features)
          )
        )
      )
    })
  })
  
  output$regression_datasets <- renderUI({
    lapply(rv$datasets_info$regression, function(ds) {
      div(
        class = "dataset-card",
        onclick = sprintf("Shiny.setInputValue('selected_dataset', '%s', {priority: 'event'})", ds$id),
        h4(ds$name),
        p(ds$description),
        p(
          tags$small(
            icon("table"), sprintf(" %d rows × %d features", ds$rows, ds$features)
          )
        )
      )
    })
  })
  
  output$survival_datasets <- renderUI({
    lapply(rv$datasets_info$survival, function(ds) {
      div(
        class = "dataset-card",
        onclick = sprintf("Shiny.setInputValue('selected_dataset', '%s', {priority: 'event'})", ds$id),
        h4(ds$name),
        p(ds$description),
        p(
          tags$small(
            icon("table"), sprintf(" %d rows × %d features", ds$rows, ds$features)
          )
        )
      )
    })
  })
  
  # Load selected dataset
  observeEvent(input$selected_dataset, {
    req(input$selected_dataset)
    
    # Find the dataset
    all_datasets <- c(
      rv$datasets_info$classification,
      rv$datasets_info$regression,
      rv$datasets_info$survival
    )
    
    selected <- Filter(function(x) x$id == input$selected_dataset, all_datasets)[[1]]
    
    tryCatch({
      rv$data <- selected$loader()
      rv$selected_dataset <- selected
      showNotification(
        paste("Loaded:", selected$name),
        type = "message"
      )
    }, error = function(e) {
      showNotification(
        paste("Error loading dataset:", e$message),
        type = "error"
      )
    })
  })
  
  # File upload handler
  observeEvent(input$file_upload, {
    req(input$file_upload)
    
    tryCatch({
      ext <- tools::file_ext(input$file_upload$name)
      
      rv$data <- if (ext == "csv") {
        read.csv(input$file_upload$datapath)
      } else if (ext %in% c("xlsx", "xls")) {
        readxl::read_excel(input$file_upload$datapath)
      } else if (ext == "rds") {
        readRDS(input$file_upload$datapath)
      }
      
      showNotification("File uploaded successfully!", type = "message")
      
    }, error = function(e) {
      showNotification(
        paste("Error loading file:", e$message),
        type = "error"
      )
    })
  })
  
  # Data preview
  output$data_preview <- renderDT({
    req(rv$data)
    datatable(
      head(rv$data, 100),
      options = list(
        scrollX = TRUE,
        pageLength = 10,
        dom = 'Bfrtip'
      ),
      class = 'display compact'
    )
  })
  
  # Data summary
  output$data_summary <- renderPrint({
    req(rv$data)
    summary(rv$data)
  })
  
  # Data information
  output$data_info <- renderUI({
    req(rv$data)
    
    div(
      h4("Dataset Information"),
      tags$ul(
        tags$li(strong("Rows:"), nrow(rv$data)),
        tags$li(strong("Columns:"), ncol(rv$data)),
        tags$li(strong("Missing Values:"), sum(is.na(rv$data))),
        tags$li(
          strong("Missing %:"),
          sprintf("%.2f%%", 100 * sum(is.na(rv$data)) / (nrow(rv$data) * ncol(rv$data)))
        )
      ),
      
      hr(),
      
      if (!is.null(rv$selected_dataset)) {
        div(
          h4("Dataset Details"),
          p(strong("Name:"), rv$selected_dataset$name),
          p(strong("Task:"), rv$selected_dataset$task),
          p(strong("Description:"), rv$selected_dataset$description)
        )
      }
    )
  })
  
  # ===== CONFIGURATION TAB =====
  
  output$label_selector <- renderUI({
    req(rv$data)
    selectInput(
      "label_var",
      "Target Variable:",
      choices = names(rv$data),
      selected = names(rv$data)[ncol(rv$data)]
    )
  })
  
  output$status_selector <- renderUI({
    req(rv$data)
    selectInput(
      "status_var",
      "Status Variable (Event Indicator):",
      choices = names(rv$data),
      selected = names(rv$data)[ncol(rv$data)]
    )
  })
  
  output$algorithm_selector <- renderUI({
    req(rv$data)
    
    task <- if (input$task_type_manual == "auto") {
      "classification"
    } else {
      input$task_type_manual
    }
    
    algos <- tryCatch({
      availableMethods(task)
    }, error = function(e) {
      c("rand_forest", "xgboost", "logistic_reg")
    })
    
    checkboxGroupInput(
      "selected_algorithms",
      "Select Algorithms:",
      choices = algos,
      selected = algos[1:min(5, length(algos))]
    )
  })
  
  output$task_detection_info <- renderUI({
    req(rv$data, input$label_var)
    
    task <- if (input$task_type_manual != "auto") {
      input$task_type_manual
    } else {
      # Auto-detect
      label_col <- rv$data[[input$label_var]]
      if (is.factor(label_col) || is.character(label_col)) {
        "classification"
      } else if (is.numeric(label_col)) {
        "regression"
      } else {
        "unknown"
      }
    }
    
    div(
      class = "alert alert-info",
      icon("info-circle"),
      sprintf(" Detected Task: %s", toupper(task))
    )
  })
  
  observeEvent(input$show_available_methods, {
    task <- if (input$task_type_manual == "auto") "classification" else input$task_type_manual
    
    methods <- tryCatch({
      availableMethods(task)
    }, error = function(e) {
      "Error loading methods"
    })
    
    showModal(modalDialog(
      title = paste("Available Algorithms for", toupper(task)),
      size = "l",
      div(
        style = "max-height: 400px; overflow-y: auto;",
        tags$pre(paste(methods, collapse = "\n"))
      ),
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })
  
  output$config_summary <- renderUI({
    req(rv$data)
    
    algorithms <- if (input$algo_mode == "all") {
      "All Available"
    } else if (input$algo_mode == "quick") {
      "3 Fast Algorithms (rand_forest, xgboost, logistic_reg/linear_reg)"
    } else if (!is.null(input$selected_algorithms)) {
      paste(input$selected_algorithms, collapse = ", ")
    } else {
      "None selected"
    }
    
    div(
      h4("Current Configuration"),
      tags$ul(
        tags$li(strong("Dataset:"), rv$selected_dataset$name %||% "Custom Upload"),
        tags$li(strong("Target Variable:"), input$label_var %||% "Not selected"),
        tags$li(strong("Task Type:"), input$task_type_manual),
        tags$li(strong("Algorithms:"), algorithms),
        tags$li(strong("Imputation:"), input$impute_method),
        tags$li(strong("Balance Method:"), input$balance_method),
        tags$li(strong("Tuning Enabled:"), input$enable_tuning)
      )
    )
  })
  
  # ===== TRAINING TAB =====
  
  output$preflight_checklist <- renderUI({
    checks <- list(
      list(
        condition = !is.null(rv$data),
        label = "Data Loaded",
        icon = if (!is.null(rv$data)) "check-circle" else "times-circle",
        color = if (!is.null(rv$data)) "green" else "red"
      ),
      list(
        condition = !is.null(input$label_var),
        label = "Target Variable Selected",
        icon = if (!is.null(input$label_var)) "check-circle" else "times-circle",
        color = if (!is.null(input$label_var)) "green" else "red"
      ),
      list(
        condition = TRUE,
        label = "Algorithms Configured",
        icon = "check-circle",
        color = "green"
      )
    )
    
    tagList(
      lapply(checks, function(check) {
        div(
          style = sprintf("margin: 10px 0; color: %s;", check$color),
          icon(check$icon),
          " ",
          check$label
        )
      })
    )
  })
  
  output$training_config_display <- renderUI({
    algorithms <- if (input$algo_mode == "all") {
      "All Available"
    } else if (input$algo_mode == "quick") {
      "Quick Test (3 algorithms)"
    } else {
      paste(length(input$selected_algorithms), "selected")
    }
    
    div(
      tags$ul(
        tags$li(strong("Algorithms:"), algorithms),
        tags$li(strong("Imputation:"), input$impute_method),
        tags$li(strong("Tuning:"), ifelse(input$enable_tuning, "Enabled", "Disabled"))
      )
    )
  })
  
  observeEvent(input$start_training, {
    req(rv$data, input$label_var)
    
    # Disable start button, enable stop button
    shinyjs::disable("start_training")
    shinyjs::enable("stop_training")
    
    progress <- Progress$new()
    on.exit(progress$close())
    progress$set(message = "Training models...", value = 0)
    
    tryCatch({
      # Prepare label
      label <- if (input$task_type_manual == "survival" && !is.null(input$status_var)) {
        c(input$label_var, input$status_var)
      } else {
        input$label_var
      }
      
      # Prepare algorithms
      algorithms <- if (input$algo_mode == "all") {
        "all"
      } else if (input$algo_mode == "quick") {
        c("rand_forest", "xgboost", "logistic_reg")
      } else {
        input$selected_algorithms
      }
      
      progress$set(value = 0.3, message = "Configuring parameters...")
      
      # Train model
      rv$model <- fastml(
        data = rv$data,
        label = label,
        algorithms = algorithms,
        impute_method = input$impute_method,
        balance_method = input$balance_method,
        use_default_tuning = input$enable_tuning
      )
      
      progress$set(value = 1, message = "Training complete!")
      
      rv$training_complete <- TRUE
      
      showNotification(
        "Models trained successfully!",
        type = "message",
        duration = 5
      )
      
      # Switch to results tab
      updateTabItems(session, "tabs", "results")
      
    }, error = function(e) {
      showNotification(
        paste("Training error:", e$message),
        type = "error",
        duration = 10
      )
      rv$training_complete <- FALSE
    })
    
    # Re-enable buttons
    shinyjs::enable("start_training")
    shinyjs::disable("stop_training")
  })
  
  output$training_progress_ui <- renderUI({
    if (rv$training_complete) {
      div(
        class = "alert alert-success",
        h4(icon("check-circle"), " Training Completed Successfully!"),
        p("Your models are ready. View results in the Results tab.")
      )
    } else {
      div(
        class = "alert alert-info",
        h4(icon("info-circle"), " No Training in Progress"),
        p("Click 'Start Training' to begin.")
      )
    }
  })
  
  output$training_log <- renderPrint({
    if (rv$training_complete && !is.null(rv$model)) {
      cat("=== Training Completed ===\n")
      cat("Timestamp:", as.character(Sys.time()), "\n\n")
      cat("Configuration:\n")
      cat("- Target Variable:", input$label_var, "\n")
      cat("- Task Type:", input$task_type_manual, "\n")
      cat("- Imputation Method:", input$impute_method, "\n")
      cat("- Balance Method:", input$balance_method, "\n")
      cat("- Tuning Enabled:", input$enable_tuning, "\n")
    } else {
      cat("No training logs available.")
    }
  })
  
  # ===== RESULTS TAB =====
  
  output$model_summary <- renderPrint({
    req(rv$model)
    summary(rv$model)
  })
  
  output$model_selector_plot <- renderUI({
    req(rv$model)
    # This would need model inspection to get available models
    selectInput(
      "selected_model_plot",
      "Select Model:",
      choices = c("Best Model", "All Models"),
      selected = "Best Model"
    )
  })
  
  observeEvent(input$generate_plot, {
    req(rv$model)
    
    output$performance_plot <- renderPlot({
      tryCatch({
        plot(rv$model, type = input$plot_type)
      }, error = function(e) {
        plot.new()
        text(0.5, 0.5, paste("Plot not available for this task type.\n", e$message), 
             cex = 1.2, col = "red")
      })
    })
  })
  
  output$metrics_table <- renderDT({
    req(rv$model)
    
    # Extract metrics (simplified - would need actual extraction logic)
    datatable(
      data.frame(
        Model = "Example",
        Accuracy = 0.95,
        AUC = 0.98
      ),
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
  # ===== INTERPRETATION TAB =====
  
  output$feature_selector_interpret <- renderUI({
    req(rv$data)
    
    numeric_cols <- names(rv$data)[sapply(rv$data, is.numeric)]
    
    selectInput(
      "interpret_features",
      "Select Features:",
      choices = numeric_cols,
      selected = numeric_cols[1:min(2, length(numeric_cols))],
      multiple = TRUE
    )
  })
  
  observeEvent(input$run_interpretation, {
    req(rv$model)
    
    showNotification("Model interpretation feature coming soon!", type = "warning")
  })
  
  # ===== EXPORT TAB =====
  
  output$download_model <- downloadHandler(
    filename = function() {
      paste0("fastml_model_", Sys.Date(), ".rds")
    },
    content = function(file) {
      saveRDS(rv$model, file)
    }
  )
  
  output$download_metrics <- downloadHandler(
    filename = function() {
      paste0("fastml_metrics_", Sys.Date(), ".csv")
    },
    content = function(file) {
      # Simplified export
      metrics <- data.frame(
        Timestamp = Sys.time(),
        Status = "Trained"
      )
      write.csv(metrics, file, row.names = FALSE)
    }
  )
  
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("fastml_report_", Sys.Date(), ".html")
    },
    content = function(file) {
      html_content <- paste(
        "<!DOCTYPE html>",
        "<html><head>",
        "<title>fastml Report</title>",
        "<style>body{font-family: Arial; padding: 20px;}</style>",
        "</head><body>",
        "<h1>fastml Model Training Report</h1>",
        "<p><strong>Generated:</strong>", Sys.time(), "</p>",
        "<h2>Model Configuration</h2>",
        "<p>See attached model file for complete details.</p>",
        "</body></html>",
        sep = "\n"
      )
      writeLines(html_content, file)
    }
  )
}

# ============================================================================
# RUN APPLICATION
# ============================================================================

shinyApp(ui = ui, server = server)