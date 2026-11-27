# ============================================================
# Problem Statement 13: Workforce Productivity Analytics
# Business Analytics in R - Mini Project
# GUI Implementation using R Shiny
# ============================================================

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(ggplot2)
  library(dplyr)
  library(corrplot)
  library(caret)
  library(randomForest)
  library(DT)
  library(plotly)
  library(shinythemes)
  library(scales)
  library(tidyr)
})

# ============================================================
# SECTION 1: SYNTHETIC DATASET GENERATION
# ============================================================
set.seed(42)
n <- 300

generate_workforce_data <- function(n = 300) {
  department    <- sample(c("Engineering", "Sales", "HR", "Finance", "Marketing"), n, replace = TRUE)
  experience    <- round(runif(n, 1, 20), 1)
  age           <- round(20 + experience + runif(n, 0, 15))
  training_hrs  <- round(runif(n, 5, 80))
  work_life_bal <- round(runif(n, 1, 5))
  salary_band   <- sample(c("Low", "Mid", "High"), n, replace = TRUE, prob = c(0.3, 0.5, 0.2))
  manager_score <- round(runif(n, 1, 10), 1)
  team_size     <- sample(3:20, n, replace = TRUE)
  overtime_hrs  <- round(runif(n, 0, 30))
  remote_days   <- sample(0:5, n, replace = TRUE)

  productivity_score <- round(
    40 +
      0.5  * experience +
      0.3  * training_hrs +
      3.0  * work_life_bal +
      2.5  * manager_score +
      0.2  * remote_days * 2 -
      0.4  * overtime_hrs +
      ifelse(salary_band == "High", 8, ifelse(salary_band == "Mid", 4, 0)) +
      rnorm(n, 0, 5),
    1
  )
  productivity_score <- pmin(pmax(productivity_score, 20), 100)

  performance_rating <- cut(
    productivity_score,
    breaks = c(0, 50, 65, 80, 100),
    labels = c("Below Average", "Average", "Good", "Excellent"),
    include.lowest = TRUE
  )

  data.frame(
    EmployeeID        = paste0("EMP", sprintf("%03d", 1:n)),
    Department        = department,
    Age               = age,
    Experience        = experience,
    TrainingHours     = training_hrs,
    WorkLifeBalance   = work_life_bal,
    SalaryBand        = salary_band,
    ManagerScore      = manager_score,
    TeamSize          = team_size,
    OvertimeHours     = overtime_hrs,
    RemoteDays        = remote_days,
    ProductivityScore = productivity_score,
    PerformanceRating = performance_rating,
    stringsAsFactors  = FALSE
  )
}

workforce_data <- generate_workforce_data(n)

# ============================================================
# SECTION 2: MODEL TRAINING
# ============================================================

# Linear Regression
lm_model <- lm(
  ProductivityScore ~ Experience + TrainingHours + WorkLifeBalance +
    ManagerScore + OvertimeHours + RemoteDays + SalaryBand,
  data = workforce_data
)

# Logistic Regression
workforce_data$HighPerformer <- ifelse(
  workforce_data$PerformanceRating %in% c("Good", "Excellent"), 1, 0
)
logit_model <- glm(
  HighPerformer ~ Experience + TrainingHours + WorkLifeBalance +
    ManagerScore + OvertimeHours + RemoteDays + SalaryBand,
  data   = workforce_data,
  family = binomial
)

# Random Forest
rf_model <- randomForest(
  ProductivityScore ~ Experience + TrainingHours + WorkLifeBalance +
    ManagerScore + OvertimeHours + RemoteDays + TeamSize,
  data       = workforce_data,
  ntree      = 100,
  importance = TRUE
)

rf_importance <- as.data.frame(importance(rf_model))
rf_importance$Feature <- rownames(rf_importance)
rf_importance <- rf_importance[order(rf_importance$`%IncMSE`, decreasing = TRUE), ]

# ============================================================
# SECTION 3: SHINY UI
# ============================================================

ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "Workforce Productivity Analytics"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview",             tabName = "overview",   icon = icon("tachometer-alt")),
      menuItem("Exploratory Analysis", tabName = "eda",        icon = icon("chart-bar")),
      menuItem("Correlation Matrix",   tabName = "corr",       icon = icon("th")),
      menuItem("Regression Analysis",  tabName = "regression", icon = icon("chart-line")),
      menuItem("Feature Importance",   tabName = "rf",         icon = icon("sitemap")),
      menuItem("Predict Productivity", tabName = "predict",    icon = icon("calculator")),
      menuItem("Dataset",              tabName = "data",       icon = icon("table"))
    )
  ),

  dashboardBody(
    tags$head(tags$style(HTML("
      .skin-blue .main-header .logo { background-color: #1a237e; font-weight: bold; }
      .skin-blue .main-header .navbar { background-color: #283593; }
      .skin-blue .main-sidebar { background-color: #1a237e; }
      .skin-blue .sidebar-menu > li.active > a,
      .skin-blue .sidebar-menu > li:hover > a {
        background-color: #3949ab; border-left: 3px solid #7986cb;
      }
      .content-wrapper { background-color: #f5f6fa; }
      .box { border-top: 3px solid #3949ab; }
    "))),

    tabItems(

      # ── TAB 1: OVERVIEW ──────────────────────────────────────
      tabItem(tabName = "overview",
        fluidRow(
          valueBoxOutput("total_employees",  width = 3),
          valueBoxOutput("avg_productivity", width = 3),
          valueBoxOutput("top_performers",   width = 3),
          valueBoxOutput("avg_training",     width = 3)
        ),
        fluidRow(
          box(title = "Productivity Distribution by Department",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("dept_boxplot", height = "320px")),
          box(title = "Performance Rating Distribution",
              status = "primary", solidHeader = TRUE, width = 6,
              plotlyOutput("perf_pie", height = "320px"))
        ),
        fluidRow(
          box(title = "Project Summary", status = "info", solidHeader = TRUE, width = 12,
              HTML("<h4><b>Problem Statement 13 — Workforce Productivity Analytics</b></h4>
                   <p>Organizations lack clear insights into factors driving employee productivity.
                   This project analyses workforce data to <b>identify productivity drivers</b>
                   and improve performance management using:</p>
                   <ul>
                     <li>Exploratory Data Analysis (EDA)</li>
                     <li>Correlation Analysis</li>
                     <li>Linear Regression (predict productivity score)</li>
                     <li>Logistic Regression (predict high/low performer)</li>
                     <li>Random Forest Feature Importance</li>
                     <li>Interactive Prediction Tool</li>
                   </ul>
                   <p><b>Dataset:</b> 300 synthetic employees across 5 departments with 12 features.</p>"))
        )
      ),

      # ── TAB 2: EDA ───────────────────────────────────────────
      tabItem(tabName = "eda",
        fluidRow(
          box(title = "EDA Controls", status = "warning", solidHeader = TRUE, width = 3,
              selectInput("eda_xvar", "X Variable",
                          choices  = c("Experience","TrainingHours","WorkLifeBalance",
                                       "ManagerScore","OvertimeHours","RemoteDays","Age","TeamSize"),
                          selected = "TrainingHours"),
              selectInput("eda_color", "Color By",
                          choices  = c("Department","SalaryBand","PerformanceRating"),
                          selected = "Department"),
              selectInput("eda_plot_type", "Plot Type",
                          choices  = c("Scatter Plot","Box Plot","Histogram","Bar Chart"),
                          selected = "Scatter Plot"),
              actionButton("update_eda", "Update Plot", class = "btn-primary btn-block")
          ),
          box(title = "Exploratory Plot", status = "primary", solidHeader = TRUE, width = 9,
              plotlyOutput("eda_plot", height = "400px"))
        ),
        fluidRow(
          box(title = "Summary Statistics", status = "info", solidHeader = TRUE, width = 12,
              DTOutput("summary_table"))
        )
      ),

      # ── TAB 3: CORRELATION MATRIX ─────────────────────────────
      tabItem(tabName = "corr",
        fluidRow(
          box(title = "Correlation Matrix — Numeric Features", status = "primary",
              solidHeader = TRUE, width = 8,
              plotOutput("corr_plot", height = "500px")),
          box(title = "Interpretation", status = "info", solidHeader = TRUE, width = 4,
              HTML("<b>Key Findings:</b><br><br>
                   <ul>
                     <li><b>Manager Score</b> shows a strong positive correlation with Productivity Score.</li>
                     <li><b>Training Hours</b> and <b>Work-Life Balance</b> are moderate positive drivers.</li>
                     <li><b>Overtime Hours</b> shows a negative correlation.</li>
                     <li><b>Experience</b> positively correlates, reflecting skill accumulation.</li>
                     <li><b>Remote Days</b> shows a mild positive effect on productivity.</li>
                   </ul>
                   <br><i>Color scale: Blue = Positive, Red = Negative correlation.</i>"))
        )
      ),

      # ── TAB 4: REGRESSION ─────────────────────────────────────
      tabItem(tabName = "regression",
        fluidRow(
          tabBox(title = "Regression Models", width = 12,
            tabPanel("Linear Regression",
              fluidRow(
                box(title = "Model Summary", status = "primary", solidHeader = TRUE, width = 6,
                    verbatimTextOutput("lm_summary")),
                box(title = "Actual vs Predicted", status = "success", solidHeader = TRUE, width = 6,
                    plotlyOutput("lm_plot", height = "350px"))
              ),
              fluidRow(
                box(title = "Residual Plot", status = "warning", solidHeader = TRUE, width = 6,
                    plotlyOutput("residual_plot", height = "300px")),
                box(title = "Coefficient Plot", status = "info", solidHeader = TRUE, width = 6,
                    plotlyOutput("coef_plot", height = "300px"))
              )
            ),
            tabPanel("Logistic Regression",
              fluidRow(
                box(title = "Model Summary", status = "primary", solidHeader = TRUE, width = 6,
                    verbatimTextOutput("logit_summary")),
                box(title = "Confusion Matrix & Accuracy", status = "success", solidHeader = TRUE, width = 6,
                    verbatimTextOutput("confusion_matrix"),
                    br(),
                    verbatimTextOutput("logit_accuracy"))
              )
            )
          )
        )
      ),

      # ── TAB 5: RANDOM FOREST ──────────────────────────────────
      tabItem(tabName = "rf",
        fluidRow(
          box(title = "Feature Importance (Random Forest)", status = "primary",
              solidHeader = TRUE, width = 8,
              plotlyOutput("rf_importance_plot", height = "400px")),
          box(title = "Insights", status = "success", solidHeader = TRUE, width = 4,
              verbatimTextOutput("rf_summary"),
              br(),
              HTML("<b>Business Insight:</b><br>
                   The Random Forest model ranks features by their contribution to
                   reducing prediction error. Focus HR interventions on the top-ranked
                   drivers to maximize ROI on employee performance programs."))
        ),
        fluidRow(
          box(title = "OOB MSE vs Number of Trees", status = "info",
              solidHeader = TRUE, width = 12,
              plotOutput("rf_error_plot", height = "280px"))
        )
      ),

      # ── TAB 6: PREDICTION (FIXED LAYOUT) ─────────────────────
      tabItem(tabName = "predict",
        fluidRow(
          # LEFT: inputs
          box(title = "Employee Input Parameters", status = "warning",
              solidHeader = TRUE, width = 4,
              sliderInput("p_experience", "Years of Experience", 1, 20, 5, step = 0.5),
              sliderInput("p_training",   "Training Hours",      5, 80, 30),
              sliderInput("p_wlb",        "Work-Life Balance (1-5)", 1, 5, 3, step = 0.5),
              sliderInput("p_manager",    "Manager Score (1-10)", 1, 10, 7, step = 0.5),
              sliderInput("p_overtime",   "Overtime Hours",      0, 30, 10),
              sliderInput("p_remote",     "Remote Days / Week",  0, 5, 2),
              selectInput("p_salary",     "Salary Band",
                          choices = c("Low","Mid","High"), selected = "Mid"),
              sliderInput("p_teamsize",   "Team Size", 3, 20, 8),
              actionButton("predict_btn", "Predict Productivity",
                           class = "btn-success btn-block btn-lg")
          ),

          # RIGHT: results — value boxes in their own row, then gauge below
          box(title = "Prediction Results", status = "success",
              solidHeader = TRUE, width = 8,
              # FIX: value boxes in fluidRow so they don't overlap the gauge
              fluidRow(
                valueBoxOutput("pred_score", width = 6),
                valueBoxOutput("pred_class", width = 6)
              ),
              hr(),
              plotlyOutput("pred_gauge", height = "300px"),
              br(),
              uiOutput("pred_recommendation")
          )
        )
      ),

      # ── TAB 7: DATASET ────────────────────────────────────────
      tabItem(tabName = "data",
        fluidRow(
          box(title = "Workforce Dataset (300 Employees)", status = "primary",
              solidHeader = TRUE, width = 12,
              DTOutput("full_data_table"))
        )
      )
    )
  )
)

# ============================================================
# SECTION 4: SHINY SERVER
# ============================================================

server <- function(input, output, session) {

  # ── OVERVIEW VALUE BOXES ─────────────────────────────────
  output$total_employees <- renderValueBox({
    valueBox(nrow(workforce_data), "Total Employees",
             icon = icon("users"), color = "blue")
  })
  output$avg_productivity <- renderValueBox({
    valueBox(round(mean(workforce_data$ProductivityScore), 1),
             "Avg Productivity Score", icon = icon("chart-line"), color = "green")
  })
  output$top_performers <- renderValueBox({
    n_top <- sum(workforce_data$PerformanceRating == "Excellent")
    valueBox(paste0(n_top, " (", round(n_top / nrow(workforce_data) * 100), "%)"),
             "Excellent Performers", icon = icon("star"), color = "yellow")
  })
  output$avg_training <- renderValueBox({
    valueBox(round(mean(workforce_data$TrainingHours), 1),
             "Avg Training Hours", icon = icon("graduation-cap"), color = "purple")
  })

  # ── OVERVIEW PLOTS ───────────────────────────────────────
  output$dept_boxplot <- renderPlotly({
    p <- ggplot(workforce_data,
                aes(x = Department, y = ProductivityScore, fill = Department)) +
      geom_boxplot(alpha = 0.8, outlier.colour = "red", outlier.size = 1.5) +
      theme_minimal(base_size = 11) +
      labs(x = NULL, y = "Productivity Score") +
      theme(legend.position = "none",
            axis.text.x = element_text(angle = 15, hjust = 1))
    ggplotly(p) %>% layout(showlegend = FALSE)
  })

  output$perf_pie <- renderPlotly({
    df <- workforce_data %>% count(PerformanceRating)
    plot_ly(df, labels = ~PerformanceRating, values = ~n, type = "pie",
            textinfo = "label+percent",
            marker = list(colors = c("#ef5350","#ffa726","#42a5f5","#66bb6a")))
  })

  # ── EDA PLOT (aes_string replaced with .data[[]]) ────────
  eda_reactive <- eventReactive(input$update_eda, {
    list(xvar  = input$eda_xvar,
         color = input$eda_color,
         type  = input$eda_plot_type)
  }, ignoreNULL = FALSE)

  output$eda_plot <- renderPlotly({
    params <- eda_reactive()
    xv <- params$xvar
    cv <- params$color
    pt <- params$type

    p <- if (pt == "Scatter Plot") {
      ggplot(workforce_data,
             aes(x = .data[[xv]], y = ProductivityScore, color = .data[[cv]])) +
        geom_point(alpha = 0.7, size = 2) +
        geom_smooth(method = "lm", se = FALSE, color = "black") +
        labs(x = xv, y = "Productivity Score") + theme_minimal()

    } else if (pt == "Box Plot") {
      ggplot(workforce_data,
             aes(x = .data[[cv]], y = .data[[xv]], fill = .data[[cv]])) +
        geom_boxplot(alpha = 0.8) + theme_minimal() +
        labs(x = cv, y = xv) +
        theme(axis.text.x = element_text(angle = 20, hjust = 1),
              legend.position = "none")

    } else if (pt == "Histogram") {
      ggplot(workforce_data,
             aes(x = .data[[xv]], fill = .data[[cv]])) +
        geom_histogram(bins = 20, alpha = 0.8, position = "identity") +
        labs(x = xv) + theme_minimal()

    } else {
      ggplot(workforce_data,
             aes(x = .data[[cv]], fill = .data[[cv]])) +
        geom_bar(alpha = 0.9) + theme_minimal() +
        labs(x = cv) +
        theme(axis.text.x = element_text(angle = 20, hjust = 1),
              legend.position = "none")
    }
    ggplotly(p)
  })

  output$summary_table <- renderDT({
    num_vars <- c("Age","Experience","TrainingHours","WorkLifeBalance",
                  "ManagerScore","TeamSize","OvertimeHours","RemoteDays","ProductivityScore")
    sm <- data.frame(
      Variable = num_vars,
      Min      = sapply(workforce_data[, num_vars], min),
      Mean     = round(sapply(workforce_data[, num_vars], mean), 2),
      Median   = sapply(workforce_data[, num_vars], median),
      Max      = sapply(workforce_data[, num_vars], max),
      SD       = round(sapply(workforce_data[, num_vars], sd), 2)
    )
    datatable(sm, options = list(pageLength = 10, dom = "t"), rownames = FALSE)
  })

  # ── CORRELATION MATRIX ───────────────────────────────────
  output$corr_plot <- renderPlot({
    num_cols <- c("Age","Experience","TrainingHours","WorkLifeBalance",
                  "ManagerScore","TeamSize","OvertimeHours","RemoteDays","ProductivityScore")
    cor_matrix <- cor(workforce_data[, num_cols], use = "complete.obs")
    corrplot(cor_matrix, method = "color", type = "upper", order = "hclust",
             addCoef.col = "black", number.cex = 0.75, tl.cex = 0.9,
             col    = colorRampPalette(c("#d32f2f","white","#1565c0"))(200),
             tl.col = "black", tl.srt = 45, diag = FALSE,
             title  = "Pearson Correlation Matrix", mar = c(0, 0, 2, 0))
  })

  # ── LINEAR REGRESSION ────────────────────────────────────
  output$lm_summary <- renderPrint({ summary(lm_model) })

  output$lm_plot <- renderPlotly({
    preds <- predict(lm_model, workforce_data)
    df    <- data.frame(Actual = workforce_data$ProductivityScore, Predicted = preds)
    p <- ggplot(df, aes(x = Actual, y = Predicted)) +
      geom_point(alpha = 0.5, color = "#3949ab", size = 1.5) +
      geom_abline(slope = 1, intercept = 0, color = "red",
                  linetype = "dashed", linewidth = 1) +
      labs(title = "Actual vs Predicted Productivity",
           x = "Actual", y = "Predicted") +
      theme_minimal()
    ggplotly(p)
  })

  output$residual_plot <- renderPlotly({
    resids      <- residuals(lm_model)
    fitted_vals <- fitted(lm_model)
    p <- ggplot(data.frame(Fitted = fitted_vals, Residuals = resids),
                aes(x = Fitted, y = Residuals)) +
      geom_point(alpha = 0.5, color = "#e65100", size = 1.5) +
      geom_hline(yintercept = 0, color = "blue", linetype = "dashed") +
      labs(title = "Residuals vs Fitted",
           x = "Fitted Values", y = "Residuals") +
      theme_minimal()
    ggplotly(p)
  })

  output$coef_plot <- renderPlotly({
    coefs             <- as.data.frame(summary(lm_model)$coefficients)
    coefs$Variable    <- rownames(coefs)
    coefs             <- coefs[coefs$Variable != "(Intercept)", ]
    names(coefs)[1:2] <- c("Estimate","SE")
    coefs$Significant <- ifelse(coefs$`Pr(>|t|)` < 0.05, "Yes", "No")
    p <- ggplot(coefs,
                aes(x = reorder(Variable, Estimate), y = Estimate, fill = Significant)) +
      geom_col(alpha = 0.85) + coord_flip() +
      scale_fill_manual(values = c("Yes" = "#388e3c", "No" = "#b0bec5")) +
      labs(title = "Regression Coefficients", x = NULL, y = "Estimate") +
      theme_minimal()
    ggplotly(p)
  })

  # ── LOGISTIC REGRESSION ──────────────────────────────────
  output$logit_summary <- renderPrint({ summary(logit_model) })

  output$confusion_matrix <- renderPrint({
    pred_prob  <- predict(logit_model, workforce_data, type = "response")
    pred_class <- ifelse(pred_prob > 0.5, 1, 0)
    cat("=== Confusion Matrix ===\n")
    print(table(Predicted = pred_class, Actual = workforce_data$HighPerformer))
  })

  output$logit_accuracy <- renderPrint({
    pred_prob  <- predict(logit_model, workforce_data, type = "response")
    pred_class <- ifelse(pred_prob > 0.5, 1, 0)
    acc        <- mean(pred_class == workforce_data$HighPerformer)
    cat("Accuracy:", round(acc * 100, 2), "%\n")
    cat("(High Performer = Good or Excellent rating)\n")
  })

  # ── RANDOM FOREST ────────────────────────────────────────
  output$rf_importance_plot <- renderPlotly({
    p <- ggplot(rf_importance,
                aes(x = reorder(Feature, `%IncMSE`), y = `%IncMSE`, fill = `%IncMSE`)) +
      geom_col(alpha = 0.9) + coord_flip() +
      scale_fill_gradient(low = "#90caf9", high = "#1565c0") +
      labs(title = "Feature Importance (% Increase in MSE)",
           x = "Feature", y = "% Increase in MSE") +
      theme_minimal() + theme(legend.position = "none")
    ggplotly(p)
  })

  output$rf_summary <- renderPrint({
    last_idx <- length(rf_model$mse)
    oob_r2   <- round(1 - rf_model$mse[last_idx] / var(workforce_data$ProductivityScore), 3)
    oob_rmse <- round(sqrt(rf_model$mse[last_idx]), 2)
    cat("Random Forest Model\n")
    cat("Trees   :", rf_model$ntree, "\n")
    cat("OOB R2  :", oob_r2, "\n")
    cat("OOB RMSE:", oob_rmse, "\n\n")
    cat("Top 3 Productivity Drivers:\n")
    cat(paste0("1. ", rf_importance$Feature[1], "\n"))
    cat(paste0("2. ", rf_importance$Feature[2], "\n"))
    cat(paste0("3. ", rf_importance$Feature[3], "\n"))
  })

  # FIXED: regression RF has only mse vector, not err.rate matrix
  output$rf_error_plot <- renderPlot({
    mse_vec <- rf_model$mse
    plot(seq_along(mse_vec), mse_vec,
         type = "l", col = "#1565c0", lwd = 2,
         main = "OOB MSE vs Number of Trees",
         xlab = "Number of Trees", ylab = "OOB MSE")
    grid()
    abline(h = min(mse_vec), col = "red", lty = 2, lwd = 1.5)
    legend("topright",
           legend = c("OOB MSE", paste0("Min MSE = ", round(min(mse_vec), 2))),
           col    = c("#1565c0", "red"),
           lty    = c(1, 2), lwd = 2, cex = 0.9)
  })

  # ── PREDICTION ───────────────────────────────────────────
  pred_result <- eventReactive(input$predict_btn, {
    new_emp <- data.frame(
      Experience      = input$p_experience,
      TrainingHours   = input$p_training,
      WorkLifeBalance = input$p_wlb,
      ManagerScore    = input$p_manager,
      OvertimeHours   = input$p_overtime,
      RemoteDays      = input$p_remote,
      SalaryBand      = input$p_salary,
      TeamSize        = input$p_teamsize,
      stringsAsFactors = FALSE
    )

    lm_score <- round(predict(lm_model, new_emp), 1)
    lm_score <- min(max(lm_score, 20), 100)

    rf_score <- round(predict(rf_model, new_emp), 1)
    rf_score <- min(max(rf_score, 20), 100)

    avg_score <- round((lm_score + rf_score) / 2, 1)

    rating <- if (avg_score >= 80)       "Excellent"
              else if (avg_score >= 65)  "Good"
              else if (avg_score >= 50)  "Average"
              else                       "Below Average"

    list(score    = avg_score,
         rating   = rating,
         lm_score = lm_score,
         rf_score = rf_score)
  }, ignoreNULL = FALSE)

  # Prediction value boxes — inside fluidRow in UI so no overlap
  output$pred_score <- renderValueBox({
    r   <- pred_result()
    col <- if (r$score >= 75) "green" else if (r$score >= 55) "yellow" else "red"
    valueBox(r$score, "Predicted Productivity Score",
             icon = icon("chart-line"), color = col)
  })

  output$pred_class <- renderValueBox({
    r   <- pred_result()
    col <- switch(r$rating,
                  "Excellent"     = "green",
                  "Good"          = "blue",
                  "Average"       = "yellow",
                  "Below Average" = "red",
                  "red")
    valueBox(r$rating, "Performance Rating", icon = icon("star"), color = col)
  })

  # Gauge — clean, no title overlap
  output$pred_gauge <- renderPlotly({
    r <- pred_result()
    plot_ly(
      type  = "indicator",
      mode  = "gauge+number+delta",
      value = r$score,
      delta = list(
        reference   = round(mean(workforce_data$ProductivityScore), 1),
        valueformat = ".1f",
        increasing  = list(color = "#388e3c"),
        decreasing  = list(color = "#c62828")
      ),
      gauge = list(
        axis  = list(range = c(20, 100), tickwidth = 1, tickcolor = "gray"),
        steps = list(
          list(range = c(20, 50),  color = "#ffcdd2"),
          list(range = c(50, 65),  color = "#fff9c4"),
          list(range = c(65, 80),  color = "#c8e6c9"),
          list(range = c(80, 100), color = "#a5d6a7")
        ),
        threshold = list(line = list(color = "red", width = 4), value = 65),
        bar = list(color = "#1565c0", thickness = 0.25)
      ),
      number = list(font = list(size = 48, color = "#1a237e"))
    ) %>%
      layout(
        margin = list(t = 10, b = 20, l = 40, r = 40),
        annotations = list(list(
          x = 0.5, y = 0.15,
          text = paste0("Dataset Avg: ",
                        round(mean(workforce_data$ProductivityScore), 1)),
          showarrow = FALSE,
          font = list(size = 12, color = "gray50")
        ))
      )
  })

  output$pred_recommendation <- renderUI({
    r    <- pred_result()
    recs <- character(0)

    if (input$p_training < 30)   recs <- c(recs, "📚 Increase training hours (currently below average).")
    if (input$p_wlb < 3)         recs <- c(recs, "⚖️ Improve work-life balance initiatives.")
    if (input$p_manager < 6)     recs <- c(recs, "👔 Manager effectiveness coaching recommended.")
    if (input$p_overtime > 20)   recs <- c(recs, "⏰ Reduce overtime — negatively impacts productivity.")
    if (input$p_salary == "Low") recs <- c(recs, "💰 Consider salary revision for this band.")

    body <- if (length(recs) == 0) {
      "✅ Employee parameters are well-optimized. Maintain current conditions."
    } else {
      paste0("<ul>", paste0("<li>", recs, "</li>", collapse = ""), "</ul>")
    }

    HTML(paste0(
      "<div style='background:#e3f2fd;padding:15px;border-radius:8px;",
      "border-left:4px solid #1565c0;margin-top:8px'>",
      "<b>💡 Performance Recommendations:</b><br>", body,
      "<hr style='margin:8px 0'>",
      "<small>LM Score: <b>", r$lm_score,
      "</b> &nbsp;|&nbsp; RF Score: <b>", r$rf_score,
      "</b> &nbsp;|&nbsp; Ensemble Avg: <b>", r$score, "</b></small>",
      "</div>"
    ))
  })

  # ── FULL DATASET TABLE ───────────────────────────────────
  output$full_data_table <- renderDT({
    display_df <- workforce_data[, !names(workforce_data) %in% "HighPerformer"]
    datatable(display_df,
              options  = list(pageLength = 15, scrollX = TRUE),
              filter   = "top",
              rownames = FALSE) %>%
      formatStyle(
        "ProductivityScore",
        background         = styleColorBar(range(workforce_data$ProductivityScore), "#bbdefb"),
        backgroundSize     = "100% 90%",
        backgroundRepeat   = "no-repeat",
        backgroundPosition = "center"
      )
  })
}

# ============================================================
# SECTION 5: RUN APPLICATION
# ============================================================

shinyApp(ui = ui, server = server)
