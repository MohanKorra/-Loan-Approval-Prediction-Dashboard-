# ============================
# LOAN APPROVAL PREDICTION APP (CLEAN FIXED)
# ============================

suppressPackageStartupMessages({
  library(tidyverse)
  library(caret)
  library(rpart)
  library(e1071)
  library(ggplot2)
  library(shiny)
})

# ---- Load Data ----
loan_df <- read.csv("C:/Users/mohan/OneDrive/Documents/Desktop/R data set/loan_approval_dataset.csv",
                    stringsAsFactors = FALSE)

# Drop ID column
loan_df$loan_id <- NULL

# Clean target column
loan_df$loan_status <- trimws(loan_df$loan_status)  # remove extra spaces
loan_df$loan_status <- factor(loan_df$loan_status)

# Remove rows with NA
loan_df <- na.omit(loan_df)

# ---- Train/Test Split ----
set.seed(123)
index <- createDataPartition(loan_df$loan_status, p = 0.8, list = FALSE)
train <- loan_df[index, ]
test  <- loan_df[-index, ]

# ---- Formula ----
target <- loan_status ~ .

# ---- Models ----
# Decision Tree
dt_model <- rpart(target, data = train, method = "class")
dt_pred  <- predict(dt_model, test, type = "class")
conf_dt  <- confusionMatrix(dt_pred, test$loan_status, positive = "Approved")

# SVM (linear)
svm_model <- train(target, data = train, method = "svmLinear",
                   preProcess = c("center","scale"),
                   trControl = trainControl(method="cv", number=5))
svm_pred  <- predict(svm_model, test)
conf_svm  <- confusionMatrix(svm_pred, test$loan_status, positive = "Approved")

# ---- Accuracy Comparison ----
accuracy_df <- data.frame(
  Model = c("Decision Tree","SVM"),
  Accuracy = c(conf_dt$overall["Accuracy"], conf_svm$overall["Accuracy"]) * 100
)

acc_plot <- ggplot(accuracy_df, aes(Model, Accuracy, fill = Model)) +
  geom_col(width=0.6) +
  geom_text(aes(label = round(Accuracy,2)), vjust=-0.5) +
  ylim(0,100) +
  theme_minimal() +
  labs(title="Model Accuracy Comparison", y="Accuracy (%)")

# Confusion Matrices
dt_table <- as.data.frame(table(Predicted = dt_pred, Actual = test$loan_status))
svm_table <- as.data.frame(table(Predicted = svm_pred, Actual = test$loan_status))

dt_plot <- ggplot(dt_table, aes(Actual, Predicted, fill=Freq)) +
  geom_tile() + geom_text(aes(label=Freq)) +
  scale_fill_gradient(low="white", high="pink") +
  labs(title="Decision Tree Confusion Matrix")

svm_plot <- ggplot(svm_table, aes(Actual, Predicted, fill=Freq)) +
  geom_tile() + geom_text(aes(label=Freq)) +
  scale_fill_gradient(low="white", high="green") +
  labs(title="SVM Confusion Matrix")

# ============================
# SHINY APP
# ============================
ui <- fluidPage(
  titlePanel("Loan Approval Prediction"),
  sidebarLayout(
    sidebarPanel(
      h4("Enter Applicant Details"),
      numericInput("no_of_dependents","No. of Dependents",0, min=0, max=10),
      selectInput("education","Education",choices=levels(train$education)),
      selectInput("self_employed","Self Employed",choices=levels(train$self_employed)),
      numericInput("income_annum","Annual Income",1000000, min=0),
      numericInput("loan_amount","Loan Amount",5000000, min=0),
      numericInput("loan_term","Loan Term (months)",12, min=1),
      numericInput("cibil_score","CIBIL Score",600, min=300, max=900),
      numericInput("res_assets","Residential Assets Value",1000000, min=0),
      numericInput("com_assets","Commercial Assets Value",500000, min=0),
      numericInput("lux_assets","Luxury Assets Value",300000, min=0),
      numericInput("bank_assets","Bank Asset Value",200000, min=0),
      actionButton("predict_btn","Predict")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Accuracy", plotOutput("accPlot")),
        tabPanel("Decision Tree CM", plotOutput("dtCM")),
        tabPanel("SVM CM", plotOutput("svmCM")),
        tabPanel("Predict", tableOutput("predOut"))
      )
    )
  )
)

server <- function(input, output, session){
  output$accPlot <- renderPlot(acc_plot)
  output$dtCM    <- renderPlot(dt_plot)
  output$svmCM   <- renderPlot(svm_plot)
  
  new_data <- reactive({
    tibble(
      no_of_dependents = input$no_of_dependents,
      education        = factor(input$education, levels=levels(train$education)),
      self_employed    = factor(input$self_employed, levels=levels(train$self_employed)),
      income_annum     = input$income_annum,
      loan_amount      = input$loan_amount,
      loan_term        = input$loan_term,
      cibil_score      = input$cibil_score,
      residential_assets_value = input$res_assets,
      commercial_assets_value  = input$com_assets,
      luxury_assets_value      = input$lux_assets,
      bank_asset_value         = input$bank_assets
    )
  })
  
  output$predOut <- renderTable({
    req(input$predict_btn)
    nd <- new_data()
    tibble(
      Model=c("Decision Tree","SVM"),
      Prediction=c(as.character(predict(dt_model,nd,type="class")),
                   as.character(predict(svm_model,nd)))
    )
  })
}

shinyApp(ui, server)
