library(dplyr)
library(ggplot2)
library(FNN)
library(rpart)
library(randomForest)
library(xgboost)

PSDS_PATH <- file.path(getwd())

loan200 <- read.csv(file.path(PSDS_PATH, 'data', 'loan200.csv'), stringsAsFactors=TRUE)
loan200$outcome <- ordered(loan200$outcome, levels=c('paid off', 'default'))

loan3000 <- read.csv(file.path(PSDS_PATH, 'data', 'loan3000.csv'), stringsAsFactors=TRUE)
loan3000$outcome <- ordered(loan3000$outcome, levels=c('paid off', 'default'))

loan_data <- read.csv(file.path(PSDS_PATH, 'data', 'loan_data.csv.gz'), stringsAsFactors=TRUE)
loan_data <- dplyr::select(loan_data, -X, -status)
loan_data$outcome <- ordered(loan_data$outcome, levels=c('paid off', 'default'))

# Set this if XGBoost returns training errors of 0
Sys.setenv(KMP_DUPLICATE_LIB_OK = "TRUE")


# SIMPLE TREE

loan_tree <- rpart(
  outcome ~ borrower_score + payment_inc_ratio,
  data = loan3000,
  control = rpart.control(cp = 0.005)
)



plot(loan_tree, uniform=TRUE, margin=0.05)
text(loan_tree)








