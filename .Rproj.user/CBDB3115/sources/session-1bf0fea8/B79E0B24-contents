# =========================================================
# Decision Tree Classification Framework using rpart
# =========================================================

# -----------------------------
# 1. Load Required Libraries
# -----------------------------
library(readxl)
library(caret)
library(rpart)
library(rpart.plot)

# -----------------------------
# 2. Import Dataset
# -----------------------------
# Replace path if necessary
df <- read_excel("df_final.xlsx")

# View structure
str(df)

# -------------------------------------------------
# 3. Convert Target Variable to Factor (IMPORTANT)
# -------------------------------------------------
# Replace "Diagnosis" with your actual target variable

df$diag_ord <- as.factor(df$diag_ord)

# ---------------------------------------------
# 4. Train-Test Split (80% Train / 20% Test)
# ---------------------------------------------
set.seed(123)  # Reproducibility

train_index <- createDataPartition(
  y = df$diag_ord,
  p = 0.80,
  list = FALSE
)

train_data <- df[train_index, ]
test_data  <- df[-train_index, ]

# Check dimensions
dim(train_data)
dim(test_data)

# ---------------------------------------------
# 5. Build Decision Tree Model
# ---------------------------------------------
# method = "class" for classification
# parms = list(split = "information")
# Other option: split = "gini"

tree_model <- rpart(
  Diagnosis ~ .,
  data = train_data,
  method = "class",
  parms = list(split = "information"),
  control = rpart.control(
    cp = 0.001,      # Small cp to grow larger tree initially
    minsplit = 10,
    maxdepth = 10
  )
)

# ---------------------------------------------
# 6. Display Tree Summary
# ---------------------------------------------
summary(tree_model)

# ---------------------------------------------
# 7. Visualize the Decision Tree
# ---------------------------------------------
rpart.plot(
  tree_model,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  box.palette = "Blues",
  shadow.col = "gray",
  nn = TRUE,
  main = "Decision Tree Classification"
)

# ---------------------------------------------
# 8. Display Complexity Parameter (CP) Table
# ---------------------------------------------
printcp(tree_model)

# Optional visual plot of CP values
plotcp(tree_model)

# ------------------------------------------------------
# 9. Identify Optimal CP (Minimum Cross-Validation Error)
# ------------------------------------------------------
optimal_cp <- tree_model$cptable[
  which.min(tree_model$cptable[, "xerror"]),
  "CP"
]

optimal_cp

# ---------------------------------------------
# 10. Prune the Tree
# ---------------------------------------------
pruned_tree <- prune(
  tree_model,
  cp = optimal_cp
)

# ---------------------------------------------
# 11. Visualize Pruned Tree
# ---------------------------------------------
rpart.plot(
  pruned_tree,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  box.palette = "Greens",
  shadow.col = "gray",
  nn = TRUE,
  main = "Pruned Decision Tree"
)

# ---------------------------------------------
# 12. Predictions on Test Data
# ---------------------------------------------
predictions <- predict(
  pruned_tree,
  newdata = test_data,
  type = "class"
)

# ---------------------------------------------
# 13. Confusion Matrix
# ---------------------------------------------
conf_matrix <- confusionMatrix(
  predictions,
  test_data$Diagnosis
)

conf_matrix

# ---------------------------------------------
# 14. Overall Accuracy
# ---------------------------------------------
accuracy <- conf_matrix$overall["Accuracy"]

accuracy

# Print accuracy percentage
cat("Overall Accuracy:", round(accuracy * 100, 2), "%\n")