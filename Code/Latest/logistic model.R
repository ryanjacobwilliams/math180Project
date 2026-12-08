# ============================================================
# NBA All-Star Prediction: Logistic Regression
# ============================================================

library(pROC)
library(PRROC)
library(glmnet)

# 1. Import and prepare data

set.seed(1)

data <- read.csv(
  "C:/Users/User/OneDrive/Desktop/UC Merced/Senior Year/Fall 2026/Math 180/project/math180Project/Data/Latest data as of 11.20.csv",
  stringsAsFactors = TRUE, na.strings = c("", "NA", "#N/A"))

data$Team <- NULL

# Remove undrafted players
data <- data[!is.na(data$Draft.Year) & !is.na(data$Draft..), ]

# Separate identifiers from model predictors
player_id <- data[, c("Player", "Season")]
model_data <- data[, !names(data) %in% c("Player", "Season")]

# Set response variable
model_data$AllStar <- factor(model_data$AllStar,levels = c("No", "Yes"))

# 2. Training and test split (80/20)

train_idx <- sample(seq_len(nrow(model_data)), floor(0.8 * nrow(model_data)))

train_data <- model_data[train_idx, ]
test_data <- model_data[-train_idx, ]

# Check response proportions
cat("Training Set Proportions:")
print(prop.table(table(train_data$AllStar)))
cat("\nTesting Set Proportions:")
print(prop.table(table(test_data$AllStar)))

# 3. Fit logistic regression

logistic_model <- glm(AllStar ~ ., data = train_data, family = binomial)

cat("\nSummary of Logistic Model:")
print(summary(logistic_model))

# 4. Test-set predictions and confusion matrix

test_prob <- predict(logistic_model,newdata = test_data,type = "response")

test_pred <- factor(ifelse(test_prob >= 0.33, "Yes", "No"), levels = c("No", "Yes"))

conf_matrix <- table(Actual = test_data$AllStar, Predicted = test_pred)

# Counts and percentages of entire test set
cat("\nConfusion Matrix:\n")
print(conf_matrix)
cat("\nPerentage Confusion Matrix:\n")
print(round(100 * prop.table(conf_matrix), 2))

# Classification metrics
TP <- conf_matrix["Yes", "Yes"]
TN <- conf_matrix["No", "No"]
FP <- conf_matrix["No", "Yes"]
FN <- conf_matrix["Yes", "No"]

accuracy <- (TP + TN) / sum(conf_matrix)
precision <- TP/ (TP + FP)
sensitivity <- TP/ (TP + FN)
specificity <- TN/ (TN + FP)

classification_metrics <- c(Accuracy = accuracy, Precision = precision, Sensitivity = sensitivity, Specificity = specificity)

cat("\nClassification Metrics:\n")
print(classification_metrics)

# 5. ROC curve

roc_model <- roc(response = test_data$AllStar, predictor = test_prob, levels = c("No", "Yes"), direction = "<", quiet = TRUE)

plot(roc_model, main = "ROC Curve: Logistic Regression", col = "blue", lwd = 2)

# 6. Precision-Recall curve

positive_scores <- test_prob[test_data$AllStar == "Yes"]
negative_scores <- test_prob[test_data$AllStar == "No"]

pr_model <- pr.curve(scores.class0 = positive_scores, scores.class1 = negative_scores, curve = TRUE)

plot(pr_model,main = "Sensitivity vs. Precision", xlab = "Sensitivity (Recall)", ylab = "Precision", color = "blue")

# 7. Stratified 10-fold cross-validation

K <- 10
folds <- integer(nrow(train_data))

# Assign folds within each response category
for (class in levels(train_data$AllStar)) {
  idx <- which(train_data$AllStar == class)
  folds[idx] <- sample(rep(1:K, length.out = length(idx)))
}

# Log-loss function
log_loss <- function(actual, predicted) {
  y <- as.integer(actual == "Yes")
  p <- pmin(pmax(predicted, 1e-15), 1 - 1e-15)
  
  -mean(y * log(p) + (1 - y) * log(1 - p))
}

cv_log_loss <- numeric(K)

for (k in 1:K) {
  
  # Split training data into folds
  fold_train <- train_data[folds != k, ]
  fold_valid <- train_data[folds == k, ]
  
  # Fit logistic regression
  fold_model <- glm(AllStar ~ ., data = fold_train, family = binomial)
  
  # Predict on validation fold
  fold_prob <- predict(fold_model, newdata = fold_valid, type = "response")
  
  # Calculate validation log-loss
  cv_log_loss[k] <- log_loss(fold_valid$AllStar, fold_prob)
}

# Cross-validation summary
cv_results <- data.frame(Fold = 1:K, Logistic_LogLoss = cv_log_loss)

cat("\nCross-Validation Results:\n")
print(cv_results)

cat("\nMean CV Log-Loss:", mean(cv_log_loss), "\n")
cat("SD CV Log-Loss:", sd(cv_log_loss), "\n")

# 8. Cross-validation plot

plot(1:K, cv_log_loss, type = "b", pch = 19, xlab = "Fold", ylab = "Validation Log-Loss", main = "10-Fold Cross-Validation")

abline(h = mean(cv_log_loss), col = "red", lty = 2)

## 9. Subset Selection

# Backward stepwise selection
glm.backward <- step(logistic_model, direction = "backward",trace = 0)

# Selected variables
cat("\nPredictors Selected for Backwards Stepwise Selection:\n")
print(attr(terms(glm.backward), "term.labels"))

# Model summary
cat("\nSummary of Backwards Stepwise Model:")
print(summary(glm.backward))

# Compare AIC
cat("\nAIC Comparison:\n")
print(AIC(logistic_model, glm.backward))

test_prob <- predict(glm.backward, newdata = test_data, type = "response")

test_pred <- factor(ifelse(test_prob >= 0.33, "Yes", "No"), levels = c("No", "Yes"))

conf_matrix <- table(Actual = test_data$AllStar, Predicted = test_pred)

# Counts and percentages of entire test set
cat("\nConfusion Matrix on Backward Stepwise Model:\n")
print(conf_matrix)
cat("\nPercent Confusion Matrix for Backward Stepwise Model:\n")
print(round(100 * prop.table(conf_matrix), 2))

TP <- conf_matrix["Yes", "Yes"]
TN <- conf_matrix["No", "No"]
FP <- conf_matrix["No", "Yes"]
FN <- conf_matrix["Yes", "No"]

accuracy <- (TP + TN) / sum(conf_matrix)
precision <- TP/ (TP + FP)
sensitivity <- TP/ (TP + FN)
specificity <- TN/ (TN + FP)

classification_metrics <- c(Accuracy = accuracy, Precision = precision, Sensitivity = sensitivity, Specificity = specificity)

cat("\nClassification Metrics for Backward Stepwise Model:\n")
print(classification_metrics)

# 10. Backward Selection Cross-Validation

# Store validation log-loss
backward.cv.error <- numeric(K)

for (k in 1:K) {
  
  fold_train <- train_data[folds != k, ]
  fold_valid <- train_data[folds == k, ]
  
  fold_full <- glm(AllStar ~ ., data = fold_train, family = binomial)
  
  # Perform backward selection on training fold
  fold_backward <- step(fold_full, direction = "backward", trace = 0)
  
  p <- predict(fold_backward, newdata = fold_valid, type = "response")
  
  backward.cv.error[k] <- log_loss(fold_valid$AllStar, p)
}

# Cross-validation summary
cv_results <- data.frame(Fold = 1:K, Logistic_LogLoss = backward.cv.error)

cat("\nBackwards Stepwise Results:\n")
print(cv_results)

cat("\nMean Backwards Stepwise CV Log-Loss:", mean(backward.cv.error))
cat("\nSD CV Log-Loss:", sd(backward.cv.error), "\n")

# 11. Ridge Logistic Regression

# Create predictor matrix
x.train <- model.matrix(AllStar ~ ., train_data)[, -1, drop = FALSE]
x.test <- model.matrix(AllStar ~ ., test_data)[, -1, drop = FALSE]
y.train <- as.integer(train_data$AllStar == "Yes")

# Lambda values
lambda.grid <- 10^seq(-3, 2, length = 100)

# Fit ridge regression
ridge.model <- glmnet(
  x.train,
  y.train,
  family = "binomial",
  alpha = 0,
  lambda = lambda.grid
)

# 10-fold cross-validation
ridge.cv <- cv.glmnet(
  x.train,
  y.train,
  family = "binomial",
  alpha = 0,
  lambda = lambda.grid,
  foldid = folds,
  type.measure = "deviance"
)

# Plot cross-validation
plot(ridge.cv)

cat("\nRidge Regression:\n")

# Optimal lambda
cat("Optimal Ridge Lambda:", ridge.cv$lambda.min, "\n")

# Mean CV log-loss
cat("Mean Ridge CV Log-Loss:",
    min(ridge.cv$cvm) / 2, "\n")

# Compare models
cv.comparison <- data.frame(Model = c("Full Logistic", "Backward Selection", "Ridge Regression"),
  CV_LogLoss = c(mean(cv_log_loss), mean(backward.cv.error),mean(min(ridge.cv$cvm) / 2)))

cat("\nCross-Validation Comparisons:\n")
print(cv.comparison)

# Predict probabilities on testing set
ridge.prob <- as.vector(
  predict(ridge.cv, newx = x.test,
          s = "lambda.min", type = "response")
)

# Classify observations
ridge.pred <- factor(
  ifelse(ridge.prob >= 0.33, "Yes", "No"),
  levels = c("No", "Yes")
)

# Confusion matrix
ridge.conf <- table(
  Actual = test_data$AllStar,
  Predicted = ridge.pred
)

cat("\nRidge Regression Confusion Matrix:\n")
print(ridge.conf)

# Classification metrics
TP <- ridge.conf["Yes", "Yes"]
TN <- ridge.conf["No", "No"]
FP <- ridge.conf["No", "Yes"]
FN <- ridge.conf["Yes", "No"]

accuracy <- (TP + TN) / sum(ridge.conf)
precision <- TP / (TP + FP)
sensitivity <- TP / (TP + FN)
specificity <- TN / (TN + FP)

ridge.metrics <- c(
  Accuracy = accuracy,
  Precision = precision,
  Sensitivity = sensitivity,
  Specificity = specificity
)

cat("\nRidge Regression Classification Metrics:\n")
print(ridge.metrics)

# 12 Assess overfitting

# Training Log-Loss
train.loss <- c(
  log_loss(train_data$AllStar,
           predict(logistic_model, type = "response")),
  
  log_loss(train_data$AllStar,
           predict(glm.backward, type = "response")),
  
  log_loss(train_data$AllStar,
           as.vector(predict(ridge.cv, newx = x.train,
                             s = "lambda.min", type = "response")))
)

# Cross-Validation Log-Loss
cv.loss <- c(
  mean(cv_log_loss),
  mean(backward.cv.error),
  min(ridge.cv$cvm) / 2
)

# Testing Log-Loss
test.loss <- c(
  log_loss(test_data$AllStar,
           predict(logistic_model, newdata = test_data,
                   type = "response")),
  
  log_loss(test_data$AllStar,
           predict(glm.backward, newdata = test_data,
                   type = "response")),
  
  log_loss(test_data$AllStar, ridge.prob)
)

# Compare Results
overfit.comparison <- data.frame(
  Model = c("Full Logistic",
            "Backward Selection",
            "Ridge Regression"),
  Training = train.loss,
  Validation = cv.loss,
  Testing = test.loss
)

cat("\nOverfitting Analysis:\n")
print(overfit.comparison)
# ============================================================
# 12. Export Model Plots as PNG Files
# ============================================================

# Set output directory
output_dir <- "results"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)


# 12.1 Logistic Regression ROC Curve
png(file.path(output_dir, "Logistic_ROC.png"),
    width = 1000, height = 800, res = 120)

plot(
  roc_model,
  main = "ROC Curve: Logistic Regression",
  col = "blue",
  lwd = 2
)

dev.off()


# 12.2 Precision-Recall Curve
png(file.path(output_dir, "Logistic_PR.png"),
    width = 1000, height = 800, res = 120)

plot(
  pr_model,
  main = "Precision-Recall Curve: Logistic Regression"
)

dev.off()


# 12.3 Logistic Regression Cross-Validation
png(file.path(output_dir, "Logistic_CV.png"),
    width = 1000, height = 800, res = 120)

plot(
  1:K,
  cv_log_loss,
  type = "b",
  pch = 19,
  xlab = "Fold",
  ylab = "Validation Log-Loss",
  main = "10-Fold Cross-Validation: Logistic Regression"
)

abline(h = mean(cv_log_loss), col = "red", lty = 2)

dev.off()


# 12.4 Ridge Coefficient Paths
png(file.path(output_dir, "Ridge_Coefficients.png"),
    width = 1500, height = 900, res = 120)

# Extract coefficients and predictor names
ridge.coef <- as.matrix(coef(ridge.model))[-1, ]
predictor.names <- rownames(ridge.coef)

# Assign colors
coef.colors <- rainbow(nrow(ridge.coef))

# Split plotting space between graph and legend
layout(matrix(c(1, 2), nrow = 1),
       widths = c(3.5, 1.5))

# Left panel: Coefficient paths
par(mar = c(5, 5, 4, 1))

matplot(
  -log(ridge.model$lambda),
  t(ridge.coef),
  type = "l",
  lty = 1,
  lwd = 2,
  col = coef.colors,
  xlab = "-Log(Lambda)",
  ylab = "Coefficients",
  main = "Ridge Logistic Regression: Coefficient Paths"
)

# Right panel: Legend
par(mar = c(5, 0, 4, 1))

plot.new()

legend(
  "topleft",
  legend = predictor.names,
  col = coef.colors,
  lty = 1,
  lwd = 2,
  cex = 0.85,
  bty = "n"
)

dev.off()


# 12.5 Ridge Cross-Validation
png(file.path(output_dir, "Ridge_CV.png"),
    width = 1000, height = 800, res = 120)

# Increase upper margin for coefficient counts
par(mar = c(5, 4, 6, 2))

plot(ridge.cv)

title(
  main = "Ridge Logistic Regression: Cross-Validation",
  line = 4
)

dev.off()


# 12.6 Model Comparison
png(file.path(output_dir, "Model_Comparison.png"),
    width = 1000, height = 800, res = 120)

par(mar = c(10, 5, 4, 2))

# Sort models by CV log-loss
cv.comparison <- cv.comparison[
  order(cv.comparison$CV_LogLoss), ]

# Create dot plot
plot(
  1:nrow(cv.comparison),
  cv.comparison$CV_LogLoss,
  type = "b",
  pch = 19,
  col = "blue",
  xaxt = "n",
  xlab = "",
  ylab = "Mean CV Log-Loss",
  main = "NBA All-Star Prediction: Model Comparison",
  ylim = range(cv.comparison$CV_LogLoss) + c(-0.001, 0.001)
)

axis(
  1,
  at = 1:nrow(cv.comparison),
  labels = cv.comparison$Model,
  las = 2
)

# Display exact values above points
text(
  1:nrow(cv.comparison),
  cv.comparison$CV_LogLoss,
  labels = round(cv.comparison$CV_LogLoss, 5),
  pos = 3,
  cex = 0.9
)

dev.off()

# 12.7 Predicted Probability Distribution
png(file.path(output_dir, "Probability_Distribution.png"),
    width = 1000, height = 800, res = 120)

# Generate predictions from the full logistic model
full.test.prob <- predict(
  logistic_model,
  newdata = test_data,
  type = "response"
)

boxplot(
  full.test.prob ~ test_data$AllStar,
  xlab = "Actual All-Star Status",
  ylab = "Predicted Probability",
  main = "Logistic Regression: Predicted Probabilities",
  col = c("lightblue", "lightgreen")
)

abline(h = 0.33, col = "red", lty = 2, lwd = 2)

legend(
  "topleft",
  legend = "Decision Threshold (0.33)",
  col = "red",
  lty = 2,
  bty = "n"
)

dev.off()


cat("\nAll plots saved to:", normalizePath(output_dir), "\n")

# 12.8 Predicted probabilities for model comparison

# Full logistic regression
full.prob <- predict(
  logistic_model,
  newdata = test_data,
  type = "response"
)

# Backward stepwise selection
backward.prob <- predict(
  glm.backward,
  newdata = test_data,
  type = "response"
)

# Ridge logistic regression
ridge.prob <- as.vector(
  predict(
    ridge.cv,
    newx = x.test,
    s = "lambda.min",
    type = "response"
  )
)

# Calculate ROC curves
roc.full <- roc(
  test_data$AllStar, full.prob,
  levels = c("No", "Yes"),
  direction = "<", quiet = TRUE
)

roc.backward <- roc(
  test_data$AllStar, backward.prob,
  levels = c("No", "Yes"),
  direction = "<", quiet = TRUE
)

roc.ridge <- roc(
  test_data$AllStar, ridge.prob,
  levels = c("No", "Yes"),
  direction = "<", quiet = TRUE
)

# Export figure
png(file.path(output_dir, "ROC_Comparison.png"),
    width = 1000, height = 800, res = 120)

plot(roc.full, col = "blue", lwd = 2,
     legacy.axes = TRUE,
     main = "ROC Curve: Model Comparison")

plot(roc.backward, col = "black",
     lwd = 2, add = TRUE)

plot(roc.ridge, col = "red",
     lwd = 2, add = TRUE)

legend(
  "bottomright",
  legend = c(
    paste0("Full Logistic: ", round(auc(roc.full), 3)),
    paste0("Backward: ", round(auc(roc.backward), 3)),
    paste0("Ridge: ", round(auc(roc.ridge), 3))
  ),
  col = c("blue", "black", "red"),
  lwd = 2,
  bty = "n",
  title = "ROC-AUC"
)

dev.off()

# 12.9 Precision-Recall Curve Comparison

# Calculate PR curves
pr.full <- pr.curve(
  scores.class0 = full.prob[test_data$AllStar == "Yes"],
  scores.class1 = full.prob[test_data$AllStar == "No"],
  curve = TRUE
)

pr.backward <- pr.curve(
  scores.class0 = backward.prob[test_data$AllStar == "Yes"],
  scores.class1 = backward.prob[test_data$AllStar == "No"],
  curve = TRUE
)

pr.ridge <- pr.curve(
  scores.class0 = ridge.prob[test_data$AllStar == "Yes"],
  scores.class1 = ridge.prob[test_data$AllStar == "No"],
  curve = TRUE
)

# Export figure
png(file.path(output_dir, "PR_Comparison.png"),
    width = 1000, height = 800, res = 120)

plot(
  pr.full$curve[, 1],
  pr.full$curve[, 2],
  type = "l",
  col = "blue",
  lwd = 2,
  xlab = "Recall (Sensitivity)",
  ylab = "Precision",
  xlim = c(0, 1),
  ylim = c(0, 1),
  main = "Precision-Recall Curve: Model Comparison"
)

lines(pr.backward$curve[, 1],
      pr.backward$curve[, 2],
      col = "black", lwd = 2)

lines(pr.ridge$curve[, 1],
      pr.ridge$curve[, 2],
      col = "red", lwd = 2)

legend(
  "topright",
  legend = c(
    paste0("Full Logistic: ", round(pr.full$auc.integral, 3)),
    paste0("Backward: ", round(pr.backward$auc.integral, 3)),
    paste0("Ridge: ", round(pr.ridge$auc.integral, 3))
  ),
  col = c("blue", "black", "red"),
  lwd = 2,
  bty = "n",
  title = "PR-AUC"
)

dev.off()

# 12.10 Overfitting Analysis Plot

png(file.path(output_dir, "Overfitting_Analysis.png"),
    width = 1200, height = 800, res = 120)

loss.matrix <- rbind(train.loss, cv.loss, test.loss)

barplot(
  loss.matrix,
  beside = TRUE,
  names.arg = c("Full Logistic", "Backward", "Ridge"),
  col = c("steelblue", "black", "indianred"),
  ylim = c(0, 0.25),
  ylab = "Log-Loss",
  main = "Training, Validation, and Testing Log-Loss",
  legend.text = c("Training", "Validation", "Testing"),
  args.legend = list(x = "topright", bty = "n")
)

dev.off()

# 12.11 Logistic Curve with Data Points and 0.33 Decision Line

png(file.path(output_dir, "Logistic_Curve_FullModel.png"),
    width = 1200, height = 800, res = 120)

# Linear predictor (model score) for test data
eta <- predict(logistic_model, newdata = test_data, type = "link")

# Predicted probabilities
p_hat <- predict(logistic_model, newdata = test_data, type = "response")

# Actual outcomes as 0/1
y_num <- ifelse(test_data$AllStar == "Yes", 1, 0)

# Order values so the curve is drawn smoothly
ord <- order(eta)
eta_ord <- eta[ord]
p_ord <- p_hat[ord]

# Jitter the 0/1 outcomes slightly so points are visible
y_jitter <- jitter(y_num, amount = 0.03)

plot(
  eta, y_jitter,
  pch = 16,
  col = rgb(0, 0, 0, 0.35),
  xlab = "Linear Predictor (Model Score)",
  ylab = "All-Star Outcome / Predicted Probability",
  main = "Logistic Regression Curve with Outcomes",
  ylim = c(-0.05, 1.05)
)

# Logistic curve
lines(eta_ord, p_ord, col = "blue", lwd = 3)

# Decision threshold at p = 0.33
abline(h = 0.33, col = "red", lty = 2, lwd = 2)

# Corresponding cutoff on the linear predictor scale
abline(v = qlogis(0.33), col = "black", lty = 2, lwd = 2)

legend(
  "topleft",
  legend = c("Observed outcomes", "Logistic curve",
             "Decision threshold = 0.33",
             "Equivalent score cutoff"),
  col = c(rgb(0,0,0,0.35), "blue", "red", "black"),
  pch = c(16, NA, NA, NA),
  lty = c(NA, 1, 2, 2),
  lwd = c(NA, 3, 2, 2),
  bty = "n"
)

dev.off()