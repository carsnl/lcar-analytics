# Load individual data
rm(list = ls())
set.seed(32238436)
WD = read.csv("WinnData.csv")
WD = WD[sample(nrow(WD), 5000, replace = FALSE),]
WD = WD[,c(sort(sample(1:30,20, replace = FALSE)), 31)]

# === Q1 ===
# Proportion of "Oats" to "Others"
n.oats <- nrow(WD[WD$Class == 1, ]) # "Oats"
n.others <- nrow(WD[WD$Class == 0, ]) # Others
print(n.oats/n.others) 

# Deciding which attributes to consider omitting
# Split data by Class
WD.oats <- WD[WD$Class == 1,]
WD.others <- WD[WD$Class == 0,]
WD.preds.oats <- WD.oats[, -21] # Attributes/predictors only
WD.preds.others <- WD.others[, -21] # Attributes/predictors only

# Mean and std. dev. for oats
preds.oats.summary <- data.frame(
  Mean.Oats = sapply(WD.preds.oats, mean),
  Std.Dev.Oats = sapply(WD.preds.oats, sd)
)
# Mean and std. dev. for others
preds.others.summary <- data.frame(
  Mean.Others = sapply(WD.preds.others, mean),
  Std.Dev.Others = sapply(WD.preds.others, sd)
)
# Both (to compare between the 2 classes - refer report)
preds_summary <- cbind(preds.oats.summary, preds.others.summary)

# === Q3 ===
train.row = sample(1:nrow(WD), 0.7*nrow(WD)) # 70% training data
WD.train = WD[train.row,] # Training data
WD.test = WD[-train.row,] # Testing data

# === Q4 ===
# PRE-PROCESSING
#sum(is.na(WD)) # No NA
WD.train$Class <- as.factor(WD.train$Class) # Class as factors
WD.test$Class <- as.factor(WD.test$Class) # Class as factors

# Install and load packages
#install.packages("tree")
library(tree)
#install.packages("e1071")
library(e1071)
#install.packages("adabag")
library(adabag)
#install.packages("rpart")
library(rpart)
#install.packages("randomForest")
library(randomForest)

# Decision tree
WD.tree <- tree(Class ~ ., data = WD.train)
# Naïve Bayes
WD.bayes <- naiveBayes(Class ~ ., data = WD.train)
# Bagging
WD.bag <- bagging(Class ~ ., data = WD.train)
# Boosting
WD.boost <- boosting(Class ~ ., data = WD.train)
# Random Forest
WD.rf <- randomForest(Class ~ ., data = WD.train, na.action = na.exclude)

# === Q5 ===
#install.packages("ROCR")
library(ROCR)

# Precision, recall, accuracy and F1
# Confusion matrix:
# + --- + --- +
# | TN  | FN  |
# + --- + --- +
# | FP  | TP  |
# + --- + --- +

# Calculate precision
calc_precision <- function(matrix) {
  TP <- matrix[2,2]
  FP <- matrix[2,1]
  return(TP / (TP + FP))
}

# Calculate recall
calc_recall <- function(matrix) {
  TP <- matrix[2,2]
  FN <- matrix[1,2]
  return(TP / (TP + FN))
}

# Calculate accuracy
calc_acc <- function(matrix) {
  TP <- matrix[2,2]
  FP <- matrix[2,1]
  TN <- matrix[1,1]
  FN <- matrix[1,2]
  return((TP + TN) / (TP + TN + FP + FN))
}

# Calculate F1-score
calc_f1 <- function(precision, recall) {
  return(2 * precision * recall / (precision + recall))
}

# Confusion matrices for each model
# Decision tree
WD.predtree <- predict(WD.tree, WD.test, type = "class") # Predicted classes
tree.table <- table(Predicted_Class = WD.predtree, Actual_Class = WD.test$Class)
cat("\nDecision Tree Confusion\n")
tree.table

tree.precision <- calc_precision(tree.table) # Calculate precision
tree.recall <- calc_recall(tree.table) # Calculate recall
tree.acc <- calc_acc(tree.table) # Calculate accuracy
tree.f1 <- calc_f1(tree.precision, tree.recall) # Calculate f1-score

# Naïve Bayes
WD.predbayes <- predict(WD.bayes, WD.test)
bayes.table <- table(Predicted_Class = WD.predbayes, Actual_Class = WD.test$Class)
cat("\nNaive Bayes Confusion\n")
bayes.table

bayes.precision <- calc_precision(bayes.table)
bayes.recall <- calc_recall(bayes.table)
bayes.acc <- calc_acc(bayes.table)
bayes.f1 <- calc_f1(bayes.precision, bayes.recall)

# Bagging
WD.predbag <- predict.bagging(WD.bag, WD.test)
cat("\nBagging Confusion\n")
WD.predbag$confusion

bag.precision <- calc_precision(WD.predbag$confusion)
bag.recall <- calc_recall(WD.predbag$confusion)
bag.acc <- calc_acc(WD.predbag$confusion)
bag.f1 <- calc_f1(bag.precision, bag.recall)

# Boosting
WD.predboost <- predict.boosting(WD.boost, newdata=WD.test)
cat("\nBoosting Confusion\n")
WD.predboost$confusion

boost.precision <- calc_precision(WD.predboost$confusion)
boost.recall <- calc_recall(WD.predboost$confusion)
boost.acc <- calc_acc(WD.predboost$confusion)
boost.f1 <- calc_f1(boost.precision, boost.recall)

# Random forest
WD.predrf <- predict(WD.rf, WD.test)
rf.table <- table(Predicted_Class = WD.predrf, Actual_Class = WD.test$Class)
cat("\nRandom Forest Confusion\n")
rf.table

rf.precision <- calc_precision(rf.table)
rf.recall <- calc_recall(rf.table)
rf.acc <- calc_acc(rf.table)
rf.f1 <- calc_f1(rf.precision, rf.recall)

# === Q6 ===
# Decision tree
WD.predict.tree = predict(WD.tree, WD.test, type = "vector") # Probabilities of classifying each class
WD.prediction.tree <- prediction(WD.predict.tree[,2], WD.test$Class) # Prediction object
WD.perf.tree <- performance(WD.prediction.tree,"tpr","fpr") # ROC
plot(WD.perf.tree, col = "blue", main = "ROC Curve for Each Model") # Plot ROC
abline(0,1) # Diagonal line - random guessing

auc.tree <- performance(WD.prediction.tree, "auc")
print(as.numeric(auc.tree@y.values)) # Area under ROC curve

# Naïve Bayes
WD.predict.bayes = predict(WD.bayes, WD.test, type = 'raw')
WD.prediction.bayes <- prediction(WD.predict.bayes[,2], WD.test$Class)
WD.perf.bayes <- performance(WD.prediction.bayes,"tpr","fpr")
plot(WD.perf.bayes, add=TRUE, col = "magenta")

auc.bayes <- performance(WD.prediction.bayes, "auc")
print(as.numeric(auc.bayes@y.values)) # Area under ROC curve

# Bagging
WD.prediction.bag <- prediction(WD.predbag$prob[,2], WD.test$Class)
WD.perf.bag <- performance(WD.prediction.bag,"tpr","fpr")
plot(WD.perf.bag, add=TRUE, col = "red")

auc.bag <- performance(WD.prediction.bag, "auc")
print(as.numeric(auc.bag@y.values)) # Area under ROC curve

# Boosting
WD.prediction.boost <- prediction(WD.predboost$prob[,2], WD.test$Class)
WD.perf.boost <- performance(WD.prediction.boost,"tpr","fpr")
plot(WD.perf.boost, add=TRUE, col = "green")

auc.boost <- performance(WD.prediction.boost, "auc")
print(as.numeric(auc.boost@y.values)) # Area under ROC curve

# Random Forest
WD.predict.rf <- predict(WD.rf, WD.test, type="prob")
WD.prediction.rf <- prediction( WD.predict.rf[,2], WD.test$Class)
WD.perf.rf <- performance(WD.prediction.rf,"tpr","fpr")
plot(WD.perf.rf, add=TRUE, col = "orange")

auc.rf <- performance(WD.prediction.rf, "auc")
print(as.numeric(auc.rf@y.values)) # Area under ROC curve

legend(
  "bottomright", 
   legend = c("Decision Tree", "Naïve Bayes", "Bagging", "Boosting", "Random Forest"), 
   col = c("blue", "magenta", "red", "green", "orange"), 
   lwd = 3,
   cex = 0.5
)

# === Q7 ===
# Combine all metrics, for all models from Q5, Q6 into one dataframe
all.perf <- data.frame(
  Classifier = c("Decision tree", "Naive Bayes", "Bagging", "Boosting", "Random forest"),
  Precision = c(tree.precision, bayes.precision, bag.precision, boost.precision, rf.precision),
  Recall = c(tree.recall, bayes.recall, bag.recall, boost.recall, rf.recall),
  Accuracy = c(tree.acc, bayes.acc, bag.acc, boost.acc, rf.acc),
  F1 = c(tree.f1, bayes.f1, bag.f1, boost.f1, rf.f1),
  AUC = c(
    as.numeric(auc.tree@y.values),
    as.numeric(auc.bayes@y.values),
    as.numeric(auc.bag@y.values),
    as.numeric(auc.boost@y.values),
    as.numeric(auc.rf@y.values)
  )
)

all.perf

# === Q8 ===
# Attribute importance
# Decision tree
cat("\nDecision Tree Attribute Importance\n")
summary(WD.tree)
# Bagging
cat("\nBaging Attribute Importance\n")
sort(WD.bag$importance, decreasing = TRUE)
# Boosting
cat("\nBoosting Attribute Importance\n")
sort(WD.boost$importance, decreasing = TRUE)
# Random forest
cat("\nRandom Forest Attribute Importance\n")
sort(WD.rf$importance[, "MeanDecreaseGini"], decreasing = TRUE)

# === Q10 ===
# Chosen model: Decision tree

# PRE-PROCESSING - Balance classes for training data
WD.one <- WD[WD$Class == 1,]
WD.zero <- WD[WD$Class == 0,]
WD.one <- WD.one[sample(nrow(WD.one), 2500, replace = TRUE),] # 2500 Class == 1
WD.zero <- WD.zero[sample(nrow(WD.zero), 2500, replace = TRUE),] # 2500 Class == 0
WD.bal <- rbind(WD.one, WD.zero) # Classes balanced

# Select training data only (test data from Q3 will be used)
train.row.bal = sample(1:nrow(WD.bal), 0.7*nrow(WD.bal))
WD.train.bal = WD.bal[train.row.bal,]
WD.train.bal$Class <- as.factor(WD.train.bal$Class) # Class as factor

# Fit tree
WD.tree.s <- tree(Class ~ ., data = WD.train.bal)
summary(WD.tree.s)

# Plot tree
plot(WD.tree.s)
text(WD.tree.s, pretty=0)

# Prune tree
WD.tree.cv = cv.tree(WD.tree.s, FUN = prune.misclass)
WD.tree.cv
pruned.tree = prune.misclass(WD.tree.s, best = 3) # 3 terminal nodes

summary(pruned.tree)
plot(pruned.tree) # Plot pruned tree
text(pruned.tree, pretty = 0)

# Pruned performance
pruned.pred <- predict(pruned.tree, WD.test, type = "class")
pruned.tree.table <- table(Predicted_Class = pruned.pred, Actual_Class = WD.test$Class)
cat("\nPruned Decision Tree Confusion\n")
pruned.tree.table

tree.p.acc <- calc_acc(pruned.tree.table)
tree.p.precision <- calc_precision(pruned.tree.table)
tree.p.recall <- calc_recall(pruned.tree.table)
tree.p.f1 <- calc_f1(tree.p.precision, tree.p.recall)

# AUC
WD.predict.tree.p = predict(WD.tree, WD.test, type = "vector")
WD.prediction.tree.p <- ROCR::prediction(WD.predict.tree.p[,2], WD.test$Class)
WD.perf.tree.p <- performance(WD.prediction.tree.p,"tpr","fpr")
plot(WD.perf.tree.p, add = TRUE, col = "blue")
abline(0,1)

auc.tree.p <- performance(WD.prediction.tree.p, "auc")
print(as.numeric(auc.tree.p@y.values)) # Area under ROC curve

# === Q11 ===
# Balanced training data
WD.train.imp <- WD.train.bal
WD.train.imp$Class <- as.factor(WD.train.imp$Class) # Class as factor

# Fit model
imp <- boosting(
  Class ~ . -A19-A16-A20-A28, # Exclude low importance attributes for bagging
  data = WD.train.imp, 
  mfinal = 150, # Number of trees
  control = rpart.control(
      cp = 0.001 # Only split trees if it decreases entropy by 0.001
    )
  )

# Testing and confusion matrix
predimp <- predict.boosting(imp, newdata=WD.test) # Test data from Q3
cat("\nBoosting Confusion\n")
predimp$confusion
#cat("\nBoosting Attribute Importance\n")
#sort(imp$importance, decreasing = TRUE)

# Calculate performance metrics
imp.precision <- calc_precision(predimp$confusion)
imp.recall <- calc_recall(predimp$confusion)
imp.acc <- calc_acc(predimp$confusion)
imp.f1 <- calc_f1(imp.precision, imp.recall)

# AUC
prediction.imp <- ROCR::prediction(predimp$prob[,2], WD.test$Class)
perf.imp <- performance(prediction.imp,"tpr","fpr")
auc.imp <- performance(prediction.imp, "auc")
print(as.numeric(auc.imp@y.values)) # Area under ROC curve

# Plot ROC to compare with other models
plot(perf.imp, lwd = 2, col = "blueviolet", main = "Comparing Improved Boosting ROC Curve")
plot(WD.perf.tree, lwd = 2, add = TRUE, col = "blue")
plot(WD.perf.bayes, lwd = 2, add=TRUE, col = "magenta")
plot(WD.perf.bag, lwd = 2, add=TRUE, col = "red")
plot(WD.perf.boost, lwd = 2, add=TRUE, col = "green")
plot(WD.perf.rf, lwd = 2, add=TRUE, col = "orange")
abline(0,1)
legend(
  "bottomright", 
  legend = c("Improved boosting", "Decision Tree", "Naïve Bayes", "Bagging", "Boosting", "Random Forest"), 
  col = c("blueviolet", "blue", "magenta", "red", "green", "orange"), 
  lwd = 3,
  cex = 0.5
)

# Combine metrics in table for easier comparison
all.imp.perf <- all.perf
all.imp.perf <- rbind(
  all.imp.perf, 
  data.frame(
    Classifier = "Improved Boosting",
    Precision = imp.precision,
    Recall = imp.recall,
    Accuracy = imp.acc,
    F1 = imp.f1,
    AUC = as.numeric(auc.imp@y.values)
  )
)

# === Q12 ===
#install.packages("neuralnet")
library(neuralnet)

# Balanced training data
WD.train.nn <- WD.train.bal
WD.train.nn$Class <- as.numeric(as.character(WD.train.nn$Class)) # Class to int

WD.nn = neuralnet(
  Class == 1 ~ .,
  WD.train.nn, 
  hidden = 5,
  stepmax = 1e+06,
  linear.output = FALSE
)

WD.nn.pred = compute(WD.nn, WD.test[,1:20])
prob <- WD.nn.pred$net.result
pred <- ifelse(prob>0.5, 1, 0)
nn.table <- table(Predicted = pred, Actual = WD.test$Class)
nn.table

# NN performance
nn.acc <- calc_acc(nn.table)
nn.precision <- calc_precision(nn.table)
nn.recall <- calc_recall(nn.table)
nn.f1 <- calc_f1(nn.precision, nn.recall)

# AUC
nn.predict = predict(WD.nn, WD.test, type = "vector")
nn.prediction <- ROCR::prediction(nn.predict, WD.test$Class)
nn.perf <- performance(nn.prediction,"tpr","fpr")
plot(nn.perf, lwd = 2, col = "aquamarine3", main = "Comparing Neural Network ROC Curve")
plot(perf.imp, lwd = 2, add=TRUE, col = "blueviolet")
plot(WD.perf.tree, lwd = 2, add = TRUE, col = "blue")
plot(WD.perf.bayes, lwd = 2, add=TRUE, col = "magenta")
plot(WD.perf.bag, lwd = 2, add=TRUE, col = "red")
plot(WD.perf.boost, lwd = 2, add=TRUE, col = "green")
plot(WD.perf.rf, lwd = 2, add=TRUE, col = "orange")
abline(0,1)
legend(
  "bottomright", 
  legend = c("Neural network", "Improved Boosting", "Decision Tree", "Naïve Bayes", "Bagging", "Boosting", "Random Forest"), 
  col = c("aquamarine3","blueviolet", "blue", "magenta", "red", "green", "orange"), 
  lwd = 3,
  cex = 0.4
)

auc.nn <- performance(nn.prediction, "auc")
print(as.numeric(auc.nn@y.values)) # Area under ROC curve

# === Q13 ===
# Bayesian Additive Regression Trees (BART)
WD.train.bart <- WD.train.bal # Balanced training data
WD.train.bart$Class <- as.numeric(as.character(WD.train.bart$Class)) # Class to int
WD.test.bart <- WD.test # Original test data
WD.test.bart$Class <- as.numeric(as.character(WD.test$Class)) # Class to int

# BART library
#install.packages("BART")
library(BART)

# Fit BART model (omit attributes from Q1 and Q8)
bartfit <- pbart(
  WD.train.bart[, !(names(WD.train.bart) %in% c("A20","A16","A19","A12","A13","A14","A15","Class"))], # Attributes
  WD.train.bart$Class, # Target
  x.test = WD.test.bart[,!(names(WD.test.bart) %in% c("A20","A16","A19","A12","A13","A14","A15","Class"))], # Test attributes
  ntree = 200, # Number of trees
  nskip = 100, # Burn in (results from these iterations will be ignored)
  nkeeptrain = 1000, # iterations after burn in
  nkeeptest = 1000 # iterations after burn in
)
bartpred <- ifelse(bartfit$prob.test.mean > 0.5, 1, 0) # >0.5, classify as oats
bart.table <- table(Predicted = bartpred, Actual = WD.test.bart$Class)
bart.table # Confusion

bart.acc <- calc_acc(bart.table)
bart.precision <- calc_precision(bart.table)
bart.recall <- calc_recall(bart.table)
bart.f1 <- calc_f1(bart.precision, bart.recall)

# ROC curve + AUC
WD.predict.bart <- bartfit$prob.test.mean
bart.roc.prediction <- ROCR::prediction(WD.predict.bart, WD.test.bart$Class)
bart.roc.perf <- performance(bart.roc.prediction, "tpr", "fpr")

# Compare ROC with other models
plot(bart.roc.perf, lwd = 2, col = "darkolivegreen3", main = "BART ROC Curve")
plot(nn.perf, lwd = 2, add=TRUE, col = "aquamarine3")
plot(perf.imp, lwd = 2, add=TRUE, col = "blueviolet")
plot(WD.perf.tree, lwd = 2, add = TRUE, col = "blue")
plot(WD.perf.bayes, lwd = 2, add=TRUE, col = "magenta")
plot(WD.perf.bag, lwd = 2, add=TRUE, col = "red")
plot(WD.perf.boost, lwd = 2, add=TRUE, col = "green")
plot(WD.perf.rf, lwd = 2, add=TRUE, col = "orange")
abline(0,1)
legend(
  "bottomright", 
  legend = c("BART", "Neural network", "Improved Boosting", "Decision Tree", "Naïve Bayes", "Bagging", "Boosting", "Random Forest"), 
  col = c("darkolivegreen3", "aquamarine3","blueviolet", "blue", "magenta", "red", "green", "orange"), 
  lwd = 3,
  cex = 0.4
)

auc.bart <- performance(bart.roc.prediction, "auc")
print(as.numeric(auc.bart@y.values)) # Area under ROC curve

