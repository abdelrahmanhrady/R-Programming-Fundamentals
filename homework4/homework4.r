library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)

# Question 1. Decision tree

# (a) Iris data

flowers <- datasets::iris
print(head(flowers))
print(dim(flowers))
print(table(flowers$Species))

# (b) Training and test sets

# Keep 80% of each species for training.
set.seed(1400)
train_rows <- createDataPartition(
  flowers$Species, p = 0.80, list = FALSE
)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]

print(data.frame(training_rows = nrow(train_data),
                 test_rows = nrow(test_data)))
print(table(train_data$Species))
print(table(test_data$Species))

# (c) Fit the tree

control <- trainControl(method = "none")

set.seed(1401)
tree_fit <- train(
  Species ~ ., data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)
print(tree_fit)
rpart.plot(tree_fit$finalModel, extra = 0)

# (d) Test predictions

tree_pred <- predict(tree_fit, newdata = test_data)
tree_results <- data.frame(
  observed = test_data$Species,
  predicted = tree_pred
)
print(head(tree_results))
print(length(tree_pred))

# (e) Confusion matrix

tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)
print(tree_cm$table)

# (f) First split

# The first split is on petal length at 2.35 cm.
# The end box for flowers below that cutoff predicts setosa.

# Question 2. Random forest

# (a) Fit the three forests

# Reset the seed so each fit starts the same way.
set.seed(1402)
forest_25 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 25, importance = TRUE
)

set.seed(1402)
forest_100 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 100, importance = TRUE
)

set.seed(1402)
forest_500 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 500, importance = TRUE
)
print(forest_500)

# (b) Compare final OOB errors

# Take the OOB error from the last tree in each fit.
forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(
    forest_25$finalModel$err.rate[25, "OOB"],
    forest_100$finalModel$err.rate[100, "OOB"],
    forest_500$finalModel$err.rate[500, "OOB"]
  )
)

print(ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() + geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees", y = "OOB error (proportion)",
       title = "Three random forests: same data and mtry") +
  theme_bw())

# (c) What the comparison shows

# All three forests tie for the lowest OOB error at 5%.
# The error stays the same as the number of trees increases.

# (d) OOB error as trees are added

oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)

print(ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees used so far",
       y = "OOB error (proportion)",
       title = "OOB error as the 500-tree forest grows") +
  theme_bw())

# The error moves around more in the first 100 trees.
# From about 100 to 500 trees, it stays close to 5%.

# (e) Variable importance

forest_importance <- varImp(forest_500)
print(plot(forest_importance))

# Petal width and petal length have the largest scores.
# Petal width has the highest score overall.

# (f) Test predictions and confusion matrix

forest_pred <- predict(forest_500, newdata = test_data)
print(length(forest_pred))
forest_cm <- confusionMatrix(
  data = forest_pred, reference = test_data$Species
)
print(forest_cm$table)
