install.packages(c("caret", "rpart", "rpart.plot", "randomForest"))
library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)

#QUESTION 1

#PART A
flowers <- datasets::iris
head(flowers)
dim(flowers)
table(flowers$Species)
#150 rows and 5 columns, 50 of each species

#PART B
set.seed(1400)
train_rows <- createDataPartition(
  flowers$Species, p = 0.80, list = FALSE
)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]

data.frame(training_rows = nrow(train_data),
           test_rows = nrow(test_data))
table(train_data$Species)
table(test_data$Species)
#120 training rows (40 per species) and 30 test rows (10 per species)

#PART C
control <- trainControl(method = "none")
set.seed(1401)
tree_fit <- train(
  Species ~ ., data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)
tree_fit
rpart.plot(tree_fit$finalModel, extra = 0)

#PART D
tree_pred <- predict(tree_fit, newdata = test_data)
tree_results <- data.frame(
  observed = test_data$Species,
  predicted = tree_pred
)
head(tree_results)
length(tree_pred)
#30 predictions

#PART E
tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)
tree_cm$table
#28 of 30 correct, 2 virginica flowers were predicted as versicolor

#PART F
#The first split is on Petal.Length with a cutoff of 2.4 (Petal.Length < 2.4 goes left).
#The left terminal node predicts setosa, so any flower with a petal length under 2.4 cm is called setosa.

#QUESTION 2

#PART A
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
forest_500

#PART B
forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(
    forest_25$finalModel$err.rate[25, "OOB"],
    forest_100$finalModel$err.rate[100, "OOB"],
    forest_500$finalModel$err.rate[500, "OOB"]
  )
)
forest_comparison

ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() + geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees", y = "OOB error (proportion)",
       title = "Three random forests: same data and mtry") +
  theme_bw()

#PART C
#All three forests tie for the lowest OOB error at 0.05, so 25, 100 and 500 trees all have 5% wrong.
#The error does not go down as trees are added, the line is flat so adding more trees made no change here.

#PART D
oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)

ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees used so far",
       y = "OOB error (proportion)",
       title = "OOB error as the 500-tree forest grows") +
  theme_bw()

#In the first 100 trees the error jumps around between about 0.045 and 0.065, but after that it settles.
#From around 100 to 500 trees the error stays flat at 0.05.

#PART E
forest_importance <- varImp(forest_500)
plot(forest_importance)
#Petal.Width has the largest score (100 for virginica), with Petal.Length close behind. The sepal measurements are much lower.

#PART F
forest_pred <- predict(forest_500, newdata = test_data)
length(forest_pred)

forest_cm <- confusionMatrix(
  data = forest_pred, reference = test_data$Species
)
forest_cm$table
#30 predictions, 28 correct. Same as the tree, 2 virginica were predicted as versicolor.