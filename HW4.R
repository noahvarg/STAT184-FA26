install.packages(c("caret", "rpart", "rpart.plot", "randomForest"))
library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)
library(ggplot2)

# Question 1(a)

flowers <- datasets::iris

head(flowers)
dim(flowers)
table(flowers$Species)


# Question 1(b)

set.seed(1400)

train_rows <- createDataPartition(
  flowers$Species, p = 0.80, list = FALSE
)

train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]

data.frame(
  training_rows = nrow(train_data),
  test_rows = nrow(test_data)
)

table(train_data$Species)
table(test_data$Species)


# Question 1(c)

control <- trainControl(method = "none")

set.seed(1401)

tree_fit <- train(
  Species ~ .,
  data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)

tree_fit

rpart.plot(tree_fit$finalModel, extra = 0)


# Question 1(d)

tree_pred <- predict(tree_fit, newdata = test_data)

tree_results <- data.frame(
  observed = test_data$Species,
  predicted = tree_pred
)

head(tree_results)
length(tree_pred)


# Question 1(e)

tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)

tree_cm$table


# Question 1(f)

tree_fit$finalModel

# The first split uses Petal.Length with a cutoff of 2.4 cm.
# Flowers with a petal length below 2.4 cm are classified
# as setosa, which is one of the terminal nodes.

# Use the tree diagram to answer the written question.


# Question 2(a)

set.seed(1402)

forest_25 <- train(
  Species ~ .,
  data = train_data,
  method = "rf",
  trControl = control,
  tuneGrid = data.frame(mtry = 2),
  ntree = 25,
  importance = TRUE
)

set.seed(1402)

forest_100 <- train(
  Species ~ .,
  data = train_data,
  method = "rf",
  trControl = control,
  tuneGrid = data.frame(mtry = 2),
  ntree = 100,
  importance = TRUE
)

set.seed(1402)

forest_500 <- train(
  Species ~ .,
  data = train_data,
  method = "rf",
  trControl = control,
  tuneGrid = data.frame(mtry = 2),
  ntree = 500,
  importance = TRUE
)

forest_500


# Question 2(b)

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
  geom_line() +
  geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    x = "Number of trees",
    y = "OOB error (proportion)",
    title = "Three random forests: same data and mtry"
  ) +
  theme_bw()


# Question 2(c)

forest_comparison[
  forest_comparison$oob_error ==
    min(forest_comparison$oob_error),
]

# All three forests (25, 100 and 500 trees) tie for the
# lowest OOB error of 0.05, or 5%.
# The error remains unchanged as the number of trees increases.


# Question 2(d)

oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)

ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    x = "Number of trees used so far",
    y = "OOB error (proportion)",
    title = "OOB error as the 500-tree forest grows"
  ) +
  theme_bw()


# The OOB error fluctuates between approximately 0.045 and
# 0.065 during the first 100 trees. From approximately
# 80 to 500 trees, the error stabilizes at 0.05.


# Question 2(e)

forest_importance <- varImp(forest_500)

forest_importance
plot(forest_importance)

# Petal.Width and Petal.Length have the largest importance
# scores across the three species. Petal.Length ranks highestfor setosa, 
# while Petal.Width ranks highest for versicolor and virginica.


# Question 2(f)

forest_pred <- predict(
  forest_500,
  newdata = test_data
)

length(forest_pred)

forest_cm <- confusionMatrix(
  data = forest_pred,
  reference = test_data$Species
)

forest_cm$table

