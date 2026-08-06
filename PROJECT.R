install.packages("caTools")
install.packages("caret")

library(caTools)
library(caret)

data <- read.csv("creditcard.csv")
View(data)

barplot(table(data$Class),
        main = "Bar Graph of Fraud vs Normal Transactions",
        xlab = "Class (0 = Normal, 1 = Fraud)",
        ylab = "Count",
        col = c("blue", "red"))

dim(data)        
table(data$Class)

set.seed(123)
split <- sample.split(data$Class, SplitRatio = 0.7)
train <- subset(data, split == TRUE)
test  <- subset(data, split == FALSE)

model <- glm(Class ~ ., data = train, family = binomial)
summary(model)

prob <- predict(model, test, type = "response")
pred <- ifelse(prob > 0.5, 1, 0)

confusionMatrix(as.factor(pred), as.factor(test$Class))


