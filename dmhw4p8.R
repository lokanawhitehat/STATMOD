
library(ISLR)
data(Carseats)
set.seed(123)
train <- sample(1:nrow(Carseats), nrow(Carseats)/2)
test <- (-train)
