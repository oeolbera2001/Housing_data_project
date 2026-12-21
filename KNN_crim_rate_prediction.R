housing = read.csv("C:\\Users\\oscar\\OneDrive\\Desktop\\Fall 2024\\Math 4323\\4323 Final Project\\housing_nonulls.csv")

# Create a new dataset with selected columns
housing_crim <- housing[, c("lot_area_value", "tax_assessed_value", "is_newHome", "neighborhood")]
library(dplyr)

# Create a new dataset using dplyr
housing_crim <- housing %>% select(lot_area_value, tax_assessed_value, is_newHome, neighborhood)
# Create a new dataset using subset
housing_crim <- subset(housing, select = c(lot_area_value, tax_assessed_value, is_newHome, neighborhood))
head(housing_crim)

housing_crim$neighborhood <- as.factor(housing_crim$neighborhood)
housing_crim$neighborhood <- as.numeric(housing_crim$neighborhood)

x = housing_crim[, c("lot_area_value", "tax_assessed_value", "is_newHome", "neighborhood")]  
y = housing$crim_rate  

x_scaled = scale(x)

set.seed(2024)
n <- nrow(x_scaled)
train <- sample(1:n, 0.8*n)

x.train <- x_scaled[train,]
x.test <- x_scaled[-train,]
y.train <- y[train]
y.test <- y[-train]

library(class)

error <- numeric(10)

for (k in 1:10) {
  knn.pred <- knn(train = x.train,
                  test = x.test,
                  cl = y.train,
                  k = k)
  error[k] <- mean(knn.pred != y.test)
  print(paste("k =",k,"error:",error[k]))
}
head(knn.pred)

mean(knn.pred != y.test)
table(knn.pred,y.test)

plot(1:10, error, type = "b", pch = 19, col = "blue", xlab = "k (Number of Neighbors)", ylab = "Error")





