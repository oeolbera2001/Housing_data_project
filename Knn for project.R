housing = read.csv("C:/Users/valer/Desktop/housing_nonulls.csv")
head(housing)

x = housing[, -ncol(housing)]
y = housing[, ncol(housing)]

x = x[, sapply(x, is.numeric)]

l2_norm = function(X) X / sqrt(sum(X^2))

X_norm = as.data.frame(t(apply(x, 1, l2_norm)))

head(X_norm)

correlation_matrix <- cor(X_norm, use = "complete.obs")

library(corrplot)

# Create a correlation matrix heatmap
corrplot(correlation_matrix, method = "color", 
         col = colorRampPalette(c("blue", "white", "red"))(200), # color palette from blue to red
         type = "upper",  # Show only the upper triangle of the matrix
         order = "hclust", # Hierarchical clustering order
         tl.cex = 0.8,     # Adjust the text label size
         tl.col = "black") # Color of the text labels

n <- nrow(X_norm)
RNGkind(sample.kind = "Rounding")
set.seed(1)
train <- sample(1:n, 20000)


X.train <- X_norm[train,]
X.test <- X_norm[-train,]
y.train <- y[train]
y.test <- y[-train]

library(caret)


set.seed(1)
knn.pred <- knn(train = X.train,
                test = X.test,
                cl = y.train,
                k=9)

mean(knn.pred != y.test)
table(knn.pred, y.test)
