# Association Rule Mining
transactions <- data.frame(
  TID = 1:6,
  Items = c(
    "Milk, Bread, Butter",
    "Bread, Butter",
    "Milk, Bread",
    "Milk, Diaper, Beer, Eggs",
    "Bread, Butter, Beer",
    "Milk, Bread, Butter"
  )
)

print("Transaction Dataset:")
print(transactions)

item_list <- unlist(strsplit(transactions$Items, ", "))
item_freq <- sort(table(item_list), decreasing = TRUE)

cat("\nItem Frequency:\n")
print(item_freq)

milk_bread <- sum(grepl("Milk", transactions$Items) & grepl("Bread", transactions$Items))
support <- milk_bread / nrow(transactions)
cat("\nSupport for {Milk, Bread}:", support, "\n")

barplot(item_freq, main = "Item Frequency Chart",
        ylab = "Count", col = "lightgreen")



# K-Means Clustering
data(iris)
head(iris)

iris_data <- iris[, -5]

set.seed(101)
kmeans_result <- kmeans(iris_data, centers = 3)
print(kmeans_result)

iris$Cluster <- as.factor(kmeans_result$cluster)
plot(iris_data$Sepal.Length, iris_data$Sepal.Width,
     col = iris$Cluster, pch = 19,
     main = "K-Means Clustering on Iris Dataset",
     xlab = "Sepal Length", ylab = "Sepal Width")
legend("topright", legend = levels(iris$Cluster), col = 1:3, pch = 19)
