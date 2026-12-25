## 存檔用程式
## 請先在同一個 R 視窗依序跑完 LDA.R 和 svm_iris.R，再執行這一支
dir.create("results/iris", recursive = TRUE, showWarnings = FALSE)

# 圖 6：LDA
png("results/iris/iris_LDA.png", width = 1100, height = 850, res = 140)
plot(lda.iris, col = as.integer(train$Species))
dev.off()

# 圖 7：SVM
png("results/iris/iris_SVM.png", width = 1100, height = 850, res = 140)
plot(cmdscale(dist(iris[, -5])),
     col = c('red', 'blue', 'green')[as.integer(iris[, 5])],
     pch = c('o', '+')[1:150 %in% model$index + 1])
legend(1.8, -0.6, c('setosa', 'versicolor', 'virginica'),
       col = c('red', 'blue', 'green'), lty = 1, cex = 0.5)
dev.off()
