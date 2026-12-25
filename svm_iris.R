#https://guomin-h-a.github.io/2020/03/24/R-support-vector-machine/

#install.packages("e1071")  # 第一次使用才需要執行
library(e1071)

data( "iris" ) 
summary(iris) 

#根據任意確定公式建立模型
model = svm(Species~., data = iris)

#根据所给的数据集建立模型
x = iris[, -5]
y = iris[, 5]
model = svm(x, y, kernel = 'radial', gamma = if (is.vector(x)) 1 else 1 / ncol(x))
summary(model)

#svm.default(x = x, y = y, kernel = "radial", gamma = if (is.vector(x)) 1 else 1/ncol(x))

x = iris[, 1:4]
pred = predict(model, x)
pred[sample(1:150, 8)]
table(pred, y)

attach(iris)
x = subset(iris, select = -Species)
y = Species
#确定将要使用的分类方式
type = c('C-classification', 'nu-classification', 'one-classification')
#确定将要使用的核函数
kernel = c('linear', 'polynomial', 'radial', 'sigmoid')
#初始化预测结果矩阵
pred = array(0, dim = c(150, 3, 4))
#初始化模型精准度矩阵
accuracy = matrix(0, 3, 4)
#为方便模型精度计算，将结果变量数量化为1,2,3
yy = as.integer(y)
for (i in 1:3) {
       for (j in 1:4) {
             pred[, i, j] = predict(svm(x, y, type = type[i], kernel = kernel[j]), x)
             #因为三种分类方式的模型预测精度计算方式不同，所以分别计算
               if (i > 2) accuracy[i, j] = sum(pred[, i, j] != 1)
               else accuracy[i, j] = sum(pred[, i, j] != yy)
           }
   }
#确定模型精度变量的行名和列名
dimnames(accuracy) = list(type, kernel)
accuracy

table(pred[, 1, 3], y)
y

plot(cmdscale(dist(iris[, -5])), 
             col = c('red', 'blue', 'green')[as.integer(iris[, 5])],
             pch = c('o', '+')[1:150 %in% model$index + 1])
legend(1.8, -0.6, c('setosa', 'versicolor', 'virginica'), 
                 col = c('red', 'blue', 'green'), lty = 1, cex = 0.5)

#模型中任意两个特征向量的分布情况
#plot(model, iris, Petal.Width ~ Petal.Length, fill = FALSE, 
#             symbolPalette = c('red', 'blue', 'green'), svSymbol = '+')
#legend(1, 2.5, c('setosa', 'versicolor', 'virginica'), 
#                 col = c('red', 'blue', 'green'), lty = 1, cex = 0.5)


#針對上面得到的存在於類交叉的情況，可以通過改變模型各種的比重新來對模型進行調整整。
#由於類setosa其他兩類個別的相差比較大，所以可以考慮降低類別setosa在模型中的比重，
#而提高另外兩類的比重，即適當犧牲類別setosa的精度來提高其他兩類的精度。
#通過svm()函數中的class.weights參數據進行調整，該參數據所需要的數據必須為向量，並且具有列名。
#各类别比重相等
wts = c(1, 1, 1)
names(wts) = c('setosa', 'versicolor', 'virginica')
model = svm(x, y, class.weights = wts)

#versicolor类别和virginjca类别的比重扩大100倍
wts1 = c(1, 100, 100)
names(wts1) = c('setosa', 'versicolor', 'virginica')
model1 = svm(x, y, class.weights = wts1)
pred1 = predict(model1, x)
table(pred1, y)
y


#versicolor类别和virginjca类别的比重扩大500倍
wts2 = c(1, 500, 500)
names(wts2) = c('setosa', 'versicolor', 'virginica')
model2 = svm(x, y, class.weights = wts2)
pred2 = predict(model2, x)
table(pred2, y)
y
#可以看到，通過調整權重後，支持向量機能力足夠將所有類型全部預測正確。所以在現實結構模型的過程中，
#在必要的時候可以通過改變各類型不同類型間的權重比例來提高模型的預測精度。

