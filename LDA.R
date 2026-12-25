## https://rpubs.com/Nolan/298913

##鳶尾花資料集包括150 朵花的萼片和花瓣的長度和寬度測量值（以厘米為單位），這些花可分為三種不同的物種之一：山鳶尾、雜色鳶尾和維吉尼亞鳶尾。
## Applying LDA

library(tidyverse)
library(MASS)
library(klaR)
set.seed(101)
sample_n(iris, 10)

##即將資料分成兩個子集：訓練集和測試集。 我們將使用訓練集來建立預測模型，然後使用測試集來評估模型的準確性。

training_sample <- sample(c(TRUE, FALSE), nrow(iris), replace = T, prob = c(0.6,0.4))
train <- iris[training_sample, ]
test <- iris[!training_sample, ]

lda.iris <- lda(Species ~ ., train)
lda.iris #show results

##群體的先驗機率顯示 πi ，從第 i 類中隨機選擇一個觀測值的機率
##來自總訓練集。 由於原始資料集中每個物種有 50 個觀測值（總共 150 個觀測值），我們知道每個類別的先驗機率應接近 33.3%。
##組別均值顯示 μi ，每個類別 i 的每個自變數的平均值
##線性判別式的係數是每個判別式的係數。 例如，第一個線性判別式 (LD1) 是線性組合：

## (0.51*萼片長度)+(1.96*萼片寬度)+(−2.12*花瓣長度)+(−2.98*花瓣寬度)
## （以上是參考文章的數字；本程式實際跑出的 LD1 係數約為 1.24、0.81、−2.38、−2.67）

## 跡的比例描述了由連續判別函數解釋的類間變異數的比例。 如，LD1 解釋了 99% 的方差。

plot(lda.iris, col = as.integer(train$Species))

##有三個不同的群組，並且 virginica 和 versicolor 之間有一些重疊。 再次繪圖，但添加代碼 dimen = 1 將僅在一維 (LD1) 上繪圖。 
##將其視為資料到 LD1 的投影以及該資料的直方圖。
##這些圖表說明了組別之間的分離以及預測類別時可能發生混淆的重疊區域。

plot(lda.iris, dimen = 1, type = "b")

partimat(Species ~ Sepal.Length + Sepal.Width + Petal.Length + Petal.Width, data=train, method="lda")
##使用 klaR 套件中的 parimat 函數提供了另一種繪製線性判別函數的方法。 parimat 為兩個變數的每個組合輸出一組圖。 
##將每個圖視為相同資料的不同視圖。 彩色區域描繪了每個分類區域。 
##落在某個區域內的任何觀察都被預測為來自特定類別。 每個圖還包括該資料視圖的明顯錯誤率。

##LDA Predictions
##接下來評估模型的預測準確度。 
##首先，將使用預測指令針對用於驗證模型是否正確擬合資料的訓練集運行模型。 
##表輸出是一個混淆矩陣，其中實際物種作為行標籤，預測物種作為列標籤。
lda.train <- predict(lda.iris)
train$lda <- lda.train$class
table(train$lda,train$Species)

##正確預測的觀測值總數是對角線的總和。 因此，該模型幾乎可以正確擬合每個觀察值的訓練資料。 
##驗證訓練集並不能證明準確性，但與訓練資料的擬合不佳可能表明該模型不是一個好的模型。

##針對該模型執行測試集以確定其準確性。

lda.test <- predict(lda.iris,test)
test$lda <- lda.test$class
table(test$lda,test$Species)
#總體而言，該模型在測試集上表現良好，準確率為 98.5%。
#（98.5% 是參考文章的結果；本程式這次切分的測試集 66 筆全部答對）



##  Applying QDA

qda.iris <- qda(Species ~ Sepal.Length + Sepal.Width + Petal.Length + Petal.Width, train)
qda.iris #show results

partimat(Species ~ Sepal.Length + Sepal.Width + Petal.Length + Petal.Width, data=train, method="qda")

qda.train <- predict(qda.iris)
train$qda <- qda.train$class
table(train$qda,train$Species)

qda.test <- predict(qda.iris,test)
test$qda <- qda.test$class
table(test$qda,test$Species)
























