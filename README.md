# LDA、QDA 與 SVM 分類

用三份資料練習線性區別分析（LDA）、二次區別分析（QDA）與支持向量機（SVM），並比較「訓練準確率」和「沒看過的資料的準確率」差多少。

## 檔案

| 檔案 | 內容 |
|---|---|
| `LDA.R` | 鳶尾花：LDA 與 QDA |
| `svm_iris.R` | 鳶尾花：SVM 的核函數、分類方式與類別權重 |
| `01_insect_LDA_QDA.R` | 昆蟲物種：LDA、QDA、留一交叉驗證（LOOCV） |
| `02_insect_SVM.R` | 昆蟲物種：SVM、巢狀 LOOCV 調參 |
| `03_swiss_LDA_QDA.R` | 瑞士紙幣真偽：LDA、QDA、先驗機率與誤判成本 |
| `04_swiss_SVM.R` | 瑞士紙幣真偽：SVM、五折交叉驗證調參 |
| `insect.csv` | 20 隻昆蟲（a、b 各 10），3 個量測值 |
| `swiss3.csv` | 200 張紙幣（真、假各 100），6 個量測值 |
| `results/` | 程式輸出的圖與表 |

程式來源：01–04 為課程教材【請確認】；`LDA.R` 參考 <https://rpubs.com/Nolan/298913>；`svm_iris.R` 參考 <https://guomin-h-a.github.io/2020/03/24/R-support-vector-machine/>

## 執行方式

```r
install.packages(c("MASS", "e1071", "tidyverse", "klaR"))
```

把工作目錄設在這個資料夾，再用 RStudio 的 Source 執行。01–04 會自動把結果存到 `results/`。

## 案例一：昆蟲物種（20 筆）

| 方法 | 訓練準確率 | LOOCV 準確率 |
|---|---|---|
| LDA | 100% | 90%（18/20） |
| QDA | 100% | 95%（19/20） |
| SVM（巢狀 LOOCV） | 100% | 95%（19/20） |

- 三種方法的訓練準確率都是 100%，但 LOOCV 都有答錯，所以不能只看訓練準確率。
- QDA、SVM 只比 LDA 多對 1 隻。只有 20 筆資料，不足以說哪個方法比較好。
- 第 13 筆（joint1 = 201、joint2 = 144、aedeagus = 47）三種方法都判錯，它的 joint2 是全部資料中最大的。
- 新昆蟲 (194, 124, 49) 三種方法都判為 b，LDA 的事後機率是 94.2%。只把 joint1 改成 190，機率就降到 51.7%，可見它離分界線很近。

### 圖 1　LDA 的分類區域

<img src="results/insect_LDA_QDA/03_insect_LDA_decision_slice.png" alt="昆蟲 LDA 分類區域" width="600">

### 圖 2　QDA 的分類區域

<img src="results/insect_LDA_QDA/04_insect_QDA_decision_slice.png" alt="昆蟲 QDA 分類區域" width="600">

### 圖 3　SVM 的分類區域

<img src="results/insect_SVM/03_insect_SVM_decision_slice.png" alt="昆蟲 SVM 分類區域" width="600">

LDA 的分界是直線，QDA 和 RBF 核的 SVM 是曲線。圖是固定 aedeagus = 49 的切面，模型實際用了三個變數，所以有些點看起來在錯的那一邊，實際上不一定判錯。

## 案例二：瑞士紙幣真偽（140 張訓練、60 張測試）

| 方法 | 五折交叉驗證 | 測試準確率 | 漏判假鈔 | 誤報真鈔 |
|---|---|---|---|---|
| LDA | 100% | 98.3%（59/60） | 0 | 1 |
| QDA | 100% | 98.3%（59/60） | 0 | 1 |
| SVM（RBF，C = 1，gamma = 0.01） | 99.3% | 98.3%（59/60） | 0 | 1 |

- 三種方法錯的是同一張：第 70 筆真鈔。它的 diag 是 139.6，真鈔平均約 141.5、假鈔平均約 139.5，所以看起來比較像假鈔。
- SVM 的交叉驗證分數被拿來選參數，可能偏樂觀，要以測試集為準。
- 假設市面上只有 1% 是假鈔，即使假鈔全部抓到，被判為假鈔的紙幣也只有約 23% 真的是假鈔。因為真鈔太多，3.3% 的誤報就會蓋過真正的假鈔。這個誤報率只來自 30 張真鈔中的 1 張，所以 23% 是粗略估計。
- 把先驗改成 1% 假鈔，或把漏判成本設為誤報的 20 倍，這 60 張的判斷結果都沒有改變。

### 圖 4　LDA 的分類區域

<img src="results/swiss_LDA_QDA/03_swiss_LDA_decision_slice.png" alt="紙幣 LDA 分類區域" width="600">

### 圖 5　SVM 的分類區域

<img src="results/swiss_SVM/03_swiss_SVM_decision_slice.png" alt="紙幣 SVM 分類區域" width="600">

黑圈是判錯的紙幣。圖只畫 bottom 和 diag，其他四個變數固定在訓練資料的平均。

## 練習：鳶尾花

| 方法 | 評估資料 | 答錯 |
|---|---|---|
| LDA | 測試集 66 筆 | 0 |
| QDA | 測試集 66 筆 | 0 |
| SVM（RBF） | 訓練資料 150 筆 | 4 |
| SVM，versicolor、virginica 權重 100 倍 | 訓練資料 150 筆 | 2 |
| SVM，權重 500 倍 | 訓練資料 150 筆 | 0 |

SVM 這幾列是用訓練資料自己評估的，不能和 LDA、QDA 的測試結果直接比較。權重 500 倍全部答對，也可能是過度配適，要另外用測試集確認。

### 圖 6　LDA 的兩個區別軸

<img src="results/iris/iris_LDA.png" alt="鳶尾花 LDA" width="600">

### 圖 7　SVM 的支持向量（+ 為支持向量）

<img src="results/iris/iris_SVM.png" alt="鳶尾花 SVM" width="600">

## 總結

- LDA 假設各組的共變異數相同，分界是直線；QDA 讓各組不同，分界是曲線；SVM 用離分界最近的點決定界線。
- 資料很容易分開時，三種方法結果差不多，簡單的 LDA 就夠用。
- 判斷假鈔這類問題不能只看準確率，還要看漏判、誤報，以及假鈔實際占多少。
