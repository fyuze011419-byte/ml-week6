# ============================================================================
# 案例二：瑞士紙幣真偽辨識（SVM 線性核／RBF 核、交叉驗證調參）
# PPTX 新版：第 33–54、71–72、74–77、81–82 頁；SVM 調參 75–76 頁。
# 本檔是獨立可執行的完整程式，不呼叫其他 R 檔；請先將 R 與 CSV
# 放在同一工作目錄，再在 RStudio Source 執行。
# 套件：e1071（未安裝請先執行 install.packages("e1071")）。
# ============================================================================

# 程式註解及分頁依「ML_week2r (1).pptx」實際投影片順序（共 82 頁）修訂。
# 重要：每個程式都自行輸出完整主控台分析 TXT；執行結果以 R 為準。

# 【01｜PPT 第 56、71 頁】載入瑞士紙幣六項量測與分類標籤
if (!requireNamespace("e1071", quietly = TRUE)) {
  stop("找不到 e1071 套件；請先執行 install.packages('e1071')。")
}
file_candidates <- "C:/Users/USER/Downloads/ML Week6/lda-qda-svm/swiss3.csv"
file_candidates <- c("swiss3.csv", "資料/swiss3.csv", "../資料/swiss3.csv", "swiss3(1).csv")
input_file <- file_candidates[file.exists(file_candidates)][1]
if (!file.exists(input_file)) stop("找不到 swiss3.csv 或 swiss3(1).csv。")
output_dir <- file.path("results", "swiss_SVM")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 將 cat()、print()、str() 與模型摘要完整同步寫入同一份 TXT。
# 此 TXT 由 R 真正執行時產生，圖檔與 CSV 另行輸出。
log_path <- file.path(output_dir, "00_完整分析結果_R.txt")
sink(log_path, split = TRUE)
cat("===========================================================\n")
cat("PPTX：ML_week2r (1).pptx，82 頁；腳本：", "04_swiss_SVM.R", "\n", sep="")
cat("執行時間：", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
cat("資料檔：", input_file, " | 結果目錄：", output_dir, "\n")
cat("===========================================================\n")

swiss <- read.csv(input_file, stringsAsFactors = FALSE)
features <- c("length", "left", "right", "bottom", "top", "diag")
needed <- c("type", features)
if (!all(needed %in% names(swiss))) stop("資料缺少欄位：", paste(setdiff(needed, names(swiss)), collapse = ", "))
swiss <- swiss[, needed, drop = FALSE]
swiss$type <- factor(swiss$type, levels = c("real", "fake"))
if (anyNA(swiss)) stop("資料含 NA、非 real/fake 類別或未知缺漏值。")
if (!all(vapply(swiss[features], is.numeric, logical(1)))) stop("量測欄位必須是數值型。")
if (!all(table(swiss$type) >= 100)) stop("每類至少需要 100 張紙幣以進行本教材切分。")
swiss$row_id <- seq_len(nrow(swiss))
cat("\n=== Swiss 鈔票資料 ===\n")
print(dim(swiss)); print(table(swiss$type))

# 【02｜PPT 第 72 頁】兩類各 70/30 的固定分層切分
set.seed(20261013)
train_id <- unlist(lapply(split(seq_len(nrow(swiss)), swiss$type),
                          function(ii) sample(ii, size = 70)), use.names = FALSE)
train <- swiss[train_id, c("type", features), drop = FALSE]
test <- swiss[-train_id, c("type", features), drop = FALSE]
test_row_id <- swiss$row_id[-train_id]
classes <- levels(train$type)
cat("\n=== Train / Test 的類別數 ===\n")
print(table(train$type)); print(table(test$type))
write.csv(data.frame(row_id = swiss$row_id,
                     partition = ifelse(swiss$row_id %in% train_id, "train", "test"),
                     true_type = swiss$type),
          file.path(output_dir, "data_split.csv"), row.names = FALSE)

# 【03｜PPT 第 9、30、77 頁】混淆矩陣定義（fake 陽性）與分類指標
# fake 為陽性。Pred=real、True=fake 是漏判（FN）。
confusion <- function(pred, truth) {
  table(Pred = factor(pred, levels = classes), True = factor(truth, levels = classes))
}
metrics <- function(truth, pred) {
  tab <- confusion(pred, truth)
  sens <- tab["fake", "fake"] / sum(tab[, "fake"])
  spec <- tab["real", "real"] / sum(tab[, "real"])
  c(accuracy = sum(diag(tab)) / sum(tab), balanced_accuracy = (sens + spec) / 2,
    sensitivity = sens, specificity = spec,
    false_negative = as.numeric(tab["real", "fake"]),
    false_positive = as.numeric(tab["fake", "real"]))
}

# 【04｜PPT 第 33–35、46–54、74 頁】C-SVM、RBF、尺度化與支持向量
# type="C-classification" 為分類；radial 為 RBF 核。
# scale=TRUE：每次 fit 僅使用當前訓練資料估計平均與標準差；
# predict() 會沿用訓練時儲存的尺度，避免測試資料洩漏。
svm_formula <- type ~ length + left + right + bottom + top + diag
demo <- e1071::svm(svm_formula, data = train, type = "C-classification",
                   kernel = "radial", cost = 1, gamma = 0.1,
                   scale = TRUE)
cat("\n=== 示範模型：RBF SVM, C=1, gamma=0.1 ===\n")
print(demo); cat("支持向量個數：", demo$tot.nSV, "\n")

# 【05｜PPT 第 48、50–54、75 頁】固定分層五折及共 16 組參數
# 線性核：C ∈ {0.1,1,10,100}；RBF 核：C 同上，gamma ∈ {0.01,0.1,1}。
# 每組參數採相同 5 個 fold，並用訓練集 OOF balanced accuracy 選參數。
set.seed(20261014)
fold <- integer(nrow(train))
for (k in classes) {
  ii <- which(train$type == k)
  fold[ii] <- sample(rep(1:5, length.out = length(ii)))
}
cat("\n=== 每個驗證折的類別數（預期每折 real/fake 各 14 張）===\n")
print(table(train$type, fold))

cost_values <- c(0.1, 1, 10, 100)
gamma_values <- c(0.01, 0.1, 1)
# 線性核的 gamma 不參與運算，但 svm() 仍可接收正值；避免傳入 NA。
grid <- rbind(
  data.frame(kernel = "linear", cost = cost_values, gamma = 1 / length(features)),
  expand.grid(kernel = "radial", cost = cost_values, gamma = gamma_values,
              stringsAsFactors = FALSE)
)
rownames(grid) <- NULL
cat("\n候選參數共", nrow(grid), "組\n")
print(grid)

# 每一組候選參數都由本函數在同一折重新訓練。
fit_svm <- function(dat, param) {
  e1071::svm(svm_formula, data = dat[, needed, drop = FALSE],
             type = "C-classification", kernel = as.character(param$kernel),
             cost = as.numeric(param$cost), gamma = as.numeric(param$gamma),
             scale = TRUE)
}

# 【06｜PPT 第 75–76 頁】用訓練集 OOF 的 balanced accuracy 選參數
cv_ba <- numeric(nrow(grid))
cv_acc <- numeric(nrow(grid))
cv_false_negative <- numeric(nrow(grid))
for (j in seq_len(nrow(grid))) {
  oof <- rep(NA_character_, nrow(train))
  for (v in 1:5) {
    fit <- fit_svm(train[fold != v, , drop = FALSE], grid[j, , drop = FALSE])
    holdout <- train[fold == v, features, drop = FALSE]
    oof[fold == v] <- as.character(predict(fit, newdata = holdout))
  }
  m <- metrics(train$type, oof)
  cv_ba[j] <- unname(m["balanced_accuracy"])
  cv_acc[j] <- unname(m["accuracy"])
  cv_false_negative[j] <- unname(m["false_negative"])
  cat(sprintf("[%02d/%02d] %-6s C=%-5g gamma=%-5g | CV BA=%.4f, Accuracy=%.4f, FN=%g\n",
              j, nrow(grid), as.character(grid$kernel[j]), grid$cost[j],
              grid$gamma[j], cv_ba[j], cv_acc[j], cv_false_negative[j]))
}
grid$CV_balanced_accuracy <- cv_ba
grid$CV_accuracy <- cv_acc
grid$CV_false_negative <- cv_false_negative

# 選擇規則：balanced accuracy 越高越好；同分時先 linear，再較小 cost。
ord <- order(-grid$CV_balanced_accuracy, grid$kernel != "linear",
             grid$cost, grid$gamma)
ranked_grid <- grid[ord, , drop = FALSE]
best <- ranked_grid[1, , drop = FALSE]
cat("\n=== 五折 CV 最佳 SVM 參數 ===\n")
print(best, row.names = FALSE)
write.csv(ranked_grid, file.path(output_dir, "svm_5fold_grid_scores.csv"), row.names = FALSE)
write.csv(data.frame(row_id = train_id, fold = fold, truth = train$type),
          file.path(output_dir, "svm_cv_fold_assignment.csv"), row.names = FALSE)

# 選定參數後重新跑相同折次，保留每張紙幣的 OOF 預測（僅用來閱讀 CV 結果）。
# 警告：這個分數參與了參數選擇，不能視為完全獨立的泛化表現。
oof_best <- rep(NA_character_, nrow(train))
for (v in 1:5) {
  m_v <- fit_svm(train[fold != v, , drop = FALSE], best)
  oof_best[fold == v] <- as.character(predict(m_v, newdata = train[fold == v, features, drop = FALSE]))
}
cat("\n=== 最佳參數之五折 OOF 混淆矩陣（選模用，不是獨立測試）===\n")
print(confusion(oof_best, train$type))
write.csv(as.data.frame.matrix(confusion(oof_best, train$type)),
          file.path(output_dir, "svm_selected_5fold_confusion.csv"))
write.csv(data.frame(row_id = train_id, fold = fold, True = train$type, Pred = oof_best),
          file.path(output_dir, "svm_selected_5fold_oof.csv"), row.names = FALSE)

# 【07｜PPT 第 30、77 頁】最終訓練模型與 60 張獨立測試紙幣
fit_final <- fit_svm(train, best)
# 注意：test 完全不參與 grid 的選擇，也沒有額外使用測試資料估標準差。
pred_train <- predict(fit_final, newdata = train[features])
pred_test <- predict(fit_final, newdata = test[features])

cat("\n=== 最終模型 ===\n"); print(fit_final)
cat("\n支持向量總數：", fit_final$tot.nSV, "\n")
cat("\n訓練集混淆矩陣（Pred x True）：\n")
print(confusion(pred_train, train$type))
cat("\n測試集混淆矩陣（Pred x True）：\n")
print(confusion(pred_test, test$type))
cat("\n測試集指標：\n"); print(round(metrics(test$type, pred_test), 4))

score_table <- rbind(
  data.frame(stage = "Training_apparent", t(metrics(train$type, pred_train))),
  data.frame(stage = "Training_5fold_tuning_CV", t(metrics(train$type, oof_best))),
  data.frame(stage = "Independent_Test", t(metrics(test$type, pred_test)))
)
print(score_table, row.names = FALSE, digits = 4)
write.csv(score_table, file.path(output_dir, "svm_performance.csv"), row.names = FALSE)
write.csv(as.data.frame.matrix(confusion(pred_test, test$type)),
          file.path(output_dir, "svm_test_confusion.csv"))
write.csv(data.frame(row_id = test_row_id, True = test$type, Pred = pred_test),
          file.path(output_dir, "svm_test_predictions.csv"), row.names = FALSE)

# 【08｜PPT 第 81 頁】新紙幣分類（SVM 類別不可直接當事後機率）
new_bill <- data.frame(length = 214.9, left = 130.1, right = 129.9,
                       bottom = 9.0, top = 10.6, diag = 140.5)
new_bill_pred <- predict(fit_final, newdata = new_bill)
cat("\n=== 新紙幣預測：", as.character(new_bill_pred), "===\n")
# 未做 Platt scaling 的 SVM 輸出是類別，而非 LDA 的模型事後機率。
write.csv(data.frame(new_bill, SVM_prediction = new_bill_pred),
          file.path(output_dir, "new_bill_SVM_prediction.csv"), row.names = FALSE)

# 【09｜PPT 第 35、54、82 頁】支持向量投影與調參圖
png(file.path(output_dir, "01_svm_cv_grid.png"), width = 1250, height = 950, res = 150)
plot(seq_len(nrow(grid)), grid$CV_balanced_accuracy, pch = 19,
     col = ifelse(grid$kernel == "linear", "#28789A", "#C0853B"),
     xaxt = "n", ylim = c(0, 1), xlab = "Candidate (C, gamma)",
     ylab = "5-fold CV balanced accuracy", main = "Swiss SVM: Parameter Selection")
axis(1, at = seq_len(nrow(grid)), labels = seq_len(nrow(grid)), cex.axis = 0.8)
legend("bottomleft", legend = c("Linear", "RBF"),
       col = c("#28789A", "#C0853B"), pch = 19, bty = "n")
dev.off()

png(file.path(output_dir, "02_svm_support_vectors_projection.png"),
    width = 1150, height = 950, res = 150)
plot(train$bottom, train$diag, pch = 19, cex = 0.85,
     col = c("#28789A", "#C0853B")[as.integer(train$type)],
     xlab = "bottom", ylab = "diag",
     main = "Swiss SVM: Support Vectors (2D Projection)")
points(train$bottom[fit_final$index], train$diag[fit_final$index],
       pch = 1, cex = 1.35, lwd = 1.6)
legend("topright", c("real", "fake", "support vector"),
       pch = c(19, 19, 1), col = c("#28789A", "#C0853B", "black"), bty = "n")
mtext("Projection only: model uses all six measurements.", side = 1, line = 4, cex = 0.75)
dev.off()


# 【新增圖｜PPT 第 35、46、71–77 頁】SVM 六維決策區域在 bottom × diag 的切面。
# 其餘四個量測固定為訓練資料平均；實際 SVM 訓練包含全部六個特徵。
xx <- seq(min(swiss$bottom)-1, max(swiss$bottom)+1, length.out = 180)
yy <- seq(min(swiss$diag)-1, max(swiss$diag)+1, length.out = 180)
svm_grid <- expand.grid(bottom = xx, diag = yy)
for (nm in setdiff(features, c("bottom", "diag"))) svm_grid[[nm]] <- mean(train[[nm]])
region <- matrix(as.integer(predict(fit_final, newdata = svm_grid)),
                 nrow = length(xx), ncol = length(yy))
png(file.path(output_dir, "03_swiss_SVM_decision_slice.png"), width = 1250, height = 1000, res = 145)
image(xx, yy, region, breaks = c(.5, 1.5, 2.5), col = c("#d9ecf3", "#fae7d4"),
      xlab = "bottom", ylab = "diag", main = "Swiss SVM decision slice")
contour(xx, yy, region, levels = 1.5, add = TRUE, drawlabels = FALSE, lwd = 2)
points(test$bottom, test$diag, pch = 19,
       col = c("#236C9C", "#D58B32")[as.integer(test$type)])
miss <- as.character(pred_test) != as.character(test$type)
if (any(miss)) points(test$bottom[miss], test$diag[miss], pch = 1, cex = 1.6, lwd = 2)
legend("topright", c("real", "fake", "misclassified"), pch = c(19, 19, 1),
       col = c("#236C9C", "#D58B32", "black"), bty = "n")
mtext("Six-feature classifier shown on a two-feature slice.", side = 1, line = 4, cex = .78)
dev.off()

# 【10｜PPT 第 82 頁】模型、結果、sessionInfo 存檔
saveRDS(list(model = fit_final, best = best, all_grid = grid,
             train_row_id = train_id, features = features),
        file.path(output_dir, "swiss_SVM_model.rds"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
cat("\n提醒：SVM 之最佳調參 CV 成績可能因選模而樂觀；真正未見評估請看測試集。\n")

cat("\n=== sessionInfo（供檢查 R 與套件版本）===\n")
print(sessionInfo())
cat("\n=== 本程式產生的輸出檔案清單 ===\n")
print(sort(list.files(output_dir, full.names = FALSE)))
cat("\n【判讀提醒】原始輸出、混淆矩陣、CV 與測試集結果具有不同意義；詳見各節註解。\n")
cat("完成。輸出目錄：", normalizePath(output_dir), "\n")
# 關閉 TXT 錄製；若手動逐行執行時發生例外，可先輸入 sink() 恢復。
sink()
