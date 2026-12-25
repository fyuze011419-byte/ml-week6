# ============================================================================
# 案例二：瑞士紙幣真偽辨識（LDA；附 QDA 對照與先驗／成本情境）
# PPTX 新版：第 9、14–17、22、29–30、71–73、75–82 頁；瑞士紙幣主例第 71–82 頁。
# 本程式獨立執行；與 04_swiss_SVM.R 使用相同隨機切分。
# 把本 R 檔及 swiss3.csv 放在工作目錄，不要在此腳本寫絕對路徑。
# 套件：MASS（未安裝請先執行 install.packages("MASS")）。
# ============================================================================

# 程式註解及分頁依「ML_week2r (1).pptx」實際投影片順序（共 82 頁）修訂。
# 重要：每個程式都自行輸出完整主控台分析 TXT；執行結果以 R 為準。

# 【01｜PPT 第 56、71 頁】資料檢查：real / fake 各 100 筆，6 個量測
if (!requireNamespace("MASS", quietly = TRUE)) {
  stop("找不到 MASS 套件；請先執行 install.packages('MASS')。")
}
file_candidates <- "C:/Users/USER/Downloads/ML Week6/lda-qda-svm/swiss3.csv"
file_candidates <- c("swiss3.csv", "資料/swiss3.csv", "../資料/swiss3.csv", "swiss3(1).csv")
input_file <- file_candidates[file.exists(file_candidates)][1]
if (!file.exists(input_file)) stop("找不到 swiss3.csv 或 swiss3(1).csv。")
output_dir <- file.path("results", "swiss_LDA_QDA")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 將 cat()、print()、str() 與模型摘要完整同步寫入同一份 TXT。
# 此 TXT 由 R 真正執行時產生，圖檔與 CSV 另行輸出。
log_path <- file.path(output_dir, "00_完整分析結果_R.txt")
sink(log_path, split = TRUE)
cat("===========================================================\n")
cat("PPTX：ML_week2r (1).pptx，82 頁；腳本：", "03_swiss_LDA_QDA.R", "\n", sep="")
cat("執行時間：", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
cat("資料檔：", input_file, " | 結果目錄：", output_dir, "\n")
cat("===========================================================\n")

swiss <- read.csv(input_file, stringsAsFactors = FALSE)
features <- c("length", "left", "right", "bottom", "top", "diag")
needed <- c("type", features)
if (!all(needed %in% names(swiss))) stop("缺少欄位：", paste(setdiff(needed, names(swiss)), collapse = ", "))
swiss <- swiss[, needed, drop = FALSE]
swiss$type <- factor(swiss$type, levels = c("real", "fake"))  # 真鈔在前，假鈔為陽性
if (anyNA(swiss)) stop("資料含 NA 或未知紙幣類別。")
if (!all(vapply(swiss[features], is.numeric, logical(1)))) stop("量測欄位應為數值型。")
if (!all(table(swiss$type) >= 100)) stop("本課固定每類抽 70 張訓練，需每類至少 100 張。")
swiss$row_id <- seq_len(nrow(swiss))  # ID 僅供輸出追蹤，絕不放入自變數。

cat("\n=== 紙幣資料：200 筆、6 項量測 ===\n")
print(dim(swiss)); print(table(swiss$type)); print(summary(swiss[needed]))
group_means <- aggregate(swiss[features], list(type = swiss$type), mean)
cat("\n=== 類別平均數 ===\n"); print(group_means)
write.csv(group_means, file.path(output_dir, "group_means.csv"), row.names = FALSE)

# 【02｜PPT 第 72 頁】各類 70 訓練 + 30 測試，記錄 row_id
# 與 swiss_SVM 程式的抽樣方式、seed 完全一致；測試集不能拿來選參數。
set.seed(20261013)
train_id <- unlist(lapply(split(seq_len(nrow(swiss)), swiss$type),
                          function(ii) sample(ii, size = 70)), use.names = FALSE)
train <- swiss[train_id, c("type", features), drop = FALSE]
test <- swiss[-train_id, c("type", features), drop = FALSE]
test_row_id <- swiss$row_id[-train_id]
cat("\n=== 訓練／測試類別數 ===\n")
print(table(Train = train$type)); print(table(Test = test$type))
write.csv(data.frame(row_id = swiss$row_id,
                     partition = ifelse(swiss$row_id %in% train_id, "train", "test"),
                     true_type = swiss$type), file.path(output_dir, "data_split.csv"), row.names = FALSE)

png(file.path(output_dir, "01_swiss_train_pairs.png"), width = 1450, height = 1300, res = 145)
pairs(train[features], col = c("#2B7799", "#BE7B37")[as.integer(train$type)],
      pch = 19, cex = 0.6, main = "Swiss banknotes: Training data")
legend("topright", legend = levels(train$type),
       col = c("#2B7799", "#BE7B37"), pch = 19, bty = "n")
dev.off()

# 【03｜PPT 第 14–17、22、73 頁】LDA 共用 Σ；QDA 分組 Σ_k；相等先驗
# LDA：共用 Sigma。QDA：分別估計 Sigma_real、Sigma_fake。
# 先驗 pi_real=pi_fake=0.5 是示範假設，不表示市面上真偽比例各半。
prior_equal <- c(0.5, 0.5)
formula_s <- type ~ length + left + right + bottom + top + diag
fit_lda <- MASS::lda(formula_s, data = train, prior = prior_equal)
fit_qda <- MASS::qda(formula_s, data = train, prior = prior_equal)
cat("\n=== LDA 模型 ===\n"); print(fit_lda)
cat("\n=== QDA 模型 ===\n"); print(fit_qda)
cat("\nLDA 群平均：\n"); print(fit_lda$means)
cat("\nLDA 區別軸係數：\n"); print(fit_lda$scaling)

# 【04｜PPT 第 30、75–76 頁】訓練集內固定五折 CV；與 SVM 共享流程
# 本頁是增加的課程比較環節：投影片 75 頁設定的 fold 也可用於 LDA/QDA。
# 交叉驗證「只在訓練集內」完成，與真正測試資料完全隔離。
set.seed(20261014)
fold <- integer(nrow(train))
for (k in levels(train$type)) {
  ii <- which(train$type == k)
  fold[ii] <- sample(rep(1:5, length.out = length(ii)))
}
cat("\n=== 五折的真／假鈔分布 ===\n"); print(table(train$type, fold))

classes <- levels(train$type)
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

# LDA/QDA 的超參數在此固定，這是模型比較用 CV，而非利用 CV 調 LDA/QDA。
oof_lda <- oof_qda <- rep(NA_character_, nrow(train))
for (v in 1:5) {
  inner_train <- train[fold != v, , drop = FALSE]
  inner_valid <- train[fold == v, , drop = FALSE]
  m_l <- MASS::lda(formula_s, data = inner_train, prior = prior_equal)
  m_q <- MASS::qda(formula_s, data = inner_train, prior = prior_equal)
  oof_lda[fold == v] <- as.character(predict(m_l, newdata = inner_valid)$class)
  oof_qda[fold == v] <- as.character(predict(m_q, newdata = inner_valid)$class)
}
cat("\n=== 五折 CV：LDA 與 QDA ===\n")
print(round(rbind(LDA = metrics(train$type, oof_lda),
                  QDA = metrics(train$type, oof_qda)), 4))
write.csv(data.frame(row_id = train_id, true = train$type,
                     fold = fold, LDA_oof = oof_lda, QDA_oof = oof_qda),
          file.path(output_dir, "training_5fold_predictions.csv"), row.names = FALSE)

# 【05｜PPT 第 9、30、77 頁】混淆矩陣 Pred×True 與獨立測試評估
# 注意：Pred=real、True=fake 是「漏判假鈔」；相反方向是「誤報假鈔」。
p_train_l <- predict(fit_lda, newdata = train)
p_train_q <- predict(fit_qda, newdata = train)
p_test_l <- predict(fit_lda, newdata = test)
p_test_q <- predict(fit_qda, newdata = test)

pred_sets <- list(LDA_Train = p_train_l$class, QDA_Train = p_train_q$class,
                  LDA_5fold = oof_lda, QDA_5fold = oof_qda,
                  LDA_Test = p_test_l$class, QDA_Test = p_test_q$class)
true_sets <- list(train$type, train$type, train$type, train$type, test$type, test$type)
cat("\n=== 訓練、訓練集五折 CV、獨立測試集 ===\n")
summary_metrics <- do.call(rbind, lapply(seq_along(pred_sets), function(i) {
  nm <- names(pred_sets)[i]
  cat("\n", nm, " (Pred x True)\n", sep = "")
  tab <- confusion(pred_sets[[i]], true_sets[[i]])
  print(tab)
  write.csv(as.data.frame.matrix(tab), file.path(output_dir, paste0(nm, "_confusion.csv")))
  data.frame(method = nm, t(metrics(true_sets[[i]], pred_sets[[i]])), row.names = NULL)
}))
print(summary_metrics, row.names = FALSE, digits = 4)
write.csv(summary_metrics, file.path(output_dir, "swiss_LDA_QDA_metrics.csv"), row.names = FALSE)
write.csv(data.frame(row_id = test_row_id, true = test$type,
                     LDA_pred = p_test_l$class, QDA_pred = p_test_q$class,
                     LDA_p_fake = p_test_l$posterior[, "fake"]),
          file.path(output_dir, "test_predictions.csv"), row.names = FALSE)

png(file.path(output_dir, "02_LDA_test_confusion.png"), width = 1000, height = 850, res = 145)
mosaicplot(confusion(p_test_l$class, test$type),
           main = "Swiss LDA: Test Confusion Matrix", xlab = "Pred", ylab = "True",
           color = TRUE)
dev.off()

# 【06｜PPT 第 9、78 頁】改先驗為 1% 假鈔；切勿誤當真實盛行率
# MASS::predict.lda(..., prior = c(.99,.01)) 支援不同先驗機率。
# 這是「假設 1% 假鈔盛行率」的情境，不是從平衡樣本推得的真實盛行率。
p_equal <- predict(fit_lda, newdata = test, prior = c(0.5, 0.5))
p_rare <- predict(fit_lda, newdata = test, prior = c(0.99, 0.01))
prior_metrics <- rbind(Equal_50_50 = metrics(test$type, p_equal$class),
                       Rare_99_01 = metrics(test$type, p_rare$class))
cat("\n=== LDA 先驗情境比較 ===\n"); print(round(prior_metrics, 4))
write.csv(prior_metrics, file.path(output_dir, "prior_scenario_metrics.csv"))

# 【07｜PPT 第 79 頁】以 sensitivity / specificity 外推 1% 情境
scenario_summary <- function(pred, label, prev_fake = 0.01) {
  m <- metrics(test$type, pred)
  Se <- unname(m["sensitivity"]); Sp <- unname(m["specificity"])
  acc <- (1 - prev_fake) * Sp + prev_fake * Se
  denominator <- prev_fake * Se + (1 - prev_fake) * (1 - Sp)
  ppv <- if (denominator > 0) prev_fake * Se / denominator else NA_real_
  data.frame(scenario = label, prevalence_fake = prev_fake,
             sensitivity = Se, specificity = Sp,
             scenario_accuracy = acc, PPV_fake = ppv)
}
scenario_table <- rbind(scenario_summary(p_equal$class, "prior 50/50"),
                        scenario_summary(p_rare$class, "prior 99/01"))
cat("\n=== 假設流通中假鈔占 1% 的情境指標 ===\n"); print(scenario_table)
write.csv(scenario_table, file.path(output_dir, "prevalence_1pct_scenario.csv"), row.names = FALSE)

# 【08｜PPT 第 9、80 頁】漏判成本 20、誤報成本 1 與決策閾值 1/21
# 用 P(fake|x) > C_FP/(C_FP+C_FN) 進行決策；假設 C_FP=1、C_FN=20。
# 務必先使用「1% 的假鈔先驗」得到 posterior，再採成本門檻。
loss_false_negative <- 20
loss_false_positive <- 1
threshold <- loss_false_positive / (loss_false_positive + loss_false_negative)
cost_prediction <- factor(ifelse(p_rare$posterior[, "fake"] > threshold, "fake", "real"),
                          levels = classes)
cat("\n成本門檻：", threshold, "\n")
cat("成本調整後的測試混淆矩陣：\n"); print(confusion(cost_prediction, test$type))
cat("成本調整後指標：\n"); print(round(metrics(test$type, cost_prediction), 4))
write.csv(data.frame(row_id = test_row_id, true = test$type,
                     posterior_fake_with_prior_1pct = p_rare$posterior[, "fake"],
                     prediction_prior_1pct = p_rare$class,
                     prediction_cost_threshold = cost_prediction),
          file.path(output_dir, "cost_sensitive_predictions.csv"), row.names = FALSE)

# 【09｜PPT 第 81 頁】新紙幣量測值的 LDA/QDA 預測
# 原投影片量測為 length=214.9, left=130.1, right=129.9,
# bottom=9.0, top=10.6, diag=140.5。
new_bill <- data.frame(length = 214.9, left = 130.1, right = 129.9,
                       bottom = 9.0, top = 10.6, diag = 140.5)
new_bill_lda <- predict(fit_lda, newdata = new_bill)
new_bill_qda <- predict(fit_qda, newdata = new_bill)
cat("\n=== 新紙幣分類（使用 140 張訓練建立模型）===\n")
cat("LDA 預測：", as.character(new_bill_lda$class), "\n")
print(new_bill_lda$posterior)
cat("QDA 預測：", as.character(new_bill_qda$class), "\n")
print(new_bill_qda$posterior)
write.csv(data.frame(method = c("LDA", "QDA"),
                     predicted_class = c(as.character(new_bill_lda$class),
                                         as.character(new_bill_qda$class)),
                     posterior_fake = c(new_bill_lda$posterior[1, "fake"],
                                        new_bill_qda$posterior[1, "fake"])),
          file.path(output_dir, "new_bill_predictions.csv"), row.names = FALSE)


# 【新增圖｜PPT 第 17、22、71、77 頁】六維 LDA / QDA 在 bottom × diag 上的 2D 切片。
# length、left、right、top 固定於訓練資料平均；不是只用二欄重新建模。
plot_swiss_region <- function(model, label, filename, pred_test) {
  xx <- seq(min(swiss$bottom)-1, max(swiss$bottom)+1, length.out = 180)
  yy <- seq(min(swiss$diag)-1, max(swiss$diag)+1, length.out = 180)
  new_grid <- expand.grid(bottom = xx, diag = yy)
  for (nm in setdiff(features, c("bottom", "diag"))) {
    new_grid[[nm]] <- mean(train[[nm]])
  }
  z <- matrix(as.integer(predict(model, newdata = new_grid)$class),
              nrow = length(xx), ncol = length(yy))
  png(file.path(output_dir, filename), width = 1250, height = 1000, res = 145)
  image(xx, yy, z, breaks = c(.5, 1.5, 2.5), col = c("#d9ecf3", "#fae7d4"),
        xlab = "bottom", ylab = "diag", main = paste(label, "decision slice"))
  contour(xx, yy, z, levels = 1.5, add = TRUE, drawlabels = FALSE, lwd = 2)
  points(test$bottom, test$diag, pch = 19,
         col = c("#236C9C", "#D58B32")[as.integer(test$type)])
  miss <- as.character(pred_test) != as.character(test$type)
  if (any(miss)) points(test$bottom[miss], test$diag[miss], pch = 1, cex = 1.6, lwd = 1.8)
  legend("topright", c("real", "fake", "misclassified"), pch = c(19, 19, 1),
         col = c("#236C9C", "#D58B32", "black"), bty = "n")
  mtext("2D slice: four other inputs fixed at training means.", side = 1, line = 4, cex = .77)
  dev.off()
}
plot_swiss_region(fit_lda, "Swiss LDA", "03_swiss_LDA_decision_slice.png", p_test_l$class)
plot_swiss_region(fit_qda, "Swiss QDA", "04_swiss_QDA_decision_slice.png", p_test_q$class)

# 【10｜PPT 第 82 頁】輸出模型與環境資訊
saveRDS(list(LDA = fit_lda, QDA = fit_qda, train_row_id = train_id,
             features = features, levels = classes),
        file.path(output_dir, "swiss_LDA_QDA_models.rds"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))

cat("\n=== sessionInfo（供檢查 R 與套件版本）===\n")
print(sessionInfo())
cat("\n=== 本程式產生的輸出檔案清單 ===\n")
print(sort(list.files(output_dir, full.names = FALSE)))
cat("\n【判讀提醒】原始輸出、混淆矩陣、CV 與測試集結果具有不同意義；詳見各節註解。\n")
cat("\n完成。輸出目錄：", normalizePath(output_dir), "\n")
# 關閉 TXT 錄製；若手動逐行執行時發生例外，可先輸入 sink() 恢復。
sink()
