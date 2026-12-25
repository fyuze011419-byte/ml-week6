# ============================================================================
# 案例一：昆蟲物種判別（SVM：線性核與 RBF 核）
# PPTX 新版：第 33–54 頁為 SVM 原理，第 57–64 頁為昆蟲資料，第 75–76 頁為五折調參概念。巢狀 LOOCV 是教學延伸。
# 20 筆小樣本不宜只看訓練準確率：
#   A. 示範：固定 C/gamma 的 LOOCV。
#   B. 正式：外層 LOOCV + 內層分層 4-fold 選 C/gamma（巢狀交叉驗證）。
#   C. 使用完整 20 筆再選參數擬合，預測新昆蟲 x=(194,124,49)。
# 單一程式檔完整可執行；套件 e1071（先安裝 install.packages("e1071")）。
# ============================================================================

# 程式註解及分頁依「ML_week2r (1).pptx」實際投影片順序（共 82 頁）修訂。
# 重要：每個程式都自行輸出完整主控台分析 TXT；執行結果以 R 為準。

# 【01｜PPT 第 3、56–58 頁】讀取昆蟲與三個量測特徵
if (!requireNamespace("e1071", quietly = TRUE)) {
  stop("找不到 e1071 套件；請先執行 install.packages('e1071')。")
}
file_candidates <- "C:/Users/USER/Downloads/ML Week6/lda-qda-svm/insect.csv"
input_file <- file_candidates[file.exists(file_candidates)][1]
if (!file.exists(input_file)) stop("找不到 insect.csv 或 insect(1).csv。")
output_dir <- file.path("results", "insect_SVM")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 將 cat()、print()、str() 與模型摘要完整同步寫入同一份 TXT。
# 此 TXT 由 R 真正執行時產生，圖檔與 CSV 另行輸出。
log_path <- file.path(output_dir, "00_完整分析結果_R.txt")
sink(log_path, split = TRUE)
cat("===========================================================\n")
cat("PPTX：ML_week2r (1).pptx，82 頁；腳本：", "02_insect_SVM.R", "\n", sep="")
cat("執行時間：", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
cat("資料檔：", input_file, " | 結果目錄：", output_dir, "\n")
cat("===========================================================\n")

insect <- read.csv(input_file, stringsAsFactors = FALSE)
features <- c("joint1", "joint2", "aedeagus")
needed <- c("species", features)
if (!all(needed %in% names(insect))) stop("資料缺少欄位：", paste(setdiff(needed, names(insect)), collapse = ", "))
insect <- insect[, needed, drop = FALSE]
insect$species <- factor(insect$species, levels = c("a", "b"))
if (anyNA(insect)) stop("資料含缺漏或非 a/b 的物種類別。")
if (!all(vapply(insect[features], is.numeric, logical(1)))) stop("特徵必須為數值型。")
if (any(table(insect$species) < 8)) stop("巢狀交叉驗證需要每類至少 8 筆資料。")
classes <- levels(insect$species)
cat("\n=== 昆蟲 SVM 分析 ===\n")
print(table(insect$species)); print(summary(insect[features]))

# 【02｜PPT 第 34–35、46、48–54、75 頁】線性與 RBF 核、C/gamma 候選
# 參照第 75 頁的候選網格：線性核 C 4 組、RBF 核 C × gamma 12 組。
# 線性核並不使用 gamma；此處傳 1/p 作佔位（不影響 linear kernel）。
cost_values <- c(0.1, 1, 10, 100)
gamma_values <- c(0.01, 0.1, 1)
grid <- rbind(
  data.frame(kernel = "linear", cost = cost_values, gamma = 1 / length(features)),
  expand.grid(kernel = "radial", cost = cost_values, gamma = gamma_values,
              stringsAsFactors = FALSE)
)
rownames(grid) <- NULL

svm_formula <- species ~ joint1 + joint2 + aedeagus
fit_svm <- function(dat, par) {
  e1071::svm(svm_formula, data = dat[, needed, drop = FALSE],
             type = "C-classification", kernel = as.character(par$kernel),
             cost = as.numeric(par$cost), gamma = as.numeric(par$gamma),
             scale = TRUE)
}

confusion <- function(pred, truth) {
  table(Pred = factor(pred, levels = classes), True = factor(truth, levels = classes))
}
metrics <- function(truth, pred) {
  tab <- confusion(pred, truth)
  recall <- diag(tab) / colSums(tab)
  c(accuracy = sum(diag(tab)) / sum(tab), balanced_accuracy = mean(recall),
    correct = sum(diag(tab)), n = sum(tab))
}

# 【03｜PPT 第 30、62 頁】固定 SVM 參數的 LOOCV
# 「固定參數」不根據驗證資料調整，便於展示一筆一筆留出預測的觀念。
loo_fixed <- function(dat, par) {
  ans <- rep(NA_character_, nrow(dat))
  for (i in seq_len(nrow(dat))) {
    m <- fit_svm(dat[-i, , drop = FALSE], par)
    ans[i] <- as.character(predict(m, newdata = dat[i, features, drop = FALSE]))
  }
  ans
}
fixed_linear <- data.frame(kernel = "linear", cost = 1, gamma = 1 / length(features))
fixed_rbf <- data.frame(kernel = "radial", cost = 1, gamma = 0.1)
fixed_linear_loo <- loo_fixed(insect, fixed_linear)
fixed_rbf_loo <- loo_fixed(insect, fixed_rbf)
cat("\n=== 固定參數 LOOCV（與選模程序分開）===\n")
cat("\nLinear C=1\n"); print(confusion(fixed_linear_loo, insect$species))
cat("\nRBF C=1, gamma=0.1\n"); print(confusion(fixed_rbf_loo, insect$species))

# 【04｜PPT 第 50–54、75–76 頁】訓練資料內分層交叉驗證選參數
# 注意：折內 e1071::svm(scale=TRUE) 會重新估計訓練組尺度；
# 不先用全部 20 筆標準化，避免讓留下的樣本資訊滲入擬合。
# 只用一個明確的規則選最佳模型：balanced accuracy 最大；
# 同分時優先線性核，再選 C 較小的模型。
tune_in_training <- function(dat, fold_seed) {
  set.seed(fold_seed)
  f <- integer(nrow(dat))
  for (k in classes) {
    ii <- which(dat$species == k)
    f[ii] <- sample(rep(1:4, length.out = length(ii)))
  }
  cv_acc <- cv_ba <- numeric(nrow(grid))
  for (j in seq_len(nrow(grid))) {
    oof <- rep(NA_character_, nrow(dat))
    for (v in 1:4) {
      m <- fit_svm(dat[f != v, , drop = FALSE], grid[j, , drop = FALSE])
      oof[f == v] <- as.character(predict(m, newdata = dat[f == v, features, drop = FALSE]))
    }
    score <- metrics(dat$species, oof)
    cv_acc[j] <- unname(score["accuracy"])
    cv_ba[j] <- unname(score["balanced_accuracy"])
  }
  tbl <- transform(grid, CV_accuracy = cv_acc, CV_balanced_accuracy = cv_ba)
  ordering <- order(-tbl$CV_balanced_accuracy, tbl$kernel != "linear",
                    tbl$cost, tbl$gamma)
  list(best = tbl[ordering[1], , drop = FALSE],
       scores = tbl[ordering, , drop = FALSE])
}

# 【05｜PPT 第 30、62、75–76 頁】巢狀 LOOCV：避免調參資訊洩漏（課堂延伸）
# 外層那 1 筆完全不可參與：內層折切分、C/gamma 選擇、特徵標準化。
# 這可以評估「含選參數的整體訓練程序」，避免先用全資料選參數再 LOOCV。
outer_prediction <- rep(NA_character_, nrow(insect))
outer_choices <- vector("list", nrow(insect))
for (i in seq_len(nrow(insect))) {
  train_outer <- insect[-i, , drop = FALSE]
  test_outer <- insect[i, , drop = FALSE]
  tuned <- tune_in_training(train_outer, fold_seed = 20261014 + i)
  final_outer <- fit_svm(train_outer, tuned$best)
  outer_prediction[i] <- as.character(predict(final_outer,
                                               newdata = test_outer[features]))
  outer_choices[[i]] <- data.frame(held_out_row = i, true = as.character(test_outer$species),
                                    prediction = outer_prediction[i],
                                    kernel = as.character(tuned$best$kernel),
                                    cost = tuned$best$cost, gamma = tuned$best$gamma,
                                    inner_CV_balanced_accuracy = tuned$best$CV_balanced_accuracy)
  cat(sprintf("Outer LOOCV %02d/%02d | true=%s pred=%s | %s, C=%g, gamma=%g\n",
              i, nrow(insect), as.character(test_outer$species), outer_prediction[i],
              as.character(tuned$best$kernel), tuned$best$cost, tuned$best$gamma))
}
cat("\n=== SVM 巢狀 LOOCV：外層未見預測 ===\n")
print(confusion(outer_prediction, insect$species))
print(round(metrics(insect$species, outer_prediction), 4))

outer_choices <- do.call(rbind, outer_choices)
write.csv(outer_choices, file.path(output_dir, "nested_LOOCV_outer_predictions.csv"), row.names = FALSE)
write.csv(as.data.frame.matrix(confusion(outer_prediction, insect$species)),
          file.path(output_dir, "nested_LOOCV_confusion.csv"))

# 【06｜PPT 第 57、60、64 頁】全資料最終模型及新昆蟲預測
# 最終部署模型先在全資料內以分層 CV 選參數，然後用完整 20 筆擬合。
# 這個模型的「訓練準確率」不可拿來取代巢狀 LOOCV 的結果。
final_tune <- tune_in_training(insect, fold_seed = 20261014)
best <- final_tune$best
fit_final <- fit_svm(insect, best)
train_prediction <- predict(fit_final, newdata = insect[features])
new_insect <- data.frame(joint1 = 194, joint2 = 124, aedeagus = 49)
new_insect_prediction <- predict(fit_final, newdata = new_insect)

cat("\n=== 完整 20 筆資料的最佳參數（訓練集內 CV 選取）===\n")
print(best, row.names = FALSE)
cat("支持向量個數：", fit_final$tot.nSV, "\n")
cat("新昆蟲 x=(194,124,49) 的 SVM 分類：",
    as.character(new_insect_prediction), "\n")
cat("注意：SVM 類別預測不是 LDA 的事後機率；需要校準才可討論機率。\n")
write.csv(final_tune$scores, file.path(output_dir, "final_4fold_grid_scores.csv"), row.names = FALSE)
write.csv(data.frame(new_insect, SVM_prediction = new_insect_prediction),
          file.path(output_dir, "new_insect_SVM_prediction.csv"), row.names = FALSE)

# 【07｜PPT 第 30、55、62 頁】訓練結果與未見資料評估分開
res <- rbind(
  data.frame(method = "SVM_linear_fixed_LOOCV", t(metrics(insect$species, fixed_linear_loo))),
  data.frame(method = "SVM_RBF_fixed_LOOCV", t(metrics(insect$species, fixed_rbf_loo))),
  data.frame(method = "SVM_nested_LOOCV", t(metrics(insect$species, outer_prediction))),
  data.frame(method = "SVM_final_training_apparent", t(metrics(insect$species, train_prediction)))
)
cat("\n=== 昆蟲 SVM 表現：請以巢狀 LOOCV 當作含調參程序的主要評估 ===\n")
print(res, row.names = FALSE, digits = 4)
write.csv(res, file.path(output_dir, "insect_SVM_metrics.csv"), row.names = FALSE)
write.csv(data.frame(row_id = seq_len(nrow(insect)), true = insect$species,
                     linear_fixed_LOOCV = fixed_linear_loo,
                     radial_fixed_LOOCV = fixed_rbf_loo,
                     nested_LOOCV = outer_prediction,
                     training_final = train_prediction),
          file.path(output_dir, "insect_SVM_all_predictions.csv"), row.names = FALSE)

# 【08｜PPT 第 35、46、54 頁】支持向量及 C/gamma 的圖形解釋
png(file.path(output_dir, "01_insect_SVM_support_vectors.png"),
    width = 1150, height = 900, res = 150)
plot(insect$joint1, insect$joint2, pch = 19, cex = 1.1,
     col = c("#236C9C", "#D58B32")[as.integer(insect$species)],
     xlab = "joint1", ylab = "joint2",
     main = "Insect SVM: Support Vectors (2D Projection)")
points(insect$joint1[fit_final$index], insect$joint2[fit_final$index],
       pch = 1, cex = 1.65, lwd = 1.6)
legend("topright", legend = c("species a", "species b", "support vector"),
       pch = c(19, 19, 1), col = c("#236C9C", "#D58B32", "black"), bty = "n")
mtext("Projection only: SVM uses joint1, joint2 and aedeagus.",
      side = 1, line = 4, cex = 0.72)
dev.off()

png(file.path(output_dir, "02_insect_SVM_CV_grid.png"),
    width = 1200, height = 900, res = 150)
plot(seq_len(nrow(final_tune$scores)), final_tune$scores$CV_balanced_accuracy,
     pch = 19, col = ifelse(final_tune$scores$kernel == "linear", "#236C9C", "#D58B32"),
     ylim = c(0, 1), xlab = "Candidate rank (ordered by 4-fold CV)",
     ylab = "Inner balanced accuracy", main = "Insect SVM: Full-data Parameter Search")
legend("bottomleft", legend = c("linear", "radial"),
       pch = 19, col = c("#236C9C", "#D58B32"), bty = "n")
dev.off()


# 【新增圖｜PPT 第 35、46、54、57 頁】SVM 決策區域 (aedeagus 固定 49)
# 決策邊界只是在 joint1 × joint2 平面切過三維模型的橫切圖。
xseq <- seq(min(insect$joint1) - 7, max(insect$joint1) + 7, length.out = 180)
yseq <- seq(min(insect$joint2) - 7, max(insect$joint2) + 7, length.out = 180)
svm_grid <- expand.grid(joint1 = xseq, joint2 = yseq)
svm_grid$aedeagus <- 49
svm_area <- matrix(as.integer(predict(fit_final, newdata = svm_grid)),
                   nrow = length(xseq), ncol = length(yseq))
png(file.path(output_dir, "03_insect_SVM_decision_slice.png"), width = 1250, height = 1000, res = 145)
image(xseq, yseq, svm_area, breaks = c(.5, 1.5, 2.5),
      col = c("#d9ecf3", "#fae7d4"), xlab = "joint1", ylab = "joint2",
      main = "Insect SVM decision slice (aedeagus=49)")
contour(xseq, yseq, svm_area, levels = 1.5, add = TRUE, drawlabels = FALSE, lwd = 2)
points(insect$joint1, insect$joint2, pch = 19,
       col = c("#236C9C", "#D58B32")[as.integer(insect$species)])
points(194, 124, pch = 8, cex = 1.9, lwd = 2)
legend("topright", c("species a", "species b", "new insect"),
       pch = c(19, 19, 8), col = c("#236C9C", "#D58B32", "black"), bty = "n")
mtext("2D slice of the 3D model; all features are used.", side = 1, line = 4, cex = .78)
dev.off()

# 【09｜PPT 第 64、82 頁】存檔與可重現性
saveRDS(list(model = fit_final, best = best, grid_scores = final_tune$scores,
             features = features, species_levels = classes),
        file.path(output_dir, "insect_SVM_model.rds"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
cat("\n結論提醒：小樣本估計不穩定；訓練 accuracy 不能當作泛化能力。\n")

cat("\n=== sessionInfo（供檢查 R 與套件版本）===\n")
print(sessionInfo())
cat("\n=== 本程式產生的輸出檔案清單 ===\n")
print(sort(list.files(output_dir, full.names = FALSE)))
cat("\n【判讀提醒】原始輸出、混淆矩陣、CV 與測試集結果具有不同意義；詳見各節註解。\n")
cat("完成。輸出目錄：", normalizePath(output_dir), "\n")
# 關閉 TXT 錄製；若手動逐行執行時發生例外，可先輸入 sink() 恢復。
sink()
