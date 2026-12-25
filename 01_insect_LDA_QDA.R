# ============================================================================
# 案例一：昆蟲物種判別（LDA；附 QDA 對照）
# PPTX 新版：第 3、7–22、29–30、56–64、68 頁；昆蟲主例第 57–64 頁。
# 本程式單檔即可執行，不需要 source() 外部副程式。
# 先將本 R 檔與 insect.csv 放在同一工作目錄；執行前確認 getwd()。
# 套件：MASS（未安裝請先執行 install.packages("MASS")）。
# ============================================================================

# 程式註解及分頁依「ML_week2r (1).pptx」實際投影片順序（共 82 頁）修訂。
# 重要：每個程式都自行輸出完整主控台分析 TXT；執行結果以 R 為準。

# 【01｜PPT 第 3、56–58 頁】資料結構、物種比例與各組特徵摘要
if (!requireNamespace("MASS", quietly = TRUE)) {
  stop("找不到 MASS 套件；請先執行 install.packages('MASS')。")
}

file_candidates <- "C:/Users/USER/Downloads/ML Week6/lda-qda-svm/insect.csv"
input_file <- file_candidates[file.exists(file_candidates)][1]
if (!file.exists(input_file)) stop("找不到 insect.csv 或 insect(1).csv；請確認工作目錄。")
output_dir <- file.path("results", "insect_LDA_QDA")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 將 cat()、print()、str() 與模型摘要完整同步寫入同一份 TXT。
# 此 TXT 由 R 真正執行時產生，圖檔與 CSV 另行輸出。
log_path <- file.path(output_dir, "00_完整分析結果_R.txt")
sink(log_path, split = TRUE)
cat("===========================================================\n")
cat("PPTX：ML_week2r (1).pptx，82 頁；腳本：", "01_insect_LDA_QDA.R", "\n", sep="")
cat("執行時間：", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
cat("資料檔：", input_file, " | 結果目錄：", output_dir, "\n")
cat("===========================================================\n")

insect <- read.csv(input_file, stringsAsFactors = FALSE)
features <- c("joint1", "joint2", "aedeagus")
needed <- c("species", features)
if (!all(needed %in% names(insect))) stop("資料缺少欄位：", paste(setdiff(needed, names(insect)), collapse = ", "))
insect <- insect[, needed, drop = FALSE]
insect$species <- factor(insect$species, levels = c("a", "b"))
if (anyNA(insect)) stop("資料含 NA 或未知物種；請先檢查資料。")
if (!all(vapply(insect[features], is.numeric, logical(1)))) stop("三個特徵必須是數值型。")
if (any(table(insect$species) < 5)) stop("每類至少需要 5 筆資料才能進行本教學。")

cat("\n=== 昆蟲資料：維度、結構、類別數 ===\n")
print(dim(insect)); str(insect); print(table(insect$species))
cat("\n=== 各物種平均數 ===\n")
group_means <- aggregate(insect[features], list(species = insect$species), mean)
print(group_means)
write.csv(group_means, file.path(output_dir, "group_means.csv"), row.names = FALSE)

# 【02｜PPT 第 8、18–20、58 頁】二變量散布、組間與組內差異
png(file.path(output_dir, "01_insect_pairs.png"), width = 1300, height = 1100, res = 150)
pairs(insect[features], col = c("#236C9C", "#D58B32")[as.integer(insect$species)],
      pch = 19, main = "Insect: Pairwise Feature Plots")
legend("topright", legend = levels(insect$species),
       col = c("#236C9C", "#D58B32"), pch = 19, bty = "n")
dev.off()

# 【03｜PPT 第 7、12–17、59 頁】常態同質假設、相等先驗及 Fisher LD1
# X | species=k ~ N_p(mu_k, Sigma)；兩群使用相同 Sigma。
# 兩類問題只有一條 Fisher 區別軸 LD1。
prior_equal <- c(0.5, 0.5)  # 順序依 species levels：a、b
formula_i <- species ~ joint1 + joint2 + aedeagus
fit_lda <- MASS::lda(formula_i, data = insect, prior = prior_equal)

cat("\n=== LDA 模型摘要 ===\n")
print(fit_lda)
cat("\n先驗機率：\n"); print(fit_lda$prior)
cat("\n各群平均：\n"); print(fit_lda$means)
cat("\nFisher 區別軸係數（請勿與各群分類分數係數混淆）：\n")
print(fit_lda$scaling)

png(file.path(output_dir, "02_insect_LD1.png"), width = 1200, height = 850, res = 150)
plot(fit_lda, dimen = 1, main = "Insect LDA: Fisher Discriminant (LD1)")
dev.off()

# 【04｜PPT 第 11、17、61 頁】LDA 線性區別分數，與 Fisher LD1 係數區分
# delta_k(x) = mu_k' Sigma^{-1} x - 1/2 mu_k' Sigma^{-1} mu_k + log(pi_k)
# 先以組內樣本共變異數計算 pooled Sigma，再求精確係數。
classes <- levels(insect$species)
counts <- as.integer(table(insect$species))
class_cov <- lapply(classes, function(z) cov(insect[insect$species == z, features, drop = FALSE]))
pooled_Sigma <- Reduce(`+`, Map(function(s, n) (n - 1) * s, class_cov, counts)) /
  (nrow(insect) - length(classes))
Sigma_inverse <- solve(pooled_Sigma)
class_mu <- t(sapply(classes, function(z) colMeans(insect[insect$species == z, features, drop = FALSE])))
rownames(class_mu) <- classes
coef_mat <- t(sapply(seq_along(classes), function(k) as.vector(Sigma_inverse %*% class_mu[k, ])))
colnames(coef_mat) <- features
rownames(coef_mat) <- classes
intercepts <- vapply(seq_along(classes), function(k) {
  -0.5 * as.numeric(t(class_mu[k, ]) %*% Sigma_inverse %*% class_mu[k, ])
}, numeric(1))

coefficients_table <- data.frame(species = classes, intercept = intercepts,
                                 coef_mat, check.names = FALSE)
cat("\n=== 投影片分類分數係數（保留精度，只在輸出時四捨五入）===\n")
print(coefficients_table, digits = 9, row.names = FALSE)
write.csv(coefficients_table, file.path(output_dir, "lda_linear_score_coefficients.csv"), row.names = FALSE)

# 【05｜PPT 第 60–61、64、68 頁】新昆蟲分類：x=(194,124,49)，完整精度後驗
new_insect <- data.frame(joint1 = 194, joint2 = 124, aedeagus = 49)
new_result <- predict(fit_lda, newdata = new_insect)
new_x <- as.numeric(unlist(new_insect[1, features, drop = FALSE]))
raw_scores <- as.vector(coef_mat %*% new_x + intercepts)
linear_scores <- raw_scores + log(prior_equal)
# 以 log-sum-exp 作數值穩定化，得到 P(species=k | X=x)
scaled_exp <- exp(linear_scores - max(linear_scores))
posterior_manual <- scaled_exp / sum(scaled_exp)

cat("\n=== 新昆蟲 x=(194,124,49) ===\n")
cat("手動計算 LDA 分數：\n"); print(setNames(linear_scores, classes), digits = 10)
cat("手動計算事後機率：\n"); print(setNames(posterior_manual, classes), digits = 8)
cat("MASS::predict 的事後機率：\n"); print(new_result$posterior)
cat("預測物種：", as.character(new_result$class), "\n")
if (!isTRUE(all.equal(as.numeric(new_result$posterior[1, classes]),
                      as.numeric(posterior_manual), tolerance = 1e-6))) {
  warning("手動事後機率與 MASS::predict 結果有差異，請檢查係數。")
}
new_summary <- data.frame(species = classes, lda_score = linear_scores,
                          posterior_manual = posterior_manual,
                          posterior_MASS = as.numeric(new_result$posterior[1, classes]))
write.csv(new_summary, file.path(output_dir, "new_insect_LDA_scores.csv"), row.names = FALSE)

# 延伸練習：只將 joint1 由 194 改為 190，觀察 posterior 變化。
new_insect_alt <- transform(new_insect, joint1 = 190)
cat("\n=== 延伸練習：joint1=190 的後驗機率 ===\n")
print(predict(fit_lda, newdata = new_insect_alt)$posterior)

# 【06｜PPT 第 21–22、29–30、62–63 頁】LDA/QDA 訓練與 LOOCV 比較
train_lda <- predict(fit_lda, newdata = insect)$class
cv_lda <- MASS::lda(formula_i, data = insect, prior = prior_equal, CV = TRUE)

# 課堂比較 QDA（不同物種允許不同共變異數矩陣）。
fit_qda <- MASS::qda(formula_i, data = insect, prior = prior_equal)
train_qda <- predict(fit_qda, newdata = insect)$class
cv_qda <- MASS::qda(formula_i, data = insect, prior = prior_equal, CV = TRUE)

# 本教材規定混淆矩陣：列 = Pred、欄 = True。
confusion <- function(pred, truth) {
  table(Pred = factor(pred, levels = classes), True = factor(truth, levels = classes))
}
score <- function(pred, truth) {
  m <- confusion(pred, truth)
  recall <- diag(m) / colSums(m)
  c(accuracy = sum(diag(m)) / sum(m), balanced_accuracy = mean(recall),
    error_rate = 1 - sum(diag(m)) / sum(m), correct = sum(diag(m)), n = sum(m))
}

result_list <- list(
  LDA_Training = train_lda, LDA_LOOCV = cv_lda$class,
  QDA_Training = train_qda, QDA_LOOCV = cv_qda$class
)
cat("\n=== 混淆矩陣（列 = 預測 Pred，欄 = 真實 True）===\n")
for (nm in names(result_list)) {
  cat("\n", nm, "\n", sep = ""); print(confusion(result_list[[nm]], insect$species))
  print(round(score(result_list[[nm]], insect$species), 4))
  write.csv(as.data.frame.matrix(confusion(result_list[[nm]], insect$species)),
            file.path(output_dir, paste0(nm, "_confusion.csv")))
}
metrics <- as.data.frame(do.call(rbind, lapply(result_list, score, truth = insect$species)))
metrics$method <- rownames(metrics)
metrics <- metrics[, c("method", "accuracy", "balanced_accuracy", "error_rate", "correct", "n")]
rownames(metrics) <- NULL
cat("\n=== 總結：訓練準確率 vs. 留一法評估 ===\n"); print(metrics, row.names = FALSE)
write.csv(metrics, file.path(output_dir, "insect_LDA_QDA_metrics.csv"), row.names = FALSE)
write.csv(data.frame(row_id = seq_len(nrow(insect)), true = insect$species,
                     lda_train = train_lda, lda_loocv = cv_lda$class,
                     qda_train = train_qda, qda_loocv = cv_qda$class),
          file.path(output_dir, "insect_predictions.csv"), row.names = FALSE)


# 【新增圖｜PPT 第 17、22、58–63 頁】LDA/QDA 的分類區域（3 維模型之 2 維切片）
# 提醒：此區域固定 aedeagus=49；實際模型仍使用三個特徵。
# 因為散點本身 aedeagus 不相等，圖上的點與顏色不宜視為完整三維決策面。
plot_boundary <- function(model, model_name, filename) {
  xseq <- seq(min(insect$joint1) - 7, max(insect$joint1) + 7, length.out = 180)
  yseq <- seq(min(insect$joint2) - 7, max(insect$joint2) + 7, length.out = 180)
  grd <- expand.grid(joint1 = xseq, joint2 = yseq)
  grd$aedeagus <- 49
  z <- matrix(as.integer(predict(model, newdata = grd)$class),
              nrow = length(xseq), ncol = length(yseq))
  png(file.path(output_dir, filename), width = 1250, height = 1000, res = 145)
  image(xseq, yseq, z, breaks = c(0.5, 1.5, 2.5),
        col = c("#d9ecf3", "#fae7d4"), xlab = "joint1", ylab = "joint2",
        main = paste0("Insect ", model_name, " classification slice (aedeagus=49)"))
  contour(xseq, yseq, z, levels = 1.5, add = TRUE, drawlabels = FALSE, lwd = 2)
  points(insect$joint1, insect$joint2,
         col = c("#236C9C", "#D58B32")[as.integer(insect$species)], pch = 19)
  points(194, 124, pch = 8, cex = 1.9, lwd = 2)
  legend("topright", c("species a", "species b", "new insect"),
         col = c("#236C9C", "#D58B32", "black"), pch = c(19, 19, 8), bty = "n")
  mtext("Slice only: all three variables enter the fitted model.", side = 1, line = 4, cex = 0.78)
  dev.off()
}
plot_boundary(fit_lda, "LDA", "03_insect_LDA_decision_slice.png")
plot_boundary(fit_qda, "QDA", "04_insect_QDA_decision_slice.png")
cat("\n兩張決策區域圖已輸出。\n")

# 【07｜PPT 第 63–64、82 頁】模型存檔、結果整理及重現資訊
# 訓練準確率無法視為未知樣本的預測能力；n=20 時 LOOCV 也有抽樣不確定性。
# LDA/QDA 的後驗機率建立在常態模型與先驗機率假設上。
saveRDS(list(LDA = fit_lda, QDA = fit_qda, feature_names = features,
             factor_levels = classes), file.path(output_dir, "insect_LDA_QDA_models.rds"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))

cat("\n=== sessionInfo（供檢查 R 與套件版本）===\n")
print(sessionInfo())
cat("\n=== 本程式產生的輸出檔案清單 ===\n")
print(sort(list.files(output_dir, full.names = FALSE)))
cat("\n【判讀提醒】原始輸出、混淆矩陣、CV 與測試集結果具有不同意義；詳見各節註解。\n")
cat("\n完成。輸出目錄：", normalizePath(output_dir), "\n")
# 關閉 TXT 錄製；若手動逐行執行時發生例外，可先輸入 sink() 恢復。
sink()

