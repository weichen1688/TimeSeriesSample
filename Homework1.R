##############################################################################
# 數量方法與金融應用 第一次作業 ── R 程式碼（含逐行中文註解）
# 使用前請先將 xlsx 檔的兩個工作表分別匯出為
#   air_pollution.csv（SO2 資料）與 iq_gpa.csv（IQ/GPA 資料），
#   放在 R 的工作目錄下。
##############################################################################

library(readxl)
dat <- read_excel("QuanEcon1142_assg1 作業一資料.xlsx")
View(dat)                                          
iq <- read_excel("IQ.xlsx")
View(iq) 
# =====================================================================
# 第一題：迴歸假設條件的殘差分析示範（以 SO2 資料）
# =====================================================================

#dat <- read.csv("SO2.csv", header = TRUE)        # 讀入 SO2 空氣污染資料
fit <- lm(SO2 ~ Temp + Man + Wind + Rain, data = dat)      # 以 Temp, Man, Wind, Rain 四個變數建立多元迴歸模型

# ---- 圖形檢驗（EDA）：一次畫四張殘差診斷圖 ----
par(mfrow = c(2, 2))                                       # 設定畫布為 2×2 排列

# 圖 1：殘差 vs 預測值（檢查同質變異與線性假設）
plot(fitted(fit), resid(fit),                               # x 軸為模型預測值，y 軸為殘差
     pch = 19, col = "steelblue",                           # 實心圓點、藍色
     xlab = "Fitted", ylab = "Residuals",                   # 軸標籤
     main = "Residuals vs Fitted")                          # 圖標題
abline(h = 0, lty = 2, col = "red")                        # 加一條 y=0 的水平虛線作為參考

# 圖 2：常態 QQ 圖（檢查殘差是否近似常態分配）
qqnorm(resid(fit), pch = 19, col = "steelblue")            # 畫 QQ 圖：若殘差常態，點會沿對角線
qqline(resid(fit), col = "red", lwd = 2)                   # 加上理論常態分配的對角參考線

# 圖 3：標準化殘差的直方圖（另一種常態性視覺化）
hist(rstandard(fit),                                        # rstandard() 計算標準化殘差
     breaks = 12, prob = TRUE,                              # 12 個分組，以機率密度為縱軸
     col = "lightblue", main = "Std Residuals", xlab = "")  # 圖標題與軸標籤
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)          # 疊上標準常態密度曲線作為對照

# 圖 4：殘差 vs 觀測順序（檢查殘差是否獨立，有無自相關）
plot(1:nrow(dat), resid(fit),                               # x 軸為觀測序號，y 軸為殘差
     type = "b", pch = 19, col = "steelblue",               # 點線圖（b = both points and lines）
     xlab = "Order", ylab = "Residuals",                    # 軸標籤
     main = "Residuals vs Order")                           # 圖標題
abline(h = 0, lty = 2, col = "red")                        # 水平參考線

# ---- 統計檢定（CDA）----
shapiro.test(resid(fit))                                    # Shapiro-Wilk 常態性檢定（H0：殘差服從常態）

cat("DW =",                                                # 印出 Durbin-Watson 統計量（手動計算）
    sum(diff(resid(fit))^2) / sum(resid(fit)^2),            #   公式：Σ(e_t - e_{t-1})² / Σe_t²
    "\n")                                                   #   d≈2 無自相關，d→0 正自相關，d→4 負自相關

cat("Std Resid > 2:",                                       # 列出標準化殘差絕對值 > 2 的觀測序號
    which(abs(rstandard(fit)) > 2), "\n")                   #   這些是潛在的離群值


# =====================================================================
# 第二題：離群值（Outlier）判斷 ── IQ 與 GPA 資料
# =====================================================================

#iq <- read.csv("IQ.csv", header = TRUE)                 # 讀入 78 位國中生的 IQ/GPA 資料


# =====================================================================
# 第二題：離群值（Outlier）判斷 ── IQ 與 GPA 資料
# =====================================================================

#iq <- read.csv("IQ.csv", header = TRUE)                     # 讀入 78 位國中生的 IQ/GPA 資料

# ---- 方法一：單一變數經驗法則（平均數 ± 2 倍標準差）----
cat("\nGPA outliers (±2SD):",
    which(abs(iq$GPA - mean(iq$GPA)) > 2 * sd(iq$GPA)), "\n")
cat("IQ  outliers (±2SD):",
    which(abs(iq$IQ  - mean(iq$IQ))  > 2 * sd(iq$IQ)),  "\n")

# ---- 方法二：迴歸模型殘差視角（Model-Based）----
fit_iq <- lm(GPA ~ IQ, data = iq)
summary(fit_iq)                                              # R², 係數, p 值

# --- 離群值診斷指標（集中定義，供後續圖形使用）---
outliers_idx <- which(abs(rstandard(fit_iq)) > 2)           # 內部學生化殘差 |r| > 2
out_del      <- which(abs(rstudent(fit_iq))  > 2)           # 外部（刪除）學生化殘差 |t| > 2
lev_idx      <- which(hatvalues(fit_iq) > 3 * length(coef(fit_iq)) / nrow(iq))  # 高槓桿 3(p+1)/n

cat("Std Resid > 2:               ", outliers_idx, "\n")
cat("Studentized Deleted Resid > 2:", out_del,     "\n")
cat("High leverage:               ", lev_idx,      "\n")

# ---- 離群值診斷圖（四張）----
par(mfrow = c(1, 1))                                        # 2×2 畫布配置

# 圖 1：GPA vs IQ 散佈圖 + 迴歸線，同時標記兩種離群值
plot(iq$IQ, iq$GPA,
     pch = 19, col = "steelblue",
     xlab = "IQ", ylab = "GPA",
     ylim = c(min(iq$GPA), max(iq$GPA) * 1.1))              # 上限多留 10% 空間
abline(fit_iq, col = "red", lwd = 2)
text(iq$IQ[outliers_idx], iq$GPA[outliers_idx],
     labels = outliers_idx, pos = 3, col = "darkred", cex = 0.8)
points(iq$IQ[out_del], iq$GPA[out_del],
       pch = 19, col = "red", cex = 1.5)
text(iq$IQ[out_del], iq$GPA[out_del],
     labels = out_del, pos = 4, col = "red")

# 圖 2：學生化刪除殘差 vs 預測值（異質變異 & 離群值）
plot(fitted(fit_iq), rstudent(fit_iq),
     pch = 19, col = "steelblue",
     xlab = "Fitted", ylab = "Studentized Deleted Resid")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2), col = c("red", "gray", "red"))
text(fitted(fit_iq)[out_del], rstudent(fit_iq)[out_del],
     labels = out_del, pos = 4, col = "red")

# 圖 3：QQ 圖（殘差常態性）
qqnorm(rstudent(fit_iq), pch = 19, col = "steelblue",
       main = "Normal Q-Q (Deleted Resid)")
qqline(rstudent(fit_iq), col = "red", lwd = 2)

# 圖 4：Leverage vs 學生化刪除殘差（位置極端性 & 殘差大小）
plot(hatvalues(fit_iq), rstudent(fit_iq),
     pch = 19, col = "steelblue",
     xlab = "Leverage", ylab = "Studentized Deleted Resid")
abline(h = c(-2, 2),                             lty = 2, col = "red")  # 殘差門檻
abline(v = 3 * length(coef(fit_iq)) / nrow(iq), lty = 2, col = "red")  # 槓桿門檻

par(mfrow = c(1, 1))                                        # 還原畫布配置

# ---- 影響力觀測值彙整表 ----
idx <- c(2, 33, 36, 48, 75)

influential_table <- data.frame(
  "觀測值編號"                   = idx,
  "GPA"                          = c(0.00, 0.12, 3.09, 9.49, 0.00),
  "IQ"                           = c(98, 100, 82, 116, 61),
  "預測 GPA"                     = round(fitted(fit_iq)[idx], 3),
  "Studentized Deleted Residual" = round(rstudent(fit_iq)[idx], 3),
  "Leverage"                     = round(hatvalues(fit_iq)[idx], 4),
  "Cook's D"                     = round(cooks.distance(fit_iq)[idx], 4),
  check.names = FALSE
)

knitr::kable(
  influential_table,
  row.names = FALSE,
  align     = c("c", "r", "r", "r", "r", "r", "r"),
  caption   = "影響力觀測值診斷彙整表"
)

# =====================================================================
# 第三題：SO2 空氣污染 ── 尋找最佳迴歸模型
# =====================================================================

#dat <- read.csv("air_pollution.csv", header = TRUE)          # 重新讀入資料（確保乾淨）
n <- nrow(dat)                                               # 樣本數 n = 41

# ---- (a) 散佈圖：各 X 變數與 Y(SO2) 的關係 ----
par(mfrow = c(2, 3))                                        # 畫布 2×3，一次放六張圖
for (v in c("Temp","Man","Pop","Wind","Rain","RainDays")) {  # 逐一對六個解釋變數跑迴圈
  plot(dat[[v]], dat$SO2,                                    #   散佈圖：x=該解釋變數, y=SO2
       pch = 19, col = "steelblue",
       xlab = v, ylab = "SO2")
  abline(lm(SO2 ~ dat[[v]], data = dat),                     #   疊上簡單迴歸線
         col = "red", lwd = 2)
}

sapply(c("Temp","Man","Pop","Wind","Rain","RainDays"),       # 計算各解釋變數與 SO2 的 Pearson 相關係數
       function(v) cor(dat[[v]], dat$SO2))                    #   用來量化線性關聯強度

# ---- (b) 共線性檢查 ----
cor(dat[, c("Temp","Man","Pop","Wind","Rain","RainDays")])   # 六個解釋變數之間的相關矩陣
                                                             #   |r| > 0.7 的變數對有共線性風險

calc_vif <- function(data, xvars)                            # 自訂函數：計算各變數的 VIF
  sapply(xvars, function(y)                                  #   對每個變數 y，以其餘變數做迴歸
    1 / (1 - summary(lm(                                     #   VIF = 1 / (1 - R²)
      as.formula(paste(y, "~",                               #   如果 R² 很高（其他變數能預測 y），
        paste(xvars[xvars != y], collapse = "+"))),           #   VIF 就很大，代表共線性嚴重
      data = data))$r.squared))

calc_vif(dat, c("Temp","Man","Pop","Wind","Rain","RainDays"))# 印出各變數的 VIF（> 5 表示共線性偏高）

# ---- (c) 變數篩選：逐步迴歸 ----
fit_full <- lm(SO2 ~ Temp + Man + Pop + Wind + Rain +        # 全模型：放入所有六個解釋變數
               RainDays, data = dat)
fit_step <- step(fit_full, direction = "both")               # 雙向逐步迴歸（AIC 準則）
                                                             #   每一步比較加入/刪除變數後 AIC 的變化
                                                             #   最終選出 Temp + Man + Pop
summary(fit_step)                                            # 印出最終模型摘要

# ---- (c) 變數篩選：逐步迴歸與最佳子集迴歸 ----

# 1. 建立全模型（放入所有六個解釋變數）
fit_full <- lm(SO2 ~ Temp + Man + Pop + Wind + Rain + RainDays, data = dat)

# =====================================================================
# A. 逐步迴歸 (Stepwise Regression)
# =====================================================================
cat("\n=== 逐步迴歸 (Stepwise Regression) 選擇過程 ===\n")
# 加入 trace = 1 參數，強制 R 印出每一步增加或刪除變數後的 AIC 變化過程
fit_step <- step(fit_full, direction = "both", trace = 1) 

cat("\n[逐步迴歸最終模型摘要]\n")
summary(fit_step)                                            # 印出最終模型摘要


# =====================================================================
# B. 最佳子集迴歸 (Best Subset Selection)
# =====================================================================
# 執行最佳子集需載入 leaps 套件
if (!require(leaps)) install.packages("leaps")
library(leaps)

cat("\n=== 最佳子集迴歸 (Best Subset Selection) 選擇過程 ===\n")
# nvmax = 6 代表最多選入 6 個變數（依據您的全模型變數總數而定）
fit_best_sub <- regsubsets(SO2 ~ Temp + Man + Pop + Wind + Rain + RainDays, 
                           data = dat, nvmax = 6)

# 提取各模型的摘要資訊
sub_summary <- summary(fit_best_sub)

cat("\n[各模型大小的最佳變數組合]\n")
# outmat 會印出一個矩陣，用星號 (*) 標示每個變數數量下入選的變數
print(sub_summary$outmat)

cat("\n[各模型大小的評估指標比較]\n")
# 將 Adjusted R², Mallow's Cp, 以及 BIC 整理成資料表，方便對照決策
eval_metrics <- data.frame(
  Model_Size = 1:6,
  Adj_R2     = round(sub_summary$adjr2, 4),
  Cp         = round(sub_summary$cp, 4),
  BIC        = round(sub_summary$bic, 4)
)
print(eval_metrics)

# =====================================================================
# 針對最佳子集迴歸的結果進行殘差檢定
# =====================================================================

# 1. 依據最佳子集評估結果，手動以 lm() 建立最終模型
fit_final_best <- lm(SO2 ~ Temp + Man + Pop, data = dat)

# 2. 印出最終模型摘要，確認係數與模型狀態
summary(fit_final_best)

# 3. 對這個真正的 lm 物件提取殘差，並執行 Shapiro-Wilk 常態性檢定
cat("\n[最終模型殘差的 Shapiro-Wilk 常態性檢定]\n")
shapiro.test(resid(fit_final_best))


# ---- 常態性檢定 ----
cat("\n[殘差 Shapiro-Wilk 常態性檢定]\n")
shapiro.test(resid(fit_final_best))

# ---- QQ 圖 ----
qqnorm(rstudent(fit_final_best),
       pch = 19, col = "steelblue",
       main = "Normal Q-Q (Studentized Deleted Resid)")
qqline(rstudent(fit_final_best), col = "red", lwd = 2)

# ---- 殘差對配適值散佈圖（檢查異質變異）----
plot(fitted(fit_final_best), rstudent(fit_final_best),
     pch = 19, col = "steelblue",
     xlab = "Fitted Values", ylab = "Studentized Deleted Resid",
     main = "Residuals vs Fitted")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2), col = c("red", "gray", "red"))

out_del <- which(abs(rstudent(fit_final_best)) > 2)          # 標記離群值
text(fitted(fit_final_best)[out_del], rstudent(fit_final_best)[out_del],
     labels = out_del, pos = 4, col = "red", cex = 0.8)

# ---- Durbin-Watson 檢定（自我相關）----
library(lmtest)
cat("\n[Durbin-Watson 自我相關檢定]\n")
print(dwtest(fit_final_best))

# ---- Breusch-Pagan 檢定（異質變異）----
cat("\n[Breusch-Pagan 異質變異檢定]\n")
print(bptest(fit_final_best))

# ---- 影響力觀測值彙整表 ----
n   <- nrow(dat)
p1  <- length(coef(fit_final_best))                          # p+1（含截距）
lev_threshold <- 3 * p1 / n                                  # 高槓桿門檻 3(p+1)/n

idx_diag <- sort(unique(c(
  which(abs(rstudent(fit_final_best)) > 2),                  # 外部學生化殘差
  which(hatvalues(fit_final_best) > lev_threshold),          # 高槓桿
  which(cooks.distance(fit_final_best) > 4 / n)              # Cook's D > 4/n
)))

diag_table <- data.frame(
  "觀測值編號"                   = idx_diag,
  "Studentized Deleted Residual" = round(rstudent(fit_final_best)[idx_diag], 3),
  "Leverage"                     = round(hatvalues(fit_final_best)[idx_diag], 4),
  "Cook's D"                     = round(cooks.distance(fit_final_best)[idx_diag], 4),
  check.names = FALSE
)

cat("\n[影響力觀測值診斷彙整（任一指標超標）]\n")
knitr::kable(
  diag_table,
  row.names = FALSE,
  align     = c("c", "r", "r", "r"),
  caption   = "影響力觀測值診斷彙整表"
)

# ======================================================
# 全變數 Log 模型診斷：log(SO2) ~ log(Temp) + log(Man) + log(Pop)
# ======================================================

# 1. 建立全變數 log 模型
fit_log <- lm(log(SO2) ~ log(Temp) + log(Man) + log(Pop), data = dat)

# 2. 模型摘要
summary(fit_log)

# ---- 常態性檢定 ----
cat("\n[殘差 Shapiro-Wilk 常態性檢定]\n")
shapiro.test(resid(fit_log))

# ---- QQ 圖 ----
qqnorm(rstudent(fit_log),
       pch = 19, col = "steelblue",
       main = "Normal Q-Q (Studentized Deleted Resid) — Log Model")
qqline(rstudent(fit_log), col = "red", lwd = 2)

# ---- 殘差對配適值散佈圖（檢查異質變異）----
out_del_log <- which(abs(rstudent(fit_log)) > 2)             # 外部學生化殘差 |t| > 2

plot(fitted(fit_log), rstudent(fit_log),
     pch = 19, col = "steelblue",
     xlab = "Fitted Values (log scale)", ylab = "Studentized Deleted Resid",
     main = "Residuals vs Fitted — Log Model")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2), col = c("red", "gray", "red"))
text(fitted(fit_log)[out_del_log], rstudent(fit_log)[out_del_log],
     labels = out_del_log, pos = 4, col = "red", cex = 0.8)

# ---- Durbin-Watson 檢定（自我相關）----
library(lmtest)
cat("\n[Durbin-Watson 自我相關檢定]\n")
print(dwtest(fit_log))

# ---- Breusch-Pagan 檢定（異質變異）----
cat("\n[Breusch-Pagan 異質變異檢定]\n")
print(bptest(fit_log))

# ---- 影響力觀測值彙整表 ----
n_log  <- nrow(dat)
p1_log <- length(coef(fit_log))                              # p+1（含截距）
lev_threshold_log <- 3 * p1_log / n_log                     # 高槓桿門檻 3(p+1)/n

idx_diag_log <- sort(unique(c(
  which(abs(rstudent(fit_log))   > 2),                       # 外部學生化殘差
  which(hatvalues(fit_log)       > lev_threshold_log),       # 高槓桿
  which(cooks.distance(fit_log)  > 4 / n_log)                # Cook's D > 4/n
)))

diag_table_log <- data.frame(
  "觀測值編號"                   = idx_diag_log,
  "Studentized Deleted Residual" = round(rstudent(fit_log)[idx_diag_log],        3),
  "Leverage"                     = round(hatvalues(fit_log)[idx_diag_log],        4),
  "Cook's D"                     = round(cooks.distance(fit_log)[idx_diag_log],   4),
  check.names = FALSE
)

cat("\n[影響力觀測值診斷彙整（任一指標超標）]\n")
knitr::kable(
  diag_table_log,
  row.names = FALSE,
  align     = c("c", "r", "r", "r"),
  caption   = "影響力觀測值診斷彙整表（Log 模型）"
)

# ======================================================
# 方案 C：正規化迴歸 — Ridge Regression
# 目的：縮小 Man 與 Pop 高度共線性造成的係數不穩定
# ======================================================

library(glmnet)
library(lmtest)

# 1. 準備矩陣資料（所有變數取 log）
x <- as.matrix(log(dat[, c("Temp", "Man", "Pop")]))
y <- log(dat$SO2)

# 2. 透過交叉驗證尋找最佳 Lambda（alpha=0 為 Ridge）
set.seed(123)
ridge_cv   <- cv.glmnet(x, y, alpha = 0)
plot(ridge_cv)                                               # CV 誤差 vs log(λ)

# 3. 提取最佳 Lambda（1-SE 準則）
best_lambda <- ridge_cv$lambda.1se
cat("最佳 λ (lambda.1se):", best_lambda, "\n")

# 4. 使用最佳 Lambda 訓練最終模型
final_ridge <- glmnet(x, y, alpha = 0, lambda = best_lambda)

# 5. 查看係數
cat("\n[Ridge 係數]\n")
print(coef(final_ridge))

# ======================================================
# 殘差診斷
# ======================================================
y_hat        <- as.vector(predict(final_ridge, newx = x))
resid_ridge  <- y - y_hat

# ---- Shapiro-Wilk 常態性檢定 ----
cat("\n[殘差 Shapiro-Wilk 常態性檢定]\n")
print(shapiro.test(resid_ridge))

# ---- Durbin-Watson 自我相關檢定（需轉為 lm 物件）----
fit_ols <- lm(log(SO2) ~ log(Temp) + log(Man) + log(Pop), data = dat)
cat("\n[Durbin-Watson 自我相關檢定]\n")
print(dwtest(fit_ols))

# ---- Breusch-Pagan 異質變異檢定 ----
cat("\n[Breusch-Pagan 異質變異檢定]\n")
print(bptest(fit_ols))

# ---- 殘差診斷圖（2 張）----
par(mfrow = c(1, 1))

# QQ 圖
qqnorm(resid_ridge, pch = 19, col = "steelblue",
       main = "Normal Q-Q — Ridge Residuals (Log)")
qqline(resid_ridge, col = "red", lwd = 2)

# 殘差 vs 配適值
plot(y_hat, resid_ridge,
     pch = 19, col = "steelblue",
     xlab = "Fitted Values (log scale)", ylab = "Residuals",
     main = "Residuals vs Fitted — Ridge (Log)")
abline(h = 0, lty = 1, col = "gray")
abline(h = c(-2, 2) * sd(resid_ridge), lty = 2, col = "red")

par(mfrow = c(1, 1))

