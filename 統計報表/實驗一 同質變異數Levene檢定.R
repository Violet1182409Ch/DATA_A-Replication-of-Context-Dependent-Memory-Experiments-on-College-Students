# ==============================================================================
# 心理實驗法 期末報告 — 實驗一（環境脈絡依賴記憶）統計分析
# 設計：2 (學習環境: N100 vs. 北館外) x 2 (提取環境: N100 vs. 北館外) 受試者間設計
# 依變項：回憶數量 (滿分 20)
# ==============================================================================

# --- 0. 套件檢查與載入 --------------------------------------------------------
# 若尚未安裝以下套件，請先取消下一行註解並執行安裝：
# install.packages(c("readxl", "car", "emmeans", "effectsize", "dplyr", "ggplot2"))

required_pkgs <- c("readxl", "car", "emmeans", "effectsize", "dplyr", "ggplot2")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(
    "缺少必要套件：", paste(missing_pkgs, collapse = ", "),
    "\n請先執行：install.packages(c(",
    paste0('"', missing_pkgs, '"', collapse = ", "), "))"
  )
}

library(readxl)
library(car)
library(emmeans)
library(effectsize)
library(dplyr)
library(ggplot2)

# 【重要】設定全域對比編碼為效應編碼 (sum-to-zero contrasts)
# 在不平衡設計下，car::Anova(..., type = "III") 必須搭配 contr.sum 才能正確計算主效果
options(contrasts = c("contr.sum", "contr.poly"))

# --- 1. 讀取與整理資料 --------------------------------------------------------
# 請確認 R 的工作目錄 (getwd()) 位於資料檔案所在資料夾，或自行修改路徑
df1 <- read_excel("C:/Users/g0910/Downloads/PsyExp/期末報告資料心實_實驗一實驗二.xlsx", sheet = "實驗一資料")

# 重新命名欄位，避免中文括號與空白在後續公式中造成問題
colnames(df1) <- c("subject", "learn", "test", "recall")

df1 <- df1 %>%
  mutate(
    subject = as.character(subject),
    learn = factor(learn, levels = c(1, 2), labels = c("N100", "Outside")),
    test  = factor(test,  levels = c(1, 2), labels = c("N100", "Outside")),
    recall = as.numeric(recall),
    # 建立輔助欄位（僅供確認樣本與繪圖參考，不放進 ANOVA 模型）
    context = factor(
      ifelse(learn == test, "Same", "Different"),
      levels = c("Same", "Different")
    )
  )

# 檢查資料結構與遺漏值
str(df1)
cat("\n遺漏值數量：\n")
print(colSums(is.na(df1)))

# --- 2. 描述性統計 ------------------------------------------------------------
# 各組樣本數交叉表
cat("\n--- 各組樣本數 (學習環境 x 提取環境) ---\n")
print(table(Learn = df1$learn, Test = df1$test))

# 四個細格 (cell) 的描述性統計
desc_cell <- df1 %>%
  group_by(learn, test) %>%
  summarise(
    n      = n(),
    mean   = mean(recall),
    sd     = sd(recall),
    se     = sd / sqrt(n),
    median = median(recall),
    iqr    = IQR(recall),
    min    = min(recall),
    max    = max(recall),
    .groups = "drop"
  )
cat("\n--- 四組描述性統計 ---\n")
print(desc_cell)

# 邊際描述統計（分別看學習環境、提取環境）
cat("\n--- 學習環境邊際統計 ---\n")
print(df1 %>% group_by(learn) %>% summarise(n = n(), mean = mean(recall), sd = sd(recall)))

cat("\n--- 提取環境邊際統計 ---\n")
print(df1 %>% group_by(test) %>% summarise(n = n(), mean = mean(recall), sd = sd(recall)))

# --- 3. 建立模型與統計假設檢驗 ------------------------------------------------
# 明確指定對比編碼為 contr.sum
model_exp1 <- lm(
  recall ~ learn * test,
  data = df1,
  contrasts = list(learn = contr.sum, test = contr.sum)
)

# (a) 變異數同質性檢定：Levene's test（預設以中位數為中心，較穩健）
cat("\n--- Levene 變異數同質性檢定 ---\n")
print(car::leveneTest(recall ~ learn * test, data = df1, center = median))

# (b) 殘差常態性檢定：Shapiro-Wilk test + Q-Q 圖
cat("\n--- 殘差常態性檢定 (Shapiro-Wilk) ---\n")
print(shapiro.test(residuals(model_exp1)))

# 繪製模型診斷圖（含 Residuals vs Fitted 與 Normal Q-Q）
par(mfrow = c(1, 2))
plot(model_exp1, which = c(1, 2))
par(mfrow = c(1, 1))

# --- 4. 2x2 ANOVA 檢定與效果量 ------------------------------------------------
# (A) Type III SS（不平衡設計之建議報告標準）
anova_type3 <- car::Anova(model_exp1, type = "III")
cat("\n--- 2x2 ANOVA (Type III SS) ---\n")
print(anova_type3)

# 計算效果量：偏 Eta 平方 (Partial Eta-squared) 與 偏 Omega 平方
cat("\n--- 效果量 (Partial Eta-squared, 基於 Type III SS) ---\n")
print(effectsize::eta_squared(anova_type3, partial = TRUE))

cat("\n--- 效果量 (Partial Omega-squared, 基於 Type III SS) ---\n")
print(effectsize::omega_squared(anova_type3, partial = TRUE))

# (B) 對照參考：Type II SS 與 Type I SS
cat("\n--- 對照：Type II SS ---\n")
print(car::Anova(model_exp1, type = "II"))

cat("\n--- 對照：Type I SS (順序 1: learn -> test -> learn:test) ---\n")
print(anova(lm(recall ~ learn * test, data = df1)))

cat("\n--- 對照：Type I SS (順序 2: test -> learn -> test:learn) ---\n")
print(anova(lm(recall ~ test * learn, data = df1)))

# --- 5. 估算邊際平均數 (EMMs) 與單純主效果分析 (Simple Main Effects) ----------
# 未加權邊際平均數 (對應 Type III SS)
emm_cells <- emmeans::emmeans(model_exp1, ~ learn * test)
cat("\n--- 估算邊際平均數 (EMMs) 與 95% 信賴區間 ---\n")
print(emm_cells)

# 單純主效果檢定 1：在各「學習環境」下，比較「提取環境 (N100 vs Outside)」
cat("\n--- 單純主效果：依學習環境分層，比較提取環境 ---\n")
print(emmeans::joint_tests(model_exp1, by = "learn"))
print(pairs(emmeans::emmeans(model_exp1, ~ test | learn), adjust = "bonferroni"))

# 單純主效果檢定 2：在各「提取環境」下，比較「學習環境 (N100 vs Outside)」
cat("\n--- 單純主效果：依提取環境分層，比較學習環境 ---\n")
print(emmeans::joint_tests(model_exp1, by = "test"))
print(pairs(emmeans::emmeans(model_exp1, ~ learn | test), adjust = "bonferroni"))

# --- 6. 視覺化（互動圖與分布圖）-----------------------------------------------
# 互動折線圖 (Mean ± 1 SE)
p_interaction <- ggplot(
  desc_cell,
  aes(x = learn, y = mean, group = test, color = test, shape = test)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3.5) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.08, linewidth = 0.8) +
  labs(
    title = "Experiment 1: Recall by Learning and Test Environment",
    x = "Learning Environment",
    y = "Number of Words Recalled (Mean +/- 1 SE)",
    color = "Test Environment",
    shape = "Test Environment"
  ) +
  coord_cartesian(ylim = c(0, 20)) +
  theme_classic(base_size = 13)

print(p_interaction)

# 盒鬚圖 + 散點圖（觀察各組分布與天花板現象）
p_box <- ggplot(df1, aes(x = learn, y = recall, fill = test)) +
  geom_boxplot(alpha = 0.5, outlier.shape = NA, position = position_dodge(0.8)) +
  geom_jitter(
    aes(color = test),
    position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8),
    alpha = 0.7, size = 1.8
  ) +
  labs(
    title = "Experiment 1: Distribution of Recall Scores",
    x = "Learning Environment",
    y = "Number of Words Recalled",
    fill = "Test Environment",
    color = "Test Environment"
  ) +
  coord_cartesian(ylim = c(0, 20.5)) +
  theme_classic(base_size = 13)

print(p_box)
