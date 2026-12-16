# ==============================================================================
# CHƯƠNG 3: DỮ LIỆU VÀ MÔ HÌNH NGHIÊN CỨU
# ==============================================================================

packages <- c("tidyverse", "stargazer", "pROC", "margins", "car", 
              "ResourceSelection", "pscl", "ggplot2", "readxl")

new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

library(tidyverse)
library(stargazer)
library(pROC)
library(margins)
library(car)
library(ResourceSelection)
library(pscl)
library(ggplot2)
library(readxl)

df <- read_excel("K234141677_Data.xlsx")

# 3.4. Xử lý dữ liệu
cols_to_fix <- c("cor", "npl", "casa", "size", "cap", "inf")

df[cols_to_fix] <- lapply(df[cols_to_fix], as.numeric)

# NA
df_clean <- df %>% drop_na(all_of(cols_to_fix))

# Tạo biến phụ thuộc
threshold_75 <- quantile(df_clean$cor, probs = 0.75, na.rm = TRUE)
df_clean$risk_high <- ifelse(df_clean$cor > threshold_75, 1, 0)

# Giá trị ngoại lai
model_temp <- glm(risk_high ~ npl + casa + size + cap + casa:inf, 
                  data = df_clean, family = binomial)
cook_values <- cooks.distance(model_temp)
threshold_cook <- quantile(cook_values, 0.95)
df_final <- df_clean[cook_values < threshold_cook, ]

# Kết quả sau xử lý
cat("Số quan sát ban đầu:", nrow(df_clean), "\n")
cat("Số quan sát sau khi loại outliers:", nrow(df_final), "\n")

# ==============================================================================
# CHƯƠNG 4: KẾT QUẢ NGHIÊN CỨU
# ==============================================================================

# 4.1. Thống kê mô tả
# Bảng thống kê
stargazer(as.data.frame(df_final[, cols_to_fix]), type = "text", 
          title = "Bảng 4.1: Thống kê mô tả các biến nghiên cứu",
          digits = 3,
          summary.stat = c("n", "mean", "sd", "min", "median", "max"))

# Vẽ biểu đồ
library(ggplot2)
install.packages("patchwork")
library(patchwork)

p1 <- ggplot(df_final, aes(x = factor(risk_high), y = npl, fill = factor(risk_high))) +
  geom_boxplot(alpha = 1, outlier.color = "black") +
  scale_fill_manual(values = c("#00B2EE", "#FF6A6A"),
                    labels = c("Rủi ro thấp", "Rủi ro cao")) +
  labs(title = "(a) NPL",
       x = "Nhóm rủi ro",
       y = "Tỷ lệ nợ xấu (NPL)") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.8)
  )

p2 <- ggplot(df_final, aes(x = factor(risk_high), y = casa, fill = factor(risk_high))) +
  geom_boxplot(alpha = 1, outlier.color = "black") +
  scale_fill_manual(values = c("#54FF9F", "#FF6A6A"),
                    labels = c("Rủi ro thấp", "Rủi ro cao")) +
  labs(title = "(b) casa",
       x = "Nhóm rủi ro",
       y = "Tỷ lệ casa (%)") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.8)
  )

p3 <- ggplot(df_final, aes(x = inf, y = casa)) +
  geom_point(color = "#67BF7F", alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", color = "#FF6A6A", linewidth = 1.2, se = TRUE) +
  labs(title = "(c) casa và Lạm phát",
       x = "Lạm phát (%)",
       y = "casa (%)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.8)
  )

final_plot <- (p1 | p2) / p3 +
  plot_layout(heights = c(1, 0.5)) +  
  plot_annotation(
    title = "Hình 4.1: So sánh các biến theo rủi ro tín dụng và mối quan hệ giữa casa và lạm phát",
    theme = theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5)
    )
  )

print(final_plot)

# 4.2. Ma trận tương quan
vars_cor <- df_final[, c("risk_high", "npl", "size", "casa", "cap", "inf")]
cor_matrix <- cor(vars_cor, use = "complete.obs")

stargazer(cor_matrix, type = "text", 
          title = "Bảng 4.2: Ma trận tương quan giữa các biến", 
          digits = 3)

# 4.3. Kết quả hồi quy Logistic
model_final <- glm(risk_high ~ npl + size + casa + cap + casa:inf, 
                   data = df_final, family = binomial)

stargazer(model_final, type = "text",
          title = "Bảng 4.3: Kết quả hồi quy Logistic",
          dep.var.labels = "Rủi ro tín dụng cao",
          covariate.labels = c("npl", "casa", "size", "cap", "casaxinf", "Constant"),
          report = "vcp*",
          star.cutoffs = c(0.1, 0.05, 0.01),
          digits = 3)

# 4.4. Đánh giá mô hình và thảo luận kết quả
# 4.4.1. Tổng thể mô hình
#  VIF
cat("\n--- VIF ---\n")
print(vif(model_final))

#  Likelihood Ratio + McFadden R2
null_model <- glm(risk_high ~ 1, data = df_final, family = binomial)
cat("\n--- Likelihood Ratio Test ---\n")
print(anova(null_model, model_final, test = "Chisq"))
cat("\n--- McFadden R2 ---\n")
print(round(pR2(model_final)["McFadden"], 3))

#  Marginal Effects
cat("\n--- Marginal Effects ---\n")
print(summary(margins(model_final)))

#  Hosmer-Lemeshow
df_final$prob <- predict(model_final, type = "response")
cat("\n--- Hosmer-Lemeshow ---\n")
print(hoslem.test(df_final$risk_high, df_final$prob, g = 10))

# 4.4.3. Khả năng dự báo
# ROC
roc_obj <- roc(df_final$risk_high, df_final$prob)

p4 <- ggroc(roc_obj, color = "#0047AB", linewidth = 1.2) + 
  geom_abline(intercept = 1, slope = 1, linetype = "dashed") +
  labs(title = "Biểu đồ 4.1: ROC",
       subtitle = paste("AUC =", round(auc(roc_obj), 3)),
       x = "Specificity", y = "Sensitivity") +
  theme_minimal()

# Calibration
df_final$Status <- factor(df_final$risk_high, labels = c("Normal", "High Risk"))

p5 <- ggplot(df_final, aes(x = Status, y = prob, fill = Status)) +
  geom_violin(alpha = 0.3) +
  geom_jitter(width = 0.2, alpha = 0.6) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red") +
  labs(title = "Biểu đồ 4.2: Calibration",
       x = "Actual", y = "Predicted Probability") +
  theme_bw() +
  theme(legend.position = "none")

print(p4)
print(p5)

# END