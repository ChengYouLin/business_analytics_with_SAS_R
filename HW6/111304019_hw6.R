# 1131_商業分析_HW6
# 111304019_統計三_林承佑


#載入套件
library(tidyverse)

# 定義 analyze_ab_test 函數
analyze_ab_test <- function(control_data, treatment_data, alpha = 0.05) {
  
  # 計算 Control 組的轉換率和樣本數
  control_converted <- sum(control_data$converted)
  control_total <- nrow(control_data)
  control_rate <- control_converted / control_total
  
  # 計算 Treatment 組的轉換率和樣本數
  treatment_converted <- sum(treatment_data$converted)
  treatment_total <- nrow(treatment_data)
  treatment_rate <- treatment_converted / treatment_total
  
  # 計算合併比例（Pooled Proportion）
  pooled_rate <- (control_converted + treatment_converted) / (control_total + treatment_total)
  
  # 計算標準誤差（Standard Error）
  pooled_se <- sqrt(pooled_rate * (1 - pooled_rate) * ((1 / control_total) + (1 / treatment_total)))
  
  # 計算 z 分數
  z_score <- (treatment_rate - control_rate) / pooled_se
  
  # 計算 P-value 雙尾
  p_value <- 2 * (1 - pnorm(abs(z_score))) 
  
  # 是否顯著
  significant <- ifelse(p_value < alpha, "Yes", "No")
  
  # 輸出結果
  result <- list(
    control_rate = control_rate,
    treatment_rate = treatment_rate,
    p_value = p_value,
    significant = significant
  )
  print("========================================")
  print("==============A / B Test================") 
  print(paste("Control group conversion rate:", round(control_rate, 4)))
  print(paste("Treatment group conversion rate:", round(treatment_rate, 4)))
  print(paste("Pooled conversion rate:", round(pooled_rate, 4)))
  print(paste("Standard Error:", round(pooled_se, 4)))
  print(paste("Z-score:", round(z_score, 4)))
  print(paste("P-value:", round(p_value, 4)))
  print("========================================")
  
  return(result)
}

# 讀取資料
data <- read.csv("ecommerce.csv")

# 分離資料為 Control 和 Treatment
control_data <- data %>% filter(group == "control")
treatment_data <- data %>% filter(group == "treatment")

# 呼叫函數進行分析
result <- analyze_ab_test(control_data, treatment_data, alpha = 0.05)

# 顯示結果
cat("Control group conversion rate:", result$control_rate, "\n")
cat("Treatment group conversion rate:", result$treatment_rate, "\n")
cat("P-value:", result$p_value, "\n")
cat("Is there a significant difference? ", result$significant, "\n")

# 給出決策建議
if (result$significant == "Yes" && result$treatment_rate > result$control_rate) {
  cat("Recommendation: Use the new webpage.\n")
} else {
  cat("Recommendation: Keep the old webpage.\n")
}

