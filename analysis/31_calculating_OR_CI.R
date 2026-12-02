library(dplyr)
library(writexl)

# 定义提取函数
extract_or_ci <- function(model, model_name) {
  coef_mat <- summary(model)$coefficients
  data.frame(
    Model = model_name,
    Term = rownames(coef_mat),
    Estimate = round(coef_mat[, "Estimate"], 3),
    SE = round(coef_mat[, "Std. Error"], 3),
    z = round(coef_mat[, "z value"], 3),
    p = round(coef_mat[, "Pr(>|z|)"], 3),
    OR = round(exp(coef_mat[, "Estimate"]), 3),
    OR_CI_lower = round(exp(coef_mat[, "Estimate"] - 1.96 * coef_mat[, "Std. Error"]), 3),
    OR_CI_upper = round(exp(coef_mat[, "Estimate"] + 1.96 * coef_mat[, "Std. Error"]), 3)
  )
}

# 提取 A 和 B 的结果
table_A <- extract_or_ci(m_A_healthy, "A_Domain")
table_B <- extract_or_ci(m_test_interact_B, "B_Domain")

# 合并并导出
final_table <- bind_rows(table_A, table_B)
write_xlsx(
  list("Fixed_Effects" = final_table), 
  path = "C:/Luguhu_tones/data/Final_Models_OR_CI.xlsx"
)