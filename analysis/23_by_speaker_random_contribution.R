# 1. 提取完整的方差协方差矩阵
var_comp <- VarCorr(m_A_healthy)

# 2. 提取 by-姓名 的方差总和（对角线元素之和）
# 这代表了被试带来的总随机方差
var_name_total <- sum(diag(var_comp$姓名))

# 3. 提取 by-意义 的方差总和
var_item_total <- sum(diag(var_comp$意义))

# 4. 二项分布残差方差
var_residual <- (pi^2) / 3

# 5. 计算各类占总方差的比例
total_var <- var_name_total + var_item_total + var_residual

cat("=== 随机效应方差贡献度分解 ===\n")
cat("by-姓名 方差总和:", round(var_name_total, 3), 
    "，占总方差比例:", round(var_name_total / total_var * 100, 1), "%\n")
cat("by-意义 方差总和:", round(var_item_total, 3), 
    "，占总方差比例:", round(var_item_total / total_var * 100, 1), "%\n")
cat("固定残差方差:", round(var_residual, 3), 
    "，占总方差比例:", round(var_residual / total_var * 100, 1), "%\n")