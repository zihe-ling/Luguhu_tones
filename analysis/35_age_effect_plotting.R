# Plot 1 年龄的预测效应

library(emmeans)
library(dplyr)
library(ggplot2)
library(ggeffects)

# 拟合一个新模型（保留年龄交互，去掉导致爆炸的教育交互）
m_B_plot <- glmer(
  y ~ env * 调类 + 
    调类 * 年龄_z +      # ★ 把年龄交互加回来
    调类 * 性别 + 
    调类 * 摩梭话_z + 
    教育程度3 + 
    (1 | 姓名) + (1 | 意义),
  data = df_B, family = binomial,
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)

# ============================================================
# 1. 提取各调类的年龄效应斜率和 p 值
# ============================================================
# A 调域的年龄趋势
trend_A <- emtrends(m_A_healthy, ~ 调类, var = "年龄_z") %>%
  as.data.frame() %>%
  mutate(Domain = "A")

# B 调域的年龄趋势
trend_B <- emtrends(m_B_plot, ~ 调类, var = "年龄_z") %>%
  as.data.frame() %>%
  mutate(Domain = "B")

# 合并并生成自定义标签文本
# 1. 提取 A 和 B 的趋势数据并转换为数据框
trend_A <- as.data.frame(emtrends(m_A_healthy, ~ 调类, var = "年龄_z"))
trend_B <- as.data.frame(emtrends(m_B_plot, ~ 调类, var = "年龄_z"))

# 2. 统一找出 p 值所在的列名，并重命名为 p_value
# emmeans 常见的 p 值列名有 "p.value", "p", "Pr(>|z|)" 等
find_p_col <- function(df) {
  # 找名字里包含 "p" 的列（排除 upper/lower 等）
  cols <- grep("^p", names(df), value = TRUE, ignore.case = TRUE)
  if (length(cols) > 0) return(cols[1])
  # 如果没找到，找 "Pr(" 开头的
  cols2 <- grep("^Pr\\(", names(df), value = TRUE)
  if (length(cols2) > 0) return(cols2[1])
  return(NULL)
}

p_col_A <- find_p_col(trend_A)
p_col_B <- find_p_col(trend_B)

# 3. 安全地合并数据并生成标签
anno_data <- bind_rows(
  trend_A %>% mutate(Domain = "A", p_val = if(!is.null(p_col_A)) .data[[p_col_A]] else NA_real_),
  trend_B %>% mutate(Domain = "B", p_val = if(!is.null(p_col_B)) .data[[p_col_B]] else NA_real_)
) %>%
  mutate(
    # 统一调类标签
    调类 = factor(调类, 
                levels = c("A1", "A2", "B1", "B2"),
                labels = c("/H/", "/HL/", "/L/", "/LH/")),
    
    # 如果上面没找到 p 值，这里根据趋势和标准误手动算一个双尾 z 检验的 p 值作为兜底
    p_val = ifelse(is.na(p_val), 
                   2 * pnorm(abs(年龄_z.trend / SE), lower.tail = FALSE), 
                   p_val),
    
    # 生成显著性星号
    Sig = case_when(
      p_val < 0.001 ~ "***",
      p_val < 0.01  ~ "**",
      p_val < 0.05  ~ "*",
      p_val < 0.10  ~ ".",
      TRUE          ~ "NS"
    ),
    # 构造在图中显示的文本 (斜率保留两位小数)
    label = sprintf("Slope = %.2f\n%s", 年龄_z.trend, Sig)
  )

# ============================================================
# 2. 画图（在原有基础上加上文本标注）
# ============================================================
p_combined_annotated <- ggplot() +
  # 底层：个体散点
  geom_jitter(
    data = scatter_data, 
    aes(x = 年龄_z, y = MixingRate),
    width = 0.1, height = 0.02, 
    size = 2, color = "darkred", alpha = 0.4
  ) +
  # 中层：置信带
  geom_ribbon(
    data = pred_all, 
    aes(x = 年龄_z, ymin = conf.low, ymax = conf.high, fill = 调类),
    alpha = 0.2, color = NA
  ) +
  # 顶层：预测曲线
  geom_line(
    data = pred_all, 
    aes(x = 年龄_z, y = predicted, color = 调类),
    linewidth = 1.2
  ) +
  # ★ 新增：添加参数标注文本
  geom_text(
    data = anno_data, 
    aes(x = Inf, y = Inf, label = label), # 吸附到每个格子的右上角
    hjust = 1.1, vjust = 1.2, 
    size = 4, color = "black", fontface = "bold", 
    inherit.aes = FALSE
  ) +
  facet_wrap(~ 调类, ncol = 2) +
  theme_minimal(base_size = 13) +
  labs(
    title = "Effects of Age on Within-Type Mixing Rate Across Tones",
    subtitle = "Lines indicate model-predicted probabilities; points represent raw individual data",
    x = "Age (z-score)",
    y = "Within-Type Mixing Rate",
    color = "Tone",
    fill = "Tone"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40"),
    strip.text = element_text(size = 14, face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

print(p_combined_annotated)

# Plot 2 散点图+逻辑回归拟合线
# 直接用原始 800 条数据画图（以 B 调域为例）
p_raw_binomial <- ggplot(df_B, aes(x = 年龄_z, y = y)) +
  # 用 jitter 把 0 和 1 稍微上下错开，防止重叠成两条直线
  geom_jitter(width = 0.1, height = 0.05, alpha = 0.2, color = "darkred", size = 1) +
  # 画逻辑回归（S型曲线），而不是 lm 直线
  geom_smooth(method = "glm", method.args = list(family = "binomial"), 
              color = "steelblue", fill = "lightblue") +
  facet_wrap(~ 调类) +
  theme_minimal() +
  labs(
    title = "Individual Trial Data and Logistic Fit",
    x = "Age (standardized)",
    y = "Mixing Status (0/1)"
  )
print(p_raw_binomial)

ggsave("C:/Luguhu_tones/data/plots/scatter_age_tone_overall.png", p_combined_annotated, width = 8, height = 5.5, dpi = 300)