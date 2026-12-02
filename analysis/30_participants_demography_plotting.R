library(ggplot2)
library(dplyr)
library(patchwork) # 用于排版拼图

# 确保性别是因子，并设定统一的配色主题
# 女性用红色，男性用蓝色（与你之前热力图的设定一致）
gender_colors <- c("F" = "#C44E52", "M" = "#4C72B0")
base_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "none" # 因为已经分面了，不需要多余的图例
  )

# 确保 demo_df 里的性别是因子
df_plot <- demo_df %>%
  mutate(
    性别 = factor(性别, levels = c("F", "M")),
    教育程度3 = factor(教育程度3, 
                   levels = c("无", "小学及初中", "高中及以上"))
  )

# ==========================================
# 图 1：年龄分布（连续变量）
# ==========================================
p_age <- ggplot(df_plot, aes(x = 年龄, fill = 性别)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15, 
                 color = "white", alpha = 0.7) +
  geom_density(color = "black", linewidth = 0.8) +
  # 加上底部的散点（地毯图），直观展示每个个体
  geom_rug(alpha = 0.5, length = unit(0.1, "npc")) +
  facet_wrap(~ 性别, ncol = 2, labeller = labeller(性别 = c("F" = "Female", "M" = "Male"))) +
  scale_fill_manual(values = gender_colors) +
  labs(title = "Age",
       x = "Age", y = "Density") +
  base_theme

# ==========================================
# 图 2：摩梭话比重分布（连续变量）
# ==========================================
p_mo <- ggplot(df_plot, aes(x = 摩梭话比重, fill = 性别)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15, 
                 color = "white", alpha = 0.7) +
  geom_density(color = "black", linewidth = 0.8) +
  geom_rug(alpha = 0.5, length = unit(0.1, "npc")) +
  facet_wrap(~ 性别, ncol = 2, labeller = labeller(性别 = c("F" = "Female", "M" = "Male"))) +
  scale_fill_manual(values = gender_colors) +
  # 如果你的摩梭话比重是 0-100 的百分比，可以将 x 轴标签改一下
  labs(title = "Proportion of Narua Use",
       x = "Proportion", y = "Density") +
  base_theme

# ==========================================
# 图 3：教育程度分布（分类变量）
# ==========================================
p_edu <- ggplot(df_plot, aes(x = 教育程度3, fill = 性别)) +
  geom_bar(position = "dodge", color = "white", alpha = 0.8) +
  geom_text(stat = "count", aes(label = after_stat(count)), 
            position = position_dodge(width = 0.9), vjust = -0.5, size = 4) +
  facet_wrap(~ 性别, ncol = 2, labeller = labeller(性别 = c("F" = "Female", "M" = "Male"))) +
  scale_fill_manual(values = gender_colors) +
  scale_x_discrete(labels = c(
    "无" = "No schooling",
    "小学及初中" = "Primary education",
    "高中及以上" = "High school or above"
  )) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) + # 顶部留白防数字被切
  labs(title = "Education",
       x = "Education levels", y = "Number of Participants") +
  base_theme

# ==========================================
# 分别打印三张独立的图
# ==========================================
print(p_age)
print(p_mo)
print(p_edu)

# ==========================================
# 分别保存三张高清图（如需保存，取消下方注释）
# ==========================================
 ggsave("C:/Luguhu_tones/data/plots/dist_age.png", 
        p_age, width = 7, height = 4, dpi = 300)
 
 ggsave("C:/Luguhu_tones/data/plots/dist_mosuo.png", 
        p_mo, width = 7, height = 4, dpi = 300)
 
 ggsave("C:/Luguhu_tones/data/plots/dist_education.png", 
        p_edu, width = 7, height = 4, dpi = 300)