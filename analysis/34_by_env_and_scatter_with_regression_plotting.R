library(ggplot2)
library(dplyr)
library(tidyr)

# ============================================================
# 图 A：先按语法环境，再按调类分面（区分四种声调状态）
# ============================================================
# 将 Combination 拆分为 Tone 和 Env 列
all_props_sep <- all_props %>%
  separate(Combination, into = c("Tone", "Env"), sep = "-", remove = FALSE) %>%
  mutate(
    # ★ 修改这里：加上 labels 参数
    Tone = factor(Tone, 
                  levels = c("H1", "H2", "L1", "L2"),
                  labels = c("/H/", "/HL/", "/L/", "/LH/")),
    Env = factor(Env, levels = c("COP", "EXT"))
  )

# 画图
p_env_tone <- ggplot(filter(all_props_sep, GroupType == "Gender"),
                     aes(x = GroupValue, y = Proportion, fill = Response)) +
  geom_col(width = 0.6, color = "white", linewidth = 0.2) +
  geom_text(
    aes(label = ifelse(Proportion >= 0.05, sprintf("%.2f", Proportion), "")),
    position = position_stack(vjust = 0.5), size = 2.5, color = "black"
  ) +
  scale_fill_manual(values = my_colors, drop = FALSE) +
  scale_x_discrete(expand = expansion(add = 0.4)) + 
  coord_cartesian(ylim = c(0, 1)) +
  facet_grid(Env ~ Tone) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Pronunciation Distribution by Grammatical Environment and Tone Category",
    x = "Gender",
    y = "Proportion",
    fill = "Response Type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(size = 10),
    panel.grid.minor = element_blank(),
    # ★ 因为标签变长了，可以稍微调小分面标题字号防止重叠
    strip.text = element_text(size = 12, face = "bold"),
    strip.background = element_rect(fill = "grey90", color = NA),
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

print(p_env_tone)


# ============================================================
# 图 B：散点图添加回归拟合线和 R²
# ============================================================
# 1. 计算每个调类的 R²
r2_data <- person_rates %>%
  filter(!is.na(WithinRate), !is.na(年龄)) %>%
  group_by(Tone) %>%
  summarise(
    r2 = summary(lm(WithinRate ~ 年龄, na.action = na.omit))$r.squared,
    .groups = "drop"
  ) %>%
  mutate(label = sprintf("R² = %.2f", r2))

# 2. 画图
p_env_tone <- ggplot(filter(all_props_sep, GroupType == "Gender"),
                     aes(x = GroupValue, y = Proportion, fill = Response)) +
  geom_col(width = 0.35, color = "white", linewidth = 0.2) +
  geom_text(
    aes(label = ifelse(Proportion >= 0.05, sprintf("%.2f", Proportion), "")),
    position = position_stack(vjust = 0.5), size = 2.5, color = "black"
  ) +
  scale_fill_manual(values = my_colors, drop = FALSE) +
  # ★ 新增：收紧 X 轴两边的留白，让 F 和 M 靠得更近，减少总宽度
  scale_x_discrete(expand = expansion(add = 0.4)) + 
  coord_cartesian(ylim = c(0, 1)) +
  facet_grid(Env ~ Tone) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Pronunciation Distribution by Grammatical Environment and Tone Category",
    x = "Gender",
    y = "Proportion",
    fill = "Response Type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(size = 10),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 12, face = "bold"),
    strip.background = element_rect(fill = "grey90", color = NA),
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

print(p_env_tone)

# ============================================================
# 保存图片（如需要，取消注释）
# ============================================================
ggsave("C:/Luguhu_tones/data/plots/bar_env_tone.png", p_env_tone, width = 8, height = 6, dpi = 300)
# ggsave("C:/Luguhu_tones/data/scatter_with_lm.png", p_scatter, width = 10, height = 6, dpi = 300)