library(dplyr)
library(tidyr)
library(ggplot2)
library(purrr)
library(tibble)

# ============================================================
# 0. 准备绘图数据（英文标签、H/L 调域）
# ============================================================
demo_plot_df <- demo_df %>%
  mutate(
    Gender = factor(性别, levels = c("F", "M"), labels = c("Female", "Male")),
    Education = case_when(
      教育程度 %in% c("无", "未上学", "没上过学") ~ "No schooling",
      教育程度 %in% c("小学", "初中")             ~ "Primary education",
      TRUE                                        ~ "High school or above"
    ),
    Education = factor(Education, 
                       levels = c("No schooling", "Primary education", "High school or above"))
  ) %>%
  select(姓名, Gender, Education, 年龄)

df_plot_full <- raw_df %>%
  left_join(demo_plot_df, by = "姓名") %>%
  mutate(调域 = ifelse(grepl("^A", 调类), "H", "L"))

# ============================================================
# 1. 统计函数：计算 8 个组合下四类读音的比例
# ============================================================
stat_specs <- tribble(
  ~调类, ~环境, ~本调类, ~相邻调类, ~判断列,      ~跨调列,
  "A1",  "COP", "A1",   "A2",     "COP_A1toA2", "COP_AtoB",
  "A2",  "COP", "A2",   "A1",     "COP_A2toA1", "COP_AtoB",
  "B1",  "COP", "B1",   "B2",     "COP_B1toB2", "COP_BtoA",
  "B2",  "COP", "B2",   "B1",     "COP_B2toB1", "COP_BtoA",
  "A1",  "EXT", "A1",   "A2",     "EXT_A1toA2", "EXT_AtoB",
  "A2",  "EXT", "A2",   "A1",     "EXT_A2toA1", "EXT_AtoB",
  "B1",  "EXT", "B1",   "B2",     "EXT_B1toB2", "EXT_BtoA",
  "B2",  "EXT", "B2",   "B1",     "EXT_B2toB1", "EXT_BtoA"
)

calc_props <- function(data, tone, env, judge_col, cross_col) {
  raw_col <- if (env == "COP") "COP" else "EXT"
  
  # 组合名称：A→H, B→L
  comb_name <- gsub("^A", "H", paste0(tone, "-", env))
  comb_name <- gsub("^B", "L", comb_name)
  domain_label <- ifelse(grepl("^A", tone), "H", "L")
  
  sub <- data %>%
    filter(调类 == tone, !is.na(.data[[raw_col]])) %>%
    mutate(
      # ★ 修改点 1：直接生成新的英文标签
      Response = case_when(
        env == "EXT" & !is.na(EXT_iso) & EXT_iso == 1 ~ "No spreading",
        !is.na(.data[[cross_col]]) & .data[[cross_col]] == 1 ~ "Opposite Type",
        !is.na(.data[[judge_col]]) & .data[[judge_col]] == 1 ~ "Within-Type",
        TRUE ~ "Regular"
      )
    )
  
  all_types <- c("Regular", "Within-Type", "Opposite Type", "No spreading")
  
  # 按性别分组
  res_gender <- sub %>%
    group_by(Gender, Response) %>%
    summarise(n = n(), .groups = "drop") %>%
    complete(Gender, Response = all_types, fill = list(n = 0)) %>%
    group_by(Gender) %>%
    mutate(Proportion = n / sum(n)) %>%
    ungroup() %>%
    mutate(GroupType = "Gender", GroupValue = Gender)
  
  # 按教育程度分组
  res_edu <- sub %>%
    group_by(Education, Response) %>%
    summarise(n = n(), .groups = "drop") %>%
    complete(Education, Response = all_types, fill = list(n = 0)) %>%
    group_by(Education) %>%
    mutate(Proportion = n / sum(n)) %>%
    ungroup() %>%
    mutate(GroupType = "Education", GroupValue = Education)
  
  bind_rows(res_gender, res_edu) %>%
    mutate(Combination = comb_name, Domain = domain_label)
}

all_props <- pmap_dfr(
  list(stat_specs$调类, stat_specs$环境, stat_specs$判断列, stat_specs$跨调列),
  function(tone, env, judge, cross) {
    calc_props(df_plot_full, tone, env, judge, cross)
  }
)

# 统一响应类型和组合顺序
all_props <- all_props %>%
  mutate(
    Response = factor(Response, levels = c("Regular", "Within-Type", "Opposite Type", "No spreading")),
    Combination = factor(Combination, levels = c("H1-COP", "H2-COP", "H1-EXT", "H2-EXT",
                                                 "L1-COP", "L2-COP", "L1-EXT", "L2-EXT"))
  )

# ★ 修改点 1：更新颜色映射名称
my_colors <- c("Regular" = "#4C72B0", 
               "Within-Type" = "#DD8452",
               "Opposite Type" = "#55A868", 
               "No spreading" = "#CCB974")

# ============================================================
# 2. 图 1：分性别图（4 图幅：Gender × H/L）
# ============================================================
p_gender <- ggplot(
  filter(all_props, GroupType == "Gender"),
  aes(x = Combination, y = Proportion, fill = Response)
) +
  geom_col(width = 0.7, color = "white", linewidth = 0.2) +
  geom_text(
    aes(label = ifelse(Proportion >= 0.05, sprintf("%.2f", Proportion), "")),
    position = position_stack(vjust = 0.5), size = 2.5, color = "black"
  ) +
  scale_fill_manual(values = my_colors, drop = FALSE) +
  coord_cartesian(ylim = c(0, 1)) +
  facet_wrap(~ Domain + GroupValue, ncol = 2, scales = "free_x") +
  theme_minimal(base_size = 12) +
  labs(
    title = "Pronunciation Distribution by Tone-Environment Combination and Gender",
    x = "Tone-Environment Combination (H = H-class, L = L-class)",
    y = "Proportion",
    fill = "Response Type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 11, face = "bold")
  )

print(p_gender)

# ============================================================
# 3. 图 2：分教育程度图（6 图幅：Education × H/L）
# ============================================================
p_edu <- ggplot(
  filter(all_props, GroupType == "Education"),
  aes(x = Combination, y = Proportion, fill = Response)
) +
  geom_col(width = 0.7, color = "white", linewidth = 0.2) +
  geom_text(
    aes(label = ifelse(Proportion >= 0.05, sprintf("%.2f", Proportion), "")),
    position = position_stack(vjust = 0.5), size = 2, color = "black"
  ) +
  scale_fill_manual(values = my_colors, drop = FALSE) +
  coord_cartesian(ylim = c(0, 1)) +
  facet_wrap(~ Domain + GroupValue, ncol = 3, scales = "free_x") +
  theme_minimal(base_size = 12) +
  labs(
    title = "Pronunciation Distribution by Tone-Environment Combination and Educational Attainment",
    x = "Tone-Environment Combination (H = H-class, L = L-class)",
    y = "Proportion",
    fill = "Response Type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 10, face = "bold")
  )

print(p_edu)

# ============================================================
# 4. 图 3：被试散点图（4 图幅：H1, H2, L1, L2；Y轴为 Within-Type 比例）
# ============================================================
person_rates <- df_plot_full %>%
  filter(调类 %in% c("A1", "A2", "B1", "B2")) %>%
  mutate(
    # 针对每一行，精准提取出它对应的调类混类标记（排除环境干扰）
    current_y = case_when(
      调类 == "A1" & !is.na(COP) ~ COP_A1toA2,
      调类 == "A1" & !is.na(EXT) ~ EXT_A1toA2,
      调类 == "A2" & !is.na(COP) ~ COP_A2toA1,
      调类 == "A2" & !is.na(EXT) ~ EXT_A2toA1,
      调类 == "B1" & !is.na(COP) ~ COP_B1toB2,
      调类 == "B1" & !is.na(EXT) ~ EXT_B1toB2,
      调类 == "B2" & !is.na(COP) ~ COP_B2toB1,
      调类 == "B2" & !is.na(EXT) ~ EXT_B2toB1,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(姓名, 调类) %>%
  summarise(
    WithinRate = mean(current_y, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # 防止有人某调类完全无记录导致产生 NaN
  mutate(
    WithinRate = ifelse(is.nan(WithinRate), NA, WithinRate),
    Tone = factor(case_when(
      调类 == "A1" ~ "H1",
      调类 == "A2" ~ "H2",
      调类 == "B1" ~ "L1",
      调类 == "B2" ~ "L2"
    ), levels = c("H1", "H2", "L1", "L2"))
  ) %>%
  select(姓名, Tone, WithinRate) %>%
  # 保证每个被试都有 H1, H2, L1, L2 四个行（缺失的补 NA）
  complete(姓名, Tone) %>%
  left_join(demo_df %>% select(姓名, 年龄), by = "姓名")

# 画图
p_scatter <- ggplot(person_rates, aes(x = 年龄, y = WithinRate)) +
  geom_jitter(width = 0.5, size = 3, color = "darkred", alpha = 0.8) + 
  scale_x_reverse(breaks = seq(20, 80, by = 10)) + # X轴反向：年龄从大到小
  facet_wrap(~ Tone, ncol = 2) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Individual Within-Type Mixing Rates by Tone Category (Speakers Ordered by Age)",
    x = "Age (years, descending from left to right)",
    y = "Within-Type Mixing Rate"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(size = 10),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 12, face = "bold")
  )

print(p_scatter)

# ============================================================
# 5. 保存图片（可选，取消注释即可）
# ============================================================
ggsave("C:/Luguhu_tones/data/plots/bar_gender_HL_new.png", p_gender, width = 10, height = 6, dpi = 300)
ggsave("C:/Luguhu_tones/data/plots/bar_education_HL_new.png", p_edu, width = 14, height = 6, dpi = 300)
ggsave("C:/Luguhu_tones/data/plots/scatter_age_HL_new.png", p_scatter, width = 10, height = 6, dpi = 300)