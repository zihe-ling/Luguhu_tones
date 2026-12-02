library(dplyr)
library(tidyr)
library(ggplot2)
library(purrr)
library(tibble)

# ============================================================
# 1. 预处理：确保 demo_df 中有 教育程度3（英文标签在这里统一映射）
# ============================================================
# 如果 demo_df 中没有 教育程度3，我们直接在这里构造
demo_plot_df <- demo_df %>%
  mutate(
    # 构造英文标签的性别
    Gender = factor(性别, levels = c("F", "M"), labels = c("Female", "Male")),
    
    # 构造英文标签的教育程度
    Education = case_when(
      教育程度 %in% c("无", "未上学", "没上过学") ~ "No schooling",
      教育程度 %in% c("小学", "初中")             ~ "Primary education",
      TRUE                                        ~ "High school or above"
    ),
    Education = factor(Education, 
                       levels = c("No schooling", "Primary education", "High school or above"))
  ) %>%
  select(姓名, Gender, Education)

# 将人口学信息合并回原数据
df_plot_full <- raw_df %>%
  left_join(demo_plot_df, by = "姓名")

# ============================================================
# 2. 定义统计逻辑（计算各组合的读音分布）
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

# 自定义函数：按分组计算比例
calc_plot_data <- function(group_var) {
  results <- list()
  idx <- 1
  
  # 遍历每一个分组（如 Female, Male）
  for (g in unique(df_plot_full[[group_var]])) {
    if (is.na(g)) next
    
    # 遍历 8 个调类-环境组合
    for (i in 1:nrow(stat_specs)) {
      spec <- stat_specs[i, ]
      tone <- spec$调类; env <- spec$环境
      raw_col <- if (env == "COP") "COP" else "EXT"
      
      sub <- df_plot_full %>%
        filter(调类 == tone, .data[[group_var]] == g, !is.na(.data[[raw_col]]))
      
      if (nrow(sub) == 0) next
      
      sub <- sub %>%
        mutate(
          Response = case_when(
            .data[[spec$跨调列]] == 1 ~ "Other tones",
            .data[[spec$判断列]] == 1 ~ "Adjacent tone",
            TRUE                      ~ "Target tone"
          )
        )
      
      if (env == "EXT" && "EXT_iso" %in% names(sub)) {
        sub <- sub %>% mutate(Response = ifelse(EXT_iso == 1, "Other tones", Response))
      }
      
      # 统计比例
      prop <- sub %>%
        count(Response) %>%
        mutate(Proportion = n / sum(n))
      
      # 补齐缺失的类别，防止 ggplot 漏画
      for (res in c("Target tone", "Adjacent tone", "Other tones")) {
        if (!res %in% prop$Response) {
          prop <- bind_rows(prop, tibble(Response = res, n = 0, Proportion = 0))
        }
      }
      
      prop$Group <- g
      prop$Combination <- paste0(tone, "-", env)
      results[[idx]] <- prop
      idx <- idx + 1
    }
  }
  bind_rows(results)
}

# 生成数据
data_gender <- calc_plot_data("Gender")
data_education <- calc_plot_data("Education")

# 排序 X 轴的组合顺序
comb_order <- c("A1-COP","A2-COP","B1-COP","B2-COP","A1-EXT","A2-EXT","B1-EXT","B2-EXT")
data_gender$Combination <- factor(data_gender$Combination, levels = comb_order)
data_education$Combination <- factor(data_education$Combination, levels = comb_order)

# 配色方案
my_colors <- c("Target tone" = "#4C72B0", "Adjacent tone" = "#DD8452", "Other tones" = "#55A868")

# ============================================================
# 3. 绘图 1：调类-环境 × 性别
# ============================================================
p_gender <- ggplot(data_gender, aes(x = Combination, y = Proportion, fill = Response)) +
  geom_col(width = 0.7, color = "white", linewidth = 0.2) +
  geom_text(aes(label = ifelse(Proportion >= 0.05, sprintf("%.2f", Proportion), "")),
            position = position_stack(vjust = 0.5), size = 2.5, color = "black") +
  scale_fill_manual(values = my_colors, drop = FALSE) +
  coord_cartesian(ylim = c(0, 1)) +
  facet_wrap(~ Group, ncol = 2) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Pronunciation Distribution by Tone-Environment Combination and Gender",
    x = "Tone-Environment Combination",
    y = "Proportion",
    fill = "Response Type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 12, face = "bold")
  )

print(p_gender)

# ============================================================
# 4. 绘图 2：调类-环境 × 教育程度
# ============================================================
p_education <- ggplot(data_education, aes(x = Combination, y = Proportion, fill = Response)) +
  geom_col(width = 0.7, color = "white", linewidth = 0.2) +
  geom_text(aes(label = ifelse(Proportion >= 0.05, sprintf("%.2f", Proportion), "")),
            position = position_stack(vjust = 0.5), size = 2, color = "black") +
  scale_fill_manual(values = my_colors, drop = FALSE) +
  coord_cartesian(ylim = c(0, 1)) +
  facet_wrap(~ Group, ncol = 3) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Pronunciation Distribution by Tone-Environment Combination and Educational Attainment",
    x = "Tone-Environment Combination",
    y = "Proportion",
    fill = "Response Type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 11, face = "bold")
  )

print(p_education)

# ============================================================
# 5. 保存图片
# ============================================================
 ggsave("C:/Luguhu_tones/data/plots/bar_gender_en.png", p_gender, width = 10, height = 5, dpi = 300)
 ggsave("C:/Luguhu_tones/data/plots/bar_education_en.png", p_education, width = 12, height = 5, dpi = 300)