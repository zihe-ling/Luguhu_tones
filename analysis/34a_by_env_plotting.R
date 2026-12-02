library(dplyr)
library(tidyr)
library(ggplot2)
library(purrr)
library(tibble)

# ============================================================
# 1. 重新计算总体比例（不分性别，不分教育）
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

calc_overall_props <- function(data, tone, env, judge_col, cross_col) {
  raw_col <- if (env == "COP") "COP" else "EXT"
  
  # 组合名称：A→H, B→L
  comb_name <- gsub("^A", "H", paste0(tone, "-", env))
  comb_name <- gsub("^B", "L", comb_name)
  domain_label <- ifelse(grepl("^A", tone), "H", "L")
  
  sub <- data %>%
    filter(调类 == tone, !is.na(.data[[raw_col]])) %>%
    mutate(
      Response = case_when(
        env == "EXT" & !is.na(EXT_iso) & EXT_iso == 1 ~ "No spreading",
        !is.na(.data[[cross_col]]) & .data[[cross_col]] == 1 ~ "Opposite Type",
        !is.na(.data[[judge_col]]) & .data[[judge_col]] == 1 ~ "Within-Type",
        TRUE ~ "Regular"
      )
    )
  
  all_types <- c("Regular", "Within-Type", "Opposite Type", "No spreading")
  
  # 直接算总体，不分组
  res <- sub %>%
    count(Response) %>%
    complete(Response = all_types, fill = list(n = 0)) %>%
    mutate(Proportion = n / sum(n))
  
  res$Combination <- comb_name
  res$Domain <- domain_label
  return(res)
}

all_props_overall <- pmap_dfr(
  list(stat_specs$调类, stat_specs$环境, stat_specs$判断列, stat_specs$跨调列),
  function(tone, env, judge, cross) {
    calc_overall_props(raw_df, tone, env, judge, cross)
  }
)

# ============================================================
# 2. 数据格式整理与标签修改
# ============================================================
all_props_sep <- all_props_overall %>%
  separate(Combination, into = c("Tone", "Env"), sep = "-", remove = FALSE) %>%
  mutate(
    # ★ 修改点 1：标签只保留 /H/, /HL/, /L/, /LH/
    Tone = factor(Tone, 
                  levels = c("H1", "H2", "L1", "L2"),
                  labels = c("/H/", "/HL/", "/L/", "/LH/")),
    Env = factor(Env, levels = c("COP", "EXT")),
    Response = factor(Response, levels = c("Regular", "Within-Type", "Opposite Type", "No spreading"))
  )

# 颜色映射
my_colors <- c("Regular" = "#4C72B0", 
               "Within-Type" = "#DD8452",
               "Opposite Type" = "#55A868", 
               "No spreading" = "#CCB974")

# ============================================================
# 3. 画图（单根总体柱子）
# ============================================================
p_env_tone <- ggplot(all_props_sep, aes(x = "Overall", y = Proportion, fill = Response)) +
  # 控制柱子宽度
  geom_col(width = 0.4, color = "white", linewidth = 0.2) +
  geom_text(
    aes(label = ifelse(Proportion >= 0.05, sprintf("%.2f", Proportion), "")),
    position = position_stack(vjust = 0.5), size = 3, color = "black"
  ) +
  scale_fill_manual(values = my_colors, drop = FALSE) +
  coord_cartesian(ylim = c(0, 1)) +
  facet_grid(Env ~ Tone) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Overall Pronunciation Distribution by Environment and Tone Category",
    x = NULL, # 去掉 X 轴标题（因为只有一个 Overall 柱子）
    y = "Proportion",
    fill = "Response Type"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_blank(), # 去掉 X 轴的 "Overall" 标签，因为没意义
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(), # 去掉竖直网格线
    strip.text = element_text(size = 12, face = "bold"),
    strip.background = element_rect(fill = "grey90", color = NA),
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

print(p_env_tone)

# 保存图片（建议宽度设窄一点，因为现在只有单柱了）
ggsave("C:/Luguhu_tones/data/plots/bar_env_tone_overall.png", p_env_tone, width = 8, height = 5.5, dpi = 300)