library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(writexl)

# ============================================================
# 1. 定义 8 个调类-环境组合的规则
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

# ============================================================
# 2. 定义统计函数
# ============================================================
calc_counts <- function(data, tone, env, 本调类, 相邻调类, 判断列, 跨调列) {
  raw_col <- if (env == "COP") "COP" else "EXT"
  
  # 只取该调类且原始列非空的记录
  sub <- data %>%
    filter(调类 == tone, !is.na(.data[[raw_col]]))
  
  # 判断每条记录的类型
  sub <- sub %>%
    mutate(
      读音类型 = case_when(
        # 先判断是否含有 R（仅 EXT 环境存在 EXT_iso 列）
        env == "EXT" & !is.na(EXT_iso) & EXT_iso == 1 ~ "含R读音",
        # 再判断是否跨调域
        !is.na(.data[[跨调列]]) & .data[[跨调列]] == 1 ~ "混入其他调",
        # 再判断是否相邻调类
        !is.na(.data[[判断列]]) & .data[[判断列]] == 1 ~ "混入邻调",
        # 剩下的就是保持本调
        TRUE ~ "保持本来调"
      )
    )
  
  # 统计数量和百分比
  res <- sub %>%
    count(读音类型, name = "数量") %>%
    mutate(
      组合 = paste0(tone, "-", env),
      百分比 = round(数量 / sum(数量) * 100, 2)
    )
  
  # 强制补齐四大类（即使某类为 0 也要显示出来）
  all_types <- c("保持本来调", "混入邻调", "混入其他调", "含R读音")
  res <- res %>%
    complete(读音类型 = all_types, fill = list(数量 = 0, 百分比 = 0)) %>%
    mutate(组合 = paste0(tone, "-", env))
  
  return(res)
}

# ============================================================
# 3. 批量计算并合并
# ============================================================
# （注意：如果你的环境里没有 raw_df，请先加载数据）
# 如果你的数据表里没有 "EXT_iso" 列，会报错，请确保前面的赋值代码已经运行过。

results_counts <- pmap_dfr(
  list(stat_specs$调类, stat_specs$环境, stat_specs$本调类, 
       stat_specs$相邻调类, stat_specs$判断列, stat_specs$跨调列),
  function(tone, env, ben, lin, judge, cross) {
    calc_counts(raw_df, tone, env, ben, lin, judge, cross)
  }
)

# 整理列顺序并排序
final_counts <- results_counts %>%
  select(组合, 读音类型, 数量, 百分比) %>%
  arrange(组合, factor(读音类型, levels = c("保持本来调", "混入邻调", "混入其他调", "含R读音")))

# ============================================================
# 4. 打印输出
# ============================================================
cat("\n===== 各类读音类型数量与百分比统计 =====\n")
print(as.data.frame(final_counts), row.names = FALSE)

# ============================================================
# 5. 如果需要导出到 Excel
# ============================================================ 
write_xlsx(final_counts, "C:/Luguhu_tones/data/descriptive_statistics.xlsx")
cat("\n已保存至: C:/Luguhu_tones/data/descriptive_statistics.xlsx\n")