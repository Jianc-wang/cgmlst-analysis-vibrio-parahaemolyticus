library(readr)
library(dplyr)
install.packages("ggplot2")
# 读取数据
df <- read_tsv("HierCC.tsv_HC600_HC50_HC10_HC0.tsv")

# 定义层级依赖重编码函数
hierarchical_recode <- function(df) {
  # 定义层级顺序（从粗到细）
  levels <- c("HC600", "HC50", "HC10", "HC0")
  
  # 创建结果数据框
  df_recoded <- df
  
  # 逐层处理
  for (i in seq_along(levels)) {
    current_col <- levels[i]
    
    # 如果是第一层（HC600），独立编码
    if (i == 1) {
      # 获取HC600的所有值
      hc600_vals <- df[[current_col]]
      
      # 对HC600进行编码：每个唯一值按出现顺序编号
      unique_vals <- unique(hc600_vals)
      val_map <- setNames(seq_along(unique_vals) - 1, unique_vals)
      df_recoded[[current_col]] <- val_map[as.character(hc600_vals)]
      
    } else {
      # 对于后续层级，需要根据之前所有层的组合进行分组编码
      
      # 获取之前所有层的原始值和编码值
      prev_cols_original <- levels[1:(i-1)]
      prev_cols_recoded <- levels[1:(i-1)]
      
      # 创建分组键：使用编码后的值
      group_key <- df_recoded[[prev_cols_recoded[1]]]
      if (length(prev_cols_recoded) > 1) {
        for (j in 2:length(prev_cols_recoded)) {
          group_key <- paste(group_key, df_recoded[[prev_cols_recoded[j]]], sep = "|")
        }
      }
      
      # 获取当前列的原始值
      current_vals <- df[[current_col]]
      
      # 初始化新的编码向量
      new_codes <- numeric(nrow(df))
      
      # 对每个分组进行编码
      unique_groups <- unique(group_key)
      
      for (g in unique_groups) {
        # 找到属于这个分组的行
        rows_in_group <- which(group_key == g)
        
        if (length(rows_in_group) > 0) {
          # 获取这个分组内当前列的所有原始值
          curr_vals_in_group <- current_vals[rows_in_group]
          
          # 找出这个分组内的唯一值，按出现顺序排序
          unique_curr <- unique(curr_vals_in_group)
          
          # 创建映射：首次出现→0，后续出现→1,2,3,...
          # 注意：保持原始数据中首次出现的顺序
          val_map <- setNames(seq_along(unique_curr) - 1, unique_curr)
          
          # 应用映射
          new_codes[rows_in_group] <- val_map[as.character(curr_vals_in_group)]
        }
      }
      
      df_recoded[[current_col]] <- new_codes
    }
  }
  
  return(df_recoded)
}

# 应用重编码
df_recoded <- hierarchical_recode(df)

# 查看原始数据和编码后数据的对比
df_recoded <- df_recoded |> 
  rename(`LIN Prefix 1` = HC600) |> 
  rename(`LIN Prefix 2` = HC50) |> 
  rename(`LIN Prefix 3` = HC10) |> 
  rename(`LIN Prefix 4` = HC0) 
  

# 保存结果
write_tsv(df_recoded, "0.1 HC600_50_10_0_to_LIN.tsv")

