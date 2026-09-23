library(ggplot2)
library(scales)    
library(dplyr)
library(readxl)
# library(readr)
library(aplot)
# library(cowplot) 
# library(grid) 

file_data<-"D:/VPdata/Metadata/07.05_add_Sra_NCBI_2024_Feb_26_to_2026_Feb_01.xlsx"

data <- read_xlsx(file_data)
# data1 <- read_csv("../HC600_CC.csv")

# Five years as a bin
#
data_filtered <- data |>
  mutate(Year = as.numeric(as.character(Year))) |>
  filter(!is.na(Year) & Year != "2026" & Year != "NA") |>
  filter(Isolation_type == "Clinical") |>
  select(Sample7, Year, CG, CG_type,CG_type2, Continent, Country) |>
  mutate(Collection_Date = case_when(
    Year <= 1995          ~ "≤ 1995",
    Year <= 2000          ~ "1996-\n2000",
    Year <= 2005          ~ "2001-\n2005",
    Year <= 2010          ~ "2006-\n2010",
    Year <= 2015          ~ "2011-\n2015",
    Year <= 2020          ~ "2016-\n2020",
    Year <= 2025          ~ "2021-\n2025"
  ))

# # Three years as a bin
# 
# data_filtered <- data |> 
#   filter(!is.na(Year) & Year != "NA") |> 
#   mutate(Year = as.numeric(as.character(Year))) |> 
#   filter(Year != "2026") |> 
#   filter(Isolation_type == "Clinical") |> 
#   select(Sample7, Year, CG, CG_type, CG_type2, Continent, Country) |> 
#   mutate(Collection_Date = case_when(
#     Year <= 1995          ~ "≤ 1995",
#     Year <= 1998          ~ "1996-\n1998",
#     Year <= 2001          ~ "1999-\n2001",
#     Year <= 2004          ~ "2002-\n2004",
#     Year <= 2007          ~ "2005-\n2007",
#     Year <= 2010          ~ "2008-\n2010",
#     Year <= 2013          ~ "2011-\n2013",
#     Year <= 2016          ~ "2014-\n2016",
#     Year <= 2019          ~ "2017-\n2019",
#     Year <= 2022          ~ "2020-\n2022",
#     Year <= 2025          ~ "2023-\n2025"
#   ))
data_mutated <- data_filtered |> 
  mutate(Stat_Group = case_when(
    CG_type2 == "IPCG" & CG_type == "PCG" ~ CG,
    CG_type == "PCG" ~ "PCG-others",
    TRUE ~ "Non-PCG"
  ))

final_count <- data_mutated |> 
  group_by(Collection_Date, Stat_Group) |> 
  summarise(Count = n(), .groups = "drop")

total_counts <- data_mutated |> 
  group_by(Collection_Date) |> 
  summarise(Total = n(), .groups = "drop")

final_count <- final_count |> 
  left_join(total_counts, by = "Collection_Date")

# ================================================================
# Five years as a bin
date_levels <- c("≤ 1995", "1996-\n2000", "2001-\n2005", "2006-\n2010",
                 "2011-\n2015", "2016-\n2020", "2021-\n2025")

# Three years as a bin
# date_levels <- c("≤ 1995","1996-\n1998","1999-\n2001","2002-\n2004","2005-\n2007",
#                  "2008-\n2010", "2011-\n2013","2014-\n2016",
#                  "2017-\n2019","2020-\n2022","2023-\n2025")


final_count$Collection_Date <- factor(final_count$Collection_Date, 
                                      levels = date_levels)
data_mutated$Collection_Date <- factor(data_mutated$Collection_Date, 
                                       levels = date_levels)

date_df <- data.frame(Collection_Date = date_levels)

group_sums <- tapply(final_count$Count, final_count$Stat_Group, sum)
other_groups_sorted <- names(sort(group_sums[!names(group_sums) %in% 
                                               c("Non-PCG","PCG-others")]))

base_levels <- c("Non-PCG", "PCG-others", other_groups_sorted)
final_levels <- rev(base_levels) 
final_count$Stat_Group <- factor(final_count$Stat_Group, 
                                 levels = final_levels)

my_colors <- c(
  "Non-PCG"     = "#dddddd", 
  "PCG-others"  = "#aaaaaa",
  "PCG3"        = "#DC0000",  # 红
  "PCG332"      = "#4DBBD5",  # 天蓝
  "PCG631"      = "#00A087",  # 蓝绿
  "PCG36"       = "#3C5488",  # 深蓝
  "PCG2516"     = "#F39B7F",  # 浅橙
  "PCG50"       = "#8491B4",  # 蓝紫
  "PCG417"      = "#91D1C2",  # 薄荷绿
  "PCG120"      = "#E64B35",  # 深红
  "PCG199"      = "#7E6148",  # 棕
  "PCG43"       = "#B09C85"   # 灰棕
)


# ================= 计算全局 PCG 种类个数 =================
pcg_diversity <- data_mutated |> 
  filter(CG_type %in% c("PCG")) |>
  group_by(Collection_Date) |> 
  summarise(PCG_Count = n_distinct(CG), .groups = "drop")

pcg_diversity <- pcg_diversity |> 
  right_join(date_df, by = "Collection_Date") |> 
  mutate(PCG_Count = ifelse(is.na(PCG_Count), 0, PCG_Count)) |> 
  arrange(Collection_Date)

pcg_diversity$Collection_Date <- factor(pcg_diversity$Collection_Date, 
                                        levels = date_levels)
max_pcg <- max(pcg_diversity$PCG_Count)
if(is.na(max_pcg) || max_pcg == 0) max_pcg <- 1

# ================= 准备用于显示总样本数的数据框 =================
label_data <- total_counts |> 
  mutate(Collection_Date = factor(Collection_Date, levels = date_levels),
         y_pos = 1.02)  # 在柱子上方稍微偏移
final_count <- final_count |> 
  filter(Total >= 10)

pcg_diversity <- pcg_diversity |> 
  left_join(final_count |> select(Collection_Date, Total), by = "Collection_Date") |> 
  filter(Total >= 10)
# ================================================================

# 4. 绘制全局百分比堆砌条形图并叠加折线图（双坐标轴）
p <- ggplot() +
  geom_bar(data = final_count, aes(x = Collection_Date, y = Count,
                                   fill = Stat_Group), 
           stat = "identity", position = "fill", width = 0.7, 
           color = "black", linewidth = 0.3) +
  scale_fill_manual(values = my_colors) +
  # ================= 新增：在柱子顶部显示样本总数 =================
# geom_text(data = label_data, 
#           aes(x = Collection_Date, y = 1.35, label = paste0("n=", Total)),
#           size = 3.5, vjust = 1, inherit.aes = FALSE) +
  # ================================================================
geom_line(data = pcg_diversity, aes(x = Collection_Date, 
                                    y = PCG_Count / max_pcg, group = 1), 
          linewidth = .5) +
  # geom_point(data = pcg_diversity, aes(x = Collection_Date, 
  #                                      y = PCG_Count / max_pcg, group = 1), 
             # size = 1) +
  scale_y_continuous(
  labels = scales::percent_format(suffix = ""), 
    sec.axis = sec_axis(~ . * max_pcg, name = ""),
    expand = c(0,0.0)
  ) +
  labs(
    title = "All Continent",
    x = NULL,  
    y = "",
    fill = "CG Group"
  ) +
  theme_classic() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
                              # face = "bold",
                              size = 11), 
    axis.text.x = element_blank(),  # 移除主图的x轴标签
    # axis.ticks.x = element_blank(), # 移除主图的x轴刻度线
    # axis.line.x = element_blank(),  # 移除主图的x轴线
    axis.text.y = element_text(size = 11, angle = 0),
    axis.text.y.right = element_text(size = 11),
    axis.title.y.right = element_text(size = 11),
    axis.line.y.right = element_line(),
    axis.ticks.y.right = element_line(),
    legend.position = "right",
  )

######################## Continent #######################################
continents <- c("Asia", "North America", "Europe", "South America", "Oceania")

# ================= 修改：封装为函数，减少重复代码 =================
# 增加 is_middle 参数
create_continent_plot <- function(cont, data_mutated, date_levels, 
                                  final_levels, my_colors, date_df, is_last = FALSE, is_middle = FALSE) {
  cont_data <- data_mutated |> filter(Continent == cont)
  if (nrow(cont_data) == 0) return(NULL)
  cont_count <- cont_data |> 
    group_by(Collection_Date, Stat_Group) |> 
    summarise(Count = n(), .groups = "drop")
  cont_count$Collection_Date <- factor(cont_count$Collection_Date, levels = date_levels)
  cont_count$Stat_Group <- factor(cont_count$Stat_Group, levels = final_levels)
  cont_total <- cont_data |> 
    group_by(Collection_Date) |> 
    summarise(Total = n(), .groups = "drop")
  
  cont_total$Collection_Date <- factor(cont_total$Collection_Date, levels = date_levels)
  cont_pcg <- cont_data |> 
    filter(CG_type %in% c("PCG")) |> 
    group_by(Collection_Date) |> 
    summarise(PCG_Count = n_distinct(CG), .groups = "drop")
  
  cont_pcg <- cont_pcg |> 
    right_join(date_df, by = "Collection_Date") |> 
    mutate(PCG_Count = ifelse(is.na(PCG_Count), 0, PCG_Count)) |> 
    arrange(Collection_Date)
  cont_pcg <- cont_pcg |> 
    left_join(cont_total, by = "Collection_Date") |> 
    mutate(PCG_Count = ifelse(is.na(Total) | Total < 10, NA, PCG_Count)) |> 
    select(-Total)
  
  max_cont_pcg <- max(cont_pcg$PCG_Count, na.rm = TRUE)

  if(is.na(max_cont_pcg) || max_cont_pcg == 0) max_cont_pcg <- 1
  cont_label <- cont_total |> 
    mutate(y_pos = 1.02)
  
  cont_count <- cont_count |> 
    left_join(cont_total, by = "Collection_Date") |> 
    filter(Total >= 10) 
  
  cont_pcg <-  cont_pcg |> 
    left_join(cont_count |> select(Collection_Date, Total), by = "Collection_Date") |> 
    filter(Total >= 10)
  
  p_cont <- ggplot() +
    geom_bar(data = cont_count, 
             aes(x = Collection_Date, y = Count, fill = Stat_Group), 
             stat = "identity", position = "fill",
             width = 0.7, color = "black", linewidth = 0.3) +
    scale_fill_manual(values = my_colors) +
    # geom_text(data = cont_label, 
    #           aes(x = Collection_Date, y = y_pos, label = paste0("n=", Total)),
    #           size = 2.8, vjust = 0, inherit.aes = FALSE) +
    geom_line(data = cont_pcg, 
              aes(x = Collection_Date, y = PCG_Count / max_cont_pcg, group = 1), 
              linewidth = 0.8) +
    # geom_point(data = cont_pcg, aes(x = Collection_Date, y = PCG_Count / max_cont_pcg, group = 1), 
    #            size = .5) +
    scale_y_continuous(
    labels = scales::percent_format(suffix = ""), 
    breaks = c(0,0.5,1),
      # 根据是否为中间图，决定是否显示右轴标题
      sec.axis = sec_axis(~ . * max_cont_pcg, 
                          name = ifelse(is_middle, "Number of PCG Types", ""),
                          breaks = function(x) {
                            upper <- ceiling(max(x))
                            if (upper < 5) {
                              seq(0, upper, by = 1)
                            } else if (upper < 10) {
                              seq(0, upper, by = 2)
                            } else {
                              seq(0, upper, by = 5)
                            }
                          }
                          ),
      # 记得保留顶部留白，否则 n=xx 会消失
      expand = expansion(mult = c(0, 0)) 
    ) +
    labs(
      title = cont,
      x = if (is_last) "Collection Date" else NULL,     
      y = ifelse(is_middle, "Proportion of CG Groups (%)", ""),
      fill = "CG Group"
    ) +
    theme_classic() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 11), 
      axis.text.x = if(is_last) {
        element_text(size = 11, angle = 0, vjust = 0.5)
      } else {
        element_blank()
      },
      axis.ticks.x = element_line(),
      axis.line.x = element_line(),
      axis.text.y = element_text(size = 11, angle = 0), 
      axis.text.y.right = element_text(size = 11),
      axis.title.y.right = element_text(size = 11,hjust=.8),
      axis.title.y = element_text(size = 11,hjust=0.2),
      
      axis.line.y.right = element_line(),
      axis.ticks.y.right = element_line(),
      legend.position = "none")
  return(p_cont)
}

# 初始化 final_plot 为主图 p
final_plot <- p
# 获取有效的大洲列表
valid_continents <- c()
for (cont in continents) {
  cont_data <- data_mutated |> filter(Continent == cont)
  if (nrow(cont_data) > 0) {
    valid_continents <- c(valid_continents, cont)
  }
}
# 计算最中间的子图索引 (主图算第1个，所以子图从第2个开始算)
# 假设有5个大洲，总图数=6，中间位置大约在第3或第4个图
# 这里 floor((length(valid_continents) + 1) / 2) 会算出中间偏上的一个子图
middle_index <- floor((length(valid_continents) + 1) / 2)
for (i in seq_along(valid_continents)) {
  cont <- valid_continents[i]
  is_last <- (i == length(valid_continents))
  # 判断当前是不是中间那个图
  is_middle <- (i == middle_index)
  p_cont <- create_continent_plot(cont, data_mutated, date_levels,
                                  final_levels, my_colors, date_df, is_last, is_middle)
  if (!is.null(p_cont)) {
    final_plot <- final_plot %>% insert_bottom(p_cont, height = 1)
  }
}
# 直接打印即可，不需要额外插入文字图了

p_2c <- as.patchwork(final_plot)
p_2c
pdf("2.3 Temporal dynamics of Clinical.pdf", width = 6,height = 6)
p_2c
dev.off()
