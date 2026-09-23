# ==================== 加载必要的库 ====================
library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(maps)
library(scatterpie)
library(ggnewscale)  # 新增，用于多个 fill 映射
setwd("D:/VPdata/dcgMLST/DTy 07 v3/2.5 Clinical Geographic location Distribution/")
# ==================== 读取数据 ====================
file_data <- "D:/VPdata/Metadata/07.05_add_Sra_NCBI_2024_Feb_26_to_2026_Feb_01.xlsx"
data <- read_xlsx(file_data)
data1 <- read_csv("../00. HC600 CG PCG ICG.csv")

# ==================== 数据过滤与清洗 ====================
data_filtered <- data |> 
  filter(Isolation_type == "Clinical") |> 
  select(Sample7, Year, CG, CG_type, CG_type2, Continent, Country)

# 生成分类字段 CG_Group
data <- data_filtered |> 
  left_join(data1 %>% select(CG, Clinical_Count), by = "CG") |> 
  mutate(CG_Group = case_when(
    CG_type2 == "IPCG" & CG_type == "PCG" ~ CG,
    CG_type == "PCG" ~ "PCG-others",
    TRUE ~ "Non-PCG"
  ))

# 过滤掉没有大洲信息的数据
filtered_data <- data %>% 
  filter(!is.na(Continent) & Continent != "NA")

df_samp <- filtered_data %>% 
  select(Sample7, CG_Group, Country)

# ==================== 计算每个国家中每个 CG_Group 的比例 ====================
result <- df_samp %>%
  group_by(Country) %>%
  mutate(total = n()) %>%
  group_by(Country, CG_Group) %>%
  summarise(count = n(), percentage = (n() / first(total)) * 100, .groups = 'drop')

contry_long_lat <- read.csv("country-longitude-latitude.csv", header = T)

ST_meta <- inner_join(contry_long_lat, result, by = c("region" = "Country"))
ST_meta_wide <- ST_meta %>%
  pivot_wider(
    id_cols = c(region, long, lat),
    names_from = CG_Group,
    values_from = percentage,
    values_fill = 0
  )

# 添加总样本数
country_totals <- df_samp %>%
  group_by(Country) %>%
  summarise(total = n(), .groups = 'drop')

ST_meta_wide <- ST_meta_wide %>%
  left_join(country_totals, by = c("region" = "Country")) %>%
  filter(!is.na(total))

# ==================== 创建地图 ====================
world <- map_data("world")

# 获取饼图列名，并按数据中的丰度排序
all_pie_cols <- colnames(ST_meta_wide)[!colnames(ST_meta_wide) %in% 
                                         c("region", "long", "lat", "total")]

# 计算每个CG_Group在所有国家中的总丰度，用于排序
cg_total_percentage <- ST_meta_wide %>%
  summarise(across(all_of(all_pie_cols), ~ sum(., na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "CG_Group", values_to = "total_pct") %>%
  arrange(desc(total_pct))

# 将 Non-PCG 移到最后
priority_last <- c( "PCG-others", "Non-PCG")
ordered_groups <- c(
  cg_total_percentage$CG_Group[!cg_total_percentage$CG_Group %in% priority_last],
  intersect(priority_last, cg_total_percentage$CG_Group)
)

# 定义颜色映射
default_colors <- c(
  "PCG3"        = "#DC0000",
  "PCG332"      = "#4DBBD5",
  "PCG631"      = "#00A087",
  "PCG36"       = "#3C5488",
  "PCG2516"     = "#F39B7F",
  "PCG50"       = "#8491B4",
  "PCG417"      = "#91D1C2",
  "PCG120"      = "#E64B35",
  "PCG199"      = "#7E6148",
  "PCG43"       = "#B09C85",
  "PCG-others"  = "#aaaaaa",
  "Non-PCG"     = "#dddddd"
)



my_colors <- default_colors[ordered_groups]

p_2e <- ggplot() +
  geom_polygon(
    data = world, 
    aes(x = long, y = lat, group = group, 
        fill = region == "Antarctica",
        color = region == "Antarctica"),
  ) +
  scale_fill_manual(
    values = c("TRUE" = "#F9F2E4", "FALSE" = "#c1a696"),
    guide = "none"
  ) + 
  scale_color_manual(
    values = c("TRUE" = "#F9F2E4", "FALSE" = "#c1a696"),
    guide = "none"
  ) +
  ggnewscale::new_scale_fill() +
  # ggnewscale::new_scale_color() +
  coord_quickmap() +
  geom_scatterpie(
    data = ST_meta_wide,
    aes(x = long, y = lat, r = log(total+1) + 2),
    cols = ordered_groups,
    color = 'black',
    alpha = 0.8,
    linewidth = .3
  ) +
  scale_fill_manual(
    name = "",
    values = my_colors,
    breaks = ordered_groups
  ) +
  geom_scatterpie_legend(
    radius = c(4,8,12),
    x = -150, y = -40,
    n = 3,
    labeller = function(x) round(10^(x/4))
  ) +
  guides(fill = guide_legend(ncol = 6, byrow = TRUE)) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "#F9F2E4"),
    plot.background = element_rect(fill = "#F9F2E4", color = NA),
    legend.position = c(0.5, 0.15),
    legend.text = element_text(size = 9)
  ) +
  labs(
    title = "",
    fill = ""
  )

# ==================== 输出和保存 ====================
print(p_2e)

ggsave(
  filename = "2.5 Clone_Group_distribution_map_Clinical.pdf",
  plot = p_2e,
  width = 8,
  height = 5.5
)
