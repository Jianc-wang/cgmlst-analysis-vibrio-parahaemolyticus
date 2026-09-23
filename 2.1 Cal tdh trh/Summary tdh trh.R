library(tidyverse)
library(ggplot2)
library(readxl)
library(grid)
library(ggplot2)
library(scales)

df2 <- read_xlsx("D:/VPdata/Metadata/07.05_add_Sra_NCBI_2024_Feb_26_to_2026_Feb_01.xlsx")

df_type_long <- df2 |>
  filter(!is.na(CG_type)) |>
  select(Sample7, CG, CG_type, tdh_alone, trh_alone, tdh_trh, tdh_trh_neg) |>
  group_by(CG_type) |>   
  summarise(
    total_samples = n(),
    `tdh+/trh-` = mean(tdh_alone, na.rm = TRUE) * 100,
    `tdh-/trh+` = mean(trh_alone, na.rm = TRUE) * 100,
    `tdh+/trh+` = mean(tdh_trh, na.rm = TRUE) * 100,
    `tdh-/trh-` = mean(tdh_trh_neg, na.rm = TRUE) * 100,
    .groups = "drop"
  )

df_plot <- df_type_long |>
  pivot_longer(
    cols = c(`tdh+/trh-`, `tdh-/trh+`, `tdh+/trh+`, `tdh-/trh-`),
    names_to = "Genotype",
    values_to = "Percentage"
  )

# 3. 设置堆砌顺序（从上到下：双+，+/trh-，-/trh+，双-）
df_plot$Genotype <- factor(
  df_plot$Genotype,
  levels = c("tdh+/trh+", "tdh+/trh-", "tdh-/trh+", "tdh-/trh-")
)

other_levels <- unique(as.character(df_plot$CG_type))
other_levels <- other_levels[other_levels != "PCG"]
df_plot$CG_type <- factor(df_plot$CG_type, levels = c("PCG", other_levels))

pdf("Fig2A2.pdf",width=6,height=4)
ggplot(df_plot, aes(x = CG_type, y = Percentage, fill = Genotype)) +
  geom_col(position = "fill", width = 0.7) + 
  scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
  labs(
    title = expression("Distribution of "*italic("tdh")*"/"*italic("trh")~"Genotypes by CG Type"),
    x = "CG Type",
    y = "Percentage of isolates",
    fill = expression(italic("tdh")*"/"*italic("trh")~"Genotype")
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    axis.text.x = element_text(size = 12),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 13),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    legend.key = element_rect(
      color = "black", 
      linewidth = 0.5
    )
  ) +
  scale_fill_manual(
    values = c(
      "tdh+/trh+" = "#F94141",   
      "tdh+/trh-" = "#F3B169",
      "tdh-/trh+" = "#589FF3",    
      "tdh-/trh-" = "#37AB78"     
    ),
    labels = c(
      expression(italic("tdh")*"+/"*italic("trh")*"+"),
      expression(italic("tdh")*"+/"*italic("trh")*"-"),
      expression(italic("tdh")*"-/"*italic("trh")*"+"),
      expression(italic("tdh")*"-/"*italic("trh")*"-")
    )
  )
dev.off()
################################################################################################



#####################
library(tidyverse)
library(ggplot2)
library(readxl)
library(grid)
library(scales)
df2 <- read_xlsx("D:/VPdata/Metadata/07.05_add_Sra_NCBI_2024_Feb_26_to_2026_Feb_01.xlsx")

df_plot <- df2 |>
  filter(!is.na(CG_type)) |>
  select(Sample7, CG, CG_type, tdh_alone, trh_alone, tdh_trh, tdh_trh_neg) |>
  group_by(CG, CG_type) |>   
  summarise(
    `tdh+/trh-` = mean(tdh_alone, na.rm = TRUE) * 100,
    `tdh-/trh+` = mean(trh_alone, na.rm = TRUE) * 100,
    `tdh+/trh+` = mean(tdh_trh, na.rm = TRUE) * 100,
    `tdh-/trh-` = mean(tdh_trh_neg, na.rm = TRUE) * 100,
    .groups = "drop"
  ) |>
  arrange(CG_type, desc(`tdh+/trh+`), desc(`tdh+/trh-`), desc(`tdh-/trh+`)) |>
  mutate(CG = factor(CG, levels = unique(CG))) |>
  pivot_longer(
    cols = c(`tdh+/trh-`, `tdh-/trh+`, `tdh+/trh+`, `tdh-/trh-`),
    names_to = "Genotype",
    values_to = "Percentage"
  )
# 2. 设置堆砌顺序
df_plot$Genotype <- factor(
  df_plot$Genotype,
  levels = c("tdh+/trh+", "tdh+/trh-", "tdh-/trh+", "tdh-/trh-")
)
# 3. 确保 PCG 在前面的分面
other_levels <- unique(as.character(df_plot$CG_type))
other_levels <- other_levels[other_levels != "PCG"]
df_plot$CG_type <- factor(df_plot$CG_type, levels = c("PCG", other_levels))
# 4. 画图
pdf("Fig2A1.pdf",width = 10,height=4)
ggplot(df_plot, aes(x = CG, y = Percentage, fill = Genotype)) +
  geom_col(position = "fill", width = 1) + 
  facet_wrap(~ CG_type, scales = "free_x", strip.position = "bottom") +
  scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
  labs(
    title = expression("Distribution of "*italic("tdh")*"/"*italic("trh")~"Genotypes by CG Type"),
    x = "Percentage of CG",
    y = "Percentage of isolates",
    fill = expression(italic("tdh")*"/"*italic("trh")~"Genotype")
  ) +
  theme_classic(base_size = 16) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    # 修改点：恢复 X 轴和 Y 轴的刻度线、文字和轴线
    # angle = 45, hjust = 1 防止 X 轴 CG 名称太长互相重叠
    axis.text.x = element_blank(),
    # axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
    axis.ticks.x = element_blank(),
    
    axis.text.y = element_text(size = 16),
    axis.ticks = element_line(),
    axis.line = element_line(),
    # axis.title = element_text(size = 13, face = "bold"),
    # 分面标签样式（移到底部并去边框）
    strip.text = element_text(size = 13, face = "bold"),
    strip.placement = "outside",
    strip.background = element_rect(color = NA, fill = NA),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    legend.key = element_rect(
      color = "black", 
      linewidth = 0.5
    )
  ) +
  scale_fill_manual(
    values = c(
      "tdh+/trh+" = "#F94141",   
      "tdh+/trh-" = "#F3B169",
      "tdh-/trh+" = "#589FF3",    
      "tdh-/trh-" = "#37AB78"     
    ),
    labels = c(
      expression(italic("tdh")*"+/"*italic("trh")*"+"),
      expression(italic("tdh")*"+/"*italic("trh")*"-"),
      expression(italic("tdh")*"-/"*italic("trh")*"+"),
      expression(italic("tdh")*"-/"*italic("trh")*"-")
    )
  )
dev.off()

