library(ggplot2)
library(dplyr)
library(ggrepel)
library(readxl)
library(tidyr)
library(patchwork)

df <- read_xlsx(
  "D:/VPdata/Metadata/07.05_add_Sra_NCBI_2024_Feb_26_to_2026_Feb_01.xlsx"
)

df_filtered <- df |> 
  select(
    Sample7, CG,  CG_type, CG_type2, Isolation_type,
    Serotype, ST, Year,  Country,  Continent
  ) |> 
  rename( Source = Isolation_type ) |> 
  filter( CG_type2 == "IPCG")

ST_colors <- c(
  "ST3"    = "#DC0000AF",
  "ST36"   = "#4DBBD5AF",
  "ST2516" = "#00A087AF",
  "ST189"  = "#00A0877F",
  "ST50"   = "#3C5488AF",
  "ST631"  = "#F39B7FAF",
  "ST2565" = "#F39B7F7F",
  "ST332"  = "#8491B4AF",
  "ST417"  = "#91D1C2AF",
  "ST43"   = "#E64B35AF",
  "ST120"  = "#7E6148AF",
  "ST199"  = "#B09C85AF",
  "Others" = "#cccccccc"
)

Serotype_colors <- c(
  "O3:K6"    = "#DC0000CF",
  "O10:K4"   = "#DC00009F",
  "O4:K12"   = "#4DBBD5CF",
  "O4:K8"    = "#00A087CF",
  "O4:KUT5"  = "#00A0879F",
  "O6:K18"   = "#3C5488CF",
  "O11:K15"  = "#F39B7FCF",
  "O4:KUT3"  = "#8491B4CF",
  "O4:K9"    = "#8491B49F",
  "O15:K25"  = "#8491B45F",
  "O1:KUT2"  = "#91D1C2CF",
  "O1:K58"   = "#91D1C29F",
  "O4:K63"   = "#E64B35CF",
  "O1:K56"   = "#E64B359F",
  "O3:K29"   = "#7E6148CF",
  "O1:K123"  = "#B09C85CF",
  "Others"   = "#cccccccc"
)

df_ST <- df_filtered %>%
    group_by(CG, ST) %>%
  summarise(
    count = n(),
    .groups = "drop"
  ) %>%
  group_by(CG) %>%
  mutate(
    total = sum(count),
    percentage = count / total * 100
  ) %>%
  ungroup() %>%
  mutate(
    ST_group = ifelse(
      ST == "-" | percentage <= 5,
      "Others",
      as.character(ST)
    )
  ) %>%
  group_by(CG, ST_group) %>%
  summarise(
    count = sum(count),
    percentage = sum(percentage),
    .groups = "drop"
  ) %>%
  group_by(CG) %>%
  complete(
    ST_group = names(ST_colors),
    fill = list(
      count = 0,
      percentage = 0
    )
  ) %>%
  ungroup() %>%
  group_by(CG) %>%
  mutate(total_per_cg = sum(count)) %>%
  ungroup()


df_ST_types <- df_filtered %>%
  filter(ST != "-") %>%
  group_by(CG) %>%
  summarise(
    ST_types = n_distinct(ST),
    .groups = "drop"
  )


df_Serotype <- df_filtered %>%
  group_by(CG, Serotype) %>%
  summarise(
    count = n(),
    .groups = "drop"
  ) %>%
  group_by(CG) %>%
  mutate(
    total = sum(count),
    percentage = count / total * 100
  ) %>%
  ungroup() %>%
  mutate(
    Serotype_group = ifelse(
      percentage > 5,
      as.character(Serotype),
      "Others"
    )
  ) %>%
  group_by(CG, Serotype_group) %>%
  summarise(
    count = sum(count),
    percentage = sum(percentage),
    .groups = "drop"
  ) %>%
  group_by(CG) %>%
  complete(
    Serotype_group = names(Serotype_colors),
    fill = list(
      count = 0,
      percentage = 0
    )
  ) %>%
  ungroup() %>%
  group_by(CG) %>%
  mutate(
    total_per_cg = sum(count)
  ) %>%
  ungroup()


df_Serotype_types <- df_filtered %>%
  filter(
    Serotype != "-"
  ) %>%
  group_by(CG) %>%
  summarise(
    Serotype_types = n_distinct(Serotype),
    .groups = "drop"
  )

# write.csv(df_ST,"2.4.1 ST_distribution_by_CG.csv",
# row.names = FALSE, quote = FALSE)
# 
# write.csv(df_Serotype,"2.4.2 Serotype_distribution_by_CG.csv",
#   row.names = FALSE,quote = FALSE)



cg_order <- df_ST %>%
  group_by(CG) %>%
  summarise(
    total = first(total_per_cg),
    .groups = "drop"
  ) %>%
  arrange(desc(total)) %>%
  pull(CG) %>%
  rev()


df_ST <- df_ST %>%
  mutate(
    CG = factor(
      CG,
      levels = cg_order
    ),
    ST_group = factor(
      ST_group,
      levels = rev(names(ST_colors))
    )
  ) 
  
p_ST <- ggplot()+
  geom_bar(data = df_ST, aes(x = CG, y = count,
                                   fill = ST_group), 
           stat = "identity", position = "fill", width = 0.9, 
           color = "black", linewidth = 0.3) +
  scale_fill_manual(values = ST_colors,limits = (names(ST_colors))) +
  geom_line(
    data = df_ST_types %>%
      mutate(CG = factor(CG,
          levels = cg_order)
      ),
    aes(
      x = CG,
      y = ST_types / max(ST_types),
      group = 1,
    ),
    color = "black",
    size = .5,
    inherit.aes = FALSE
  ) +
    geom_point(
    data = df_ST_types %>%
      mutate(
        CG = factor(
          CG,
          levels = cg_order
        )
      ),
    aes(
      x = CG,
      y = ST_types / max(ST_types)
    ),
    color = "black",
    size = .8,
    inherit.aes = FALSE
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    labels = scales::percent_format(suffix = ""), 
    position = "right",
    sec.axis = sec_axis(
      trans = ~ . * max(df_ST_types$ST_types),
      name = "Number of STs",
      breaks = function(x) {
        seq(
          0,
          max(df_ST_types$ST_types),
          by = 1
        )
      }
    )
  ) +

  scale_x_discrete(
    position = "bottom"
  ) +
  
  labs(
    title = NULL,
    x = NULL,
    y = "Proportion of STs (%)",
    fill = "Sequence Type (ST)"
  ) +
  
  theme_classic() +
  
  theme(
    legend.position = "right",
    legend.text = element_text(size = 8),
    axis.text.y = element_text(
      size = 10,
      hjust = 0.5
    ),
    axis.title.y = element_blank(),
    plot.title = element_text(
      hjust = 0.5
    ),
    panel.grid.major.y = element_blank()
  )

df_Serotype <- df_Serotype %>%
  mutate(
    CG = factor(
      CG,
      levels = cg_order
    ),
    Serotype_group = factor(
      Serotype_group,
      levels = rev(names(Serotype_colors))
    )
  )
  
p_Serotype <- ggplot()+
  geom_bar(data = df_Serotype,aes(x = CG, y = count, fill = Serotype_group),
           stat = "identity", position = "fill", width = 0.9, 
           color = "black", linewidth = 0.3) +
  scale_fill_manual(values = Serotype_colors,limits = names(Serotype_colors)) +
    geom_line(
    data = df_Serotype_types %>%
      mutate(
        CG = factor(
          CG,
          levels = cg_order
        )
      ),
    
    aes(x = CG, y = Serotype_types / max(Serotype_types),
      group = 1),
    color = "black",
    size = .5,
    inherit.aes = FALSE
  ) +
    geom_point(
    data = df_Serotype_types %>%
      mutate(
        CG = factor(CG, levels = cg_order)
      ),
    aes(x = CG, y = Serotype_types / max(Serotype_types)),
    colour = "black",
    size = .8,
    inherit.aes = FALSE
  ) +
  
  coord_flip() +
  
  scale_y_continuous(
    labels = scales::percent_format(suffix = ""), 
    position = "right",
    trans = "reverse",
    sec.axis = sec_axis(
      trans = ~ . * max(df_Serotype_types$Serotype_types),
      name = "Number of Serotypes",
    )
  ) +
  
  scale_x_discrete(
    position = "top"
  ) +
  
  labs(
    title = NULL,
    x = NULL,
    y = "Proportion of Serotypes (%)",
    fill = expression("Serotype " * italic("in silico"))
  ) +
  
  theme_classic() +
  
  theme(
    legend.position = "left",
    legend.text = element_text(size = 8),
    axis.text.y = element_blank(),
    axis.title.y = element_blank(),
    plot.title = element_text(
      hjust = 0.5
    ),
    panel.grid.major.y = element_blank()
  )


p_2d <- p_Serotype + p_ST +
  
  plot_layout(
    ncol = 2,
    widths = c(1, 1)
  )

pdf("2.4 Composition of ST Serotype.pdf", width = 9.5, height = 3)
p_2d
dev.off()
