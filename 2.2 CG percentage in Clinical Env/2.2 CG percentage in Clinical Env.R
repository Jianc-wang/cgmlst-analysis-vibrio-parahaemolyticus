library(ggplot2)
library(dplyr)
library(ggrepel)
library(readxl)
# 读取数据
df <- read_xlsx("D:/VPdata/Metadata/07.05_add_Sra_NCBI_2024_Feb_26_to_2026_Feb_01.xlsx")
df <- df |> 
  select(Sample7, CG, CG_type, CG_type2, Isolation_type,
         Year, Country, Continent) |> 
  rename(Source = Isolation_type) |> 
  mutate(CG_type = as.character(CG_type),
         CG_type2 = as.character(CG_type2))
all_c <- sum(!is.na(df$CG) & df$Source == "Clinical", na.rm = TRUE)
all_e <- sum(!is.na(df$CG) & df$Source == "Env", na.rm = TRUE)
data <- df |> 
  filter(!is.na(CG)) |> 
  group_by(CG) |> 
  summarise(
    Strain_Count = n(),
    clinical_count = sum(Source == "Clinical", na.rm = TRUE),
    env_count = sum(Source == "Env", na.rm = TRUE),
    CG_type = paste(unique(na.omit(CG_type)), collapse = "; "),
    CG_type2 = paste(unique(na.omit(CG_type2)), collapse = "; ")
  ) |> 
  ungroup()
data$Strain_Count <- as.numeric(data$Strain_Count)

data <- data |>
  mutate(SC_order = case_when(
    Strain_Count <= 100 ~ "<= 100",      
    Strain_Count <= 500 ~ "101 - 500",     
    Strain_Count <= 1000 ~ "501 - 1000",    
    TRUE ~ "> 1000"                                       
  )) |>
  mutate(SC_order = factor(SC_order, 
                           levels = c("<= 100", "101 - 500", "501 - 1000", "> 1000")))

data <- data |>
  mutate(
    C_in_all_clinical = round((clinical_count / all_c) * 100, 2),
    E_in_all_env = round((env_count / all_e) * 100, 2)
  )

data <- data |>
  mutate(color_group = ifelse(CG_type2 == "IPCG", "IPCG", CG_type)) |> 
  mutate(CG2 = ifelse(CG_type2 == "IPCG",  CG,""))

pdf("2.2_CG_percentage_in_Clinical_Env.pdf", width = 8,height = 6)
p_2b <- ggplot(data, aes(x = C_in_all_clinical + .1,  
                 y = E_in_all_env + .1,
                 size = SC_order, 
                 color = color_group,
                 fill = CG_type)) +
  geom_point(shape = 21, stroke = .8) + 
  geom_text_repel(
    data = data,
    aes(label = CG2),
    size = 3.5,            
    box.padding = .32,     
    point.padding = 0,   
    max.overlaps = 2000,     
    show.legend = FALSE,
    force = 20,
    colour = "#000000",
    min.segment.length = 0.5
  ) +
  scale_x_log10(
    breaks = c(.1, 1.1,10.1,50.1),  # 对应原始百分比：0, 0.1, 1, 10, 50, 100
    labels = c("0","1","10", "50"),
    limits = c(.1, 100.1)                   # 坐标轴范围 0% 到 100%
  ) +
  scale_y_log10(
    breaks = c(.1,  1.1,  10.1),     # 对应原始百分比：0, 0.5, 1, 2, 4, 10
    labels = c("0",  "1", "10"),
    limits = c(.1, 11)                    
  ) +
  
  labs(x = "Frequencies among Clinical Isolates (%)",
       y = "Frequencies among Env Isolates (%)") +
  
  theme_classic(base_size = 15) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    # legend.title = element_text(size = 10),
    # legend.text = element_text(size = 9),
    # legend.key.size = unit(0.8, "cm"),
    # axis.title = element_text(size = 12),
    # axis.text = element_text(size = 10)
  ) +  
  scale_size_manual(
    name = "Sample Size",
    values = c("<= 100" = 3, 
               "101 - 500" = 5, 
               "501 - 1000" = 9, 
               "> 1000" = 15)
  ) + 
  scale_fill_manual(limits = c("PCG", "CG-others"), 
                    values = c("PCG" = "#E3625D9F", "CG-others" = "#7895C19F")) +
  scale_color_manual(values = c("PCG" = "#E3625DFF", "CG-others" = "#7895C1FF", 
                                "IPCG" = "black"))+
  guides(
    size = guide_legend(order = 2), 
    fill = guide_legend(
      order = 1, 
      override.aes = list(size = 6, shape = 21),
      title = NULL
    ), 
    color = "none"
  )
p_2b
dev.off()
