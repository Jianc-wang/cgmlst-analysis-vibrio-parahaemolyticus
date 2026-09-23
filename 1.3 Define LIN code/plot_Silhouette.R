library(ggplot2)
library(dplyr)
df<-read.csv("HC_Silhouette.tsv",sep = "\t")
df_filtered <- df |> 
  filter(HC < 1000) |> 
  filter(HC > 100)
df_filtered <- df 
ggplot(df_filtered, aes(x = HC, y = Silhouette)) +
  geom_line(linewidth = .5) +
  # geom_point(size = .8, color = "#3498DB") +
  # geom_hline(yintercept = max_silhouette, 
  #            linetype = "dashed", 
  #            color = "#E74C3C", 
  #            alpha = 0.7,
  #            size = 0.8) +
  geom_vline(xintercept = c(0,10, 50, 600),
             linetype = "dashed",
             # color = "#2E86AB",
             alpha = 0.5,
             size = 0.5) +
  # scale_x_continuous(breaks = c(seq(0,3000,200)))+
  # scale_x_log10(
  #   breaks = c(seq(0,3000,200))
  #   )+
  scale_y_continuous(breaks = c(seq(0,1,0.1)),
                     limits = c(0,1),
                     expand = c(0,0))+
  labs(title = "Evaluation of Hierarchical Clustering",
       x = "Hierarchical Level (HC)",
       y = "Silhouette Coefficient") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 12, color = "gray50"),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 12),
        panel.grid.major.y = element_line(color = "gray90", size = 0.5))
library(ggplot2)
library(dplyr)
df<-read.csv("HC_Silhouette.tsv",sep = "\t")
df_filtered <- df |> 
  filter(HC < 100)
ggplot(df_filtered, aes(x = HC, y = Silhouette)) +
  geom_line(size = .5) +
  # geom_point(size = .8, color = "#3498DB") +
  # geom_hline(yintercept = max_silhouette, 
  #            linetype = "dashed", 
  #            color = "#E74C3C", 
  #            alpha = 0.7,
  #            size = 0.8) +
  geom_vline(xintercept = c(0,10, 50),
             linetype = "dashed",
             # color = "#2E86AB",
             alpha = 0.5,
             size = 0.5) +
  scale_x_continuous(breaks = c(seq(0,100,10)))+
  scale_y_continuous(breaks = c(seq(0,1,0.1)),
                     # limits = c(0,1),
                     expand = c(0,0))+
  labs(title = "Evaluation of Hierarchical Clustering",
       x = "Hierarchical Level (HC)",
       y = "Silhouette Coefficient") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 12, color = "gray50"),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 12),
        panel.grid.major.y = element_line(color = "gray90", size = 0.5))
ggsave("Silhouette_with_max_line.pdf", width = 9, height = 6)