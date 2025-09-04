#### Plotting minimum aggression

rm(list=ls())
#setwd("~/GitHub/rds files/0502_agg_thres")

# call libraries
library(tidyverse)
library(patchwork)
library(viridis)
library(plotly)
library(devEMF)

# Data_K <- bind_rows(read_rds("K_15_0621"),
#                 read_rds("K_30_0621"),
#                 read_rds("K_50_0621"),
#                 read_rds("K_15_0621_sup"),
#                 read_rds("K_30_0621_sup"),
#                 read_rds("K_50_0621_sup"))
#  
# 
# Data_sp_d <- bind_rows(read_rds("K_30_0621") %>% mutate(diff_type = "none"),
#                        read_rds("K_30_0621_sup") %>% mutate(diff_type = "none"),
#                        read_rds("diff_r_0622") %>% mutate(diff_type = "r"),
#                        read_rds("diff_r_0622_sup") %>% mutate(diff_type = "r"),
#                        read_rds("diff_d_0622") %>% mutate(diff_type = "d"), 
#                        read_rds("diff_d_0622_sup") %>% mutate(diff_type = "d"),
#                        read_rds("diff_m_0622") %>% mutate(diff_type = "m"), 
#                        read_rds("diff_m_0622_sup") %>% mutate(diff_type = "m"),
#                        read_rds("diff_a_0622") %>% mutate(diff_type = "a"),
#                        read_rds("diff_a_0622_sup") %>% mutate(diff_type = "a"))


Plot <- Data_K %>%
  #filter(eigp < 1.2, eigp > 0.8) %>%
  ggplot(aes(x = eigp, y = as.numeric(Thres_value), 
             color = as.factor(K),
             linetype = Thres_type)) +
  geom_line(linewidth = 1.5) +
  ylim(0, 0.0087) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  scale_color_manual(values = c("15" = "#FB7E00", "30" = "#79B4B0", "50" = "#9FC089")) +
  theme_classic() +
  theme(
    legend.position = "none",
    panel.background = element_blank(),
    panel.grid = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 20)
  )


emf("min_agg_K.emf", width=8, height=8)
plot(Plot)
dev.off()


Plot <- Data_sp_d %>%
  ggplot(aes(x = eigp, y = as.numeric(Thres_value), 
             color = diff_type,
             linetype = Thres_type)) +
  geom_line(data = function(d) d %>% filter(diff_type == "none"), linewidth = 1.5) +
  geom_line(data = function(d) d %>% filter(diff_type == "d"), linewidth = 1.5) +
  geom_line(data = function(d) d %>% filter(diff_type == "r"), linewidth = 1.5) +
  geom_line(data = function(d) d %>% filter(diff_type == "a"), linewidth = 1.5) +
  geom_line(data = function(d) d %>% filter(diff_type == "m"), linewidth = 1.5) +
  ylim(0, 0.0087) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  scale_color_manual(values = c(a = "#FB7E00",
                                d = "#CBA59E",
                                r = "#9FC089",
                                m = "#FFCC3F",
                                none = "#79B4B0"
  )) +
  theme_classic() +
  theme(
    legend.position = "none",
    panel.background = element_blank(),
    panel.grid = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 20)
  )

emf("min_agg_sp_diff.emf", width=8, height=8)
plot(Plot)
dev.off()


### barplot
## K
Plot <- Data_K %>%
  filter(eigp == 0.8 | eigp == 1 | eigp == 1.2, Thres_type == "Out_Thres") %>%
  mutate(Thres_value = as.numeric(Thres_value),
         K = as.character(K)) %>%
  ggplot(aes(fill = K, y = Thres_value, x = as.character(eigp))) +
  geom_bar(position="dodge", stat="identity") +
  ylim(0, 0.0053) +
  scale_fill_manual(values = c("15" = "#FB7E00", "30" = "#79B4B0", "50" = "#9FC089")) +
  theme_classic()+
  theme(axis.text = element_text(size = 30),
        #legend.text = element_text(size = 30),
        legend.position = "none",
        axis.title.x = element_blank(),
        axis.title.y = element_blank())

## sp diff
Plot <- Data_sp_d %>%
  filter(eigp == 0.8 | eigp == 1 | eigp == 1.2, Thres_type == "Out_Thres") %>%
  mutate(Thres_value = as.numeric(Thres_value)) %>%
  mutate(diff_type = diff_type %>%
           factor(levels = c("none", "d", "m", "a", "r"))) %>%
  ggplot(aes(fill = diff_type, y = Thres_value, x = as.character(eigp))) +
  geom_bar(position="dodge", stat="identity") +
  ylim(0, 0.0053) +
  scale_fill_manual(values = c(a = "#FB7E00",
                               d = "#CBA59E",
                               r = "#9FC089",
                               m = "#FFCC3F",
                               none = "#79B4B0")) +
  theme_classic()+
  theme(axis.text = element_text(size = 30),
        #legend.text = element_text(size = 30),
        legend.position = "none",
        axis.title.x = element_blank(),
        axis.title.y = element_blank())


png("plot.png", width=4000, height=3000, res=300)
plot(Plot)
dev.off()
