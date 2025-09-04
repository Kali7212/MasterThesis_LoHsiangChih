#### hm of canni + igp

rm(list=ls())


### identical species, aggression, diff effects
library(tidyverse)
library(patchwork)
library(viridis)
library(plotly)
library(devEMF)

### call rds files

Data_canni <- read_rds("canni_only_line_plot")
Data_igp <- read_rds("line_plot")
Data_hr <- bind_rows(read_rds("heatmap_highres_1"),
                     read_rds("heatmap_highres_2"),
                     read_rds("heatmap_highres_3"),
                     read_rds("heatmap_highres_4"),
                     read_rds("heatmap_highres_5"),
                     read_rds("heatmap_highres_6"),
                     read_rds("heatmap_highres_7"),
                     read_rds("heatmap_highres_8"),
                     read_rds("heatmap_highres_9"),
                     read_rds("heatmap_highres_10"),
                     read_rds("heatmap_highres_10"),
                     read_rds("heatmap_highres_11"),
                     read_rds("heatmap_highres_12"),
                     read_rds("heatmap_highres_13"),
                     read_rds("heatmap_highres_14"),
                     read_rds("heatmap_highres_15"),
                     read_rds("heatmap_highres_16"),
                     read_rds("heatmap_highres_17")
                     )
Thres <- read_rds("K_30_0621")
# Data_K30 <- read_rds("heatmap_K30")
# Data_K50 <- read_rds("heatmap_K50")

theme_hm <- theme_minimal() +
  theme(
    panel.background = element_blank(),
    panel.grid = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text = element_text(size = 20),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 20)
  )

theme_lp <- theme_classic() +
  theme(
    legend.position = "none",
    panel.background = element_blank(),
    panel.grid = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 20)
  )


Plot <- Data_hr %>%
  filter(Cycle_id == "Mean", State == "F_total") %>%
  ggplot(aes(x = eigp, y = ac, fill = Pop)) +
  geom_tile() +
  # guides(fill = guide_colorbar(
  #   barwidth = 1.5,
  #   barheight = 37
  # )) +
  scale_fill_viridis(name = "Population size",
                     guide = guide_colorbar(
                       barwidth = 1,   # Width of the color bar
                       barheight = 20  # Height of the color bar
                     )) +
  coord_fixed(ratio = 0.6/0.005) +
  theme_hm

png("plot.png", width=4000, height=3000, res=300)
plot(Plot)
dev.off()

Plot_canni <- Data_canni %>%
  filter(Cycle_id == "Mean", State == "F_total", AM == 0) %>%
  ggplot(aes(x = ac, y = Pop, colour = as.character(ec))) +
  geom_line(linewidth = 3) +
  ylim(0, 45) +
  scale_color_manual(values = c("0.7" = "#FB7E00", "1" = "#79B4B0", "1.3" = "#9FC089")) +
  theme_lp
emf("canni_1_sp.emf", width=6, height=6)
plot(Plot_canni)
dev.off()

Plot_canni <- Data_canni %>%
  filter(Cycle_id == "Mean", State == "F_total", AM == 0.1) %>%
  ggplot(aes(x = ac, y = Pop, colour = as.character(ec))) +
  geom_line(linewidth = 3) +
  ylim(0, 45) +
  scale_color_manual(values = c("0.7" = "#FB7E00", "1" = "#79B4B0", "1.3" = "#9FC089")) +
  theme_lp

emf("canni_2_sp.emf", width=6, height=6)
plot(Plot_canni)
dev.off()

Plot_igp <- Data_igp %>%
  filter(Cycle_id == "Mean", State == "F_total" | State == "M_total") %>%
  ggplot(aes(x = ac, y = Pop, colour = State, linetype = as.character(eigp))) +
  geom_line(linewidth = 3) +
  scale_color_manual(values = c("F_total" = "#FB7E00", "M_total" = "#9FC089")) +
  scale_linetype_manual(values = c("0.8" = "dashed", "1.2" = "solid")) +
  theme_lp

Plot_igp <- Data_igp %>%
  filter(Cycle_id == "Mean", State == "F_total" | State == "M_total", eigp == 0.8, ac >= 0) %>%
  ggplot(aes(x = ac, y = Pop, colour = State)) +
  geom_line(linewidth = 3) +
  ylim(0, 41) +
  scale_color_manual(values = c("F_total" = "#FB7E00", "M_total" = "#9FC089")) +
  theme_lp

Plot_igp <- Data_igp %>%
  filter(Cycle_id == "Mean", State == "F_total" | State == "M_total") %>%
  ggplot(aes(x = ac, y = Pop, colour = State)) +
  geom_line(data = function(d) d %>% filter(eigp == 1.2), aes(linetype = "solid"), linewidth = 3) +
  geom_line(data = function(d) d %>% filter(eigp == 0.8), aes(linetype = "dashed"), linewidth = 3) +
  scale_color_manual(values = c("F_total" = "#FB7E00", "M_total" = "#9FC089")) +
  scale_linetype_manual(values = c("solid" = "solid", "dashed" = "dashed")) +
  theme_lp

emf("eigp0.8_yes0.emf", width=6, height=6)
plot(Plot_igp)
dev.off()

###### Plot agg thres on hm

Plot <- Data_hr %>%
  filter(Cycle_id == "Mean", State == "F_total") %>%
  ggplot(aes(x = eigp, y = ac, fill = Pop)) +
  geom_tile() +
  scale_fill_viridis(name = "Population size",
                     guide = guide_colorbar(
                       barwidth = 1,
                       barheight = 20)) +
  # 疊加 threshold 線條
  geom_line(data = Thres,
            aes(x = eigp,
                y = as.numeric(Thres_value),
                linetype = Thres_type),
            color = "#79B4B0",
            linewidth = 4,
            inherit.aes = FALSE,
            show.legend = FALSE) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  coord_fixed(ratio = 0.6/0.005) +
  theme_hm

png("plot.png", width=4000, height=3000, res=300)
plot(Plot)
dev.off()
