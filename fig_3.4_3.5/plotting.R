#### plotting

rm(list=ls())
#setwd("~/GitHub/rds files/0420_numeric_invasion")

library("tidyverse")
library(devEMF)


Data <- rbind(read_rds("min_ini_invade_0621_1"),
              read_rds("min_ini_invade_0621_2"),
              read_rds("min_ini_invade_0621_3"),
              read_rds("min_ini_invade_0621_4"),
              read_rds("min_ini_invade_0621_5"),
              read_rds("min_ini_invade_0621_6"),
              read_rds("min_ini_invade_0621_7"),
              read_rds("min_ini_invade_0621_8"),
              read_rds("min_ini_invade_0621_9"),
              read_rds("min_ini_invade_0621_10"),
              read_rds("min_ini_invade_0621_11"),
              read_rds("min_ini_invade_0621_12"),
              read_rds("min_ini_invade_0621_13"),
              read_rds("min_ini_invade_0621_14"),
              read_rds("min_ini_invade_0621_15"),
              read_rds("min_ini_invade_0621_16"),
              read_rds("min_ini_invade_0621_17"),
              read_rds("min_ini_invade_0621_18"),
              read_rds("min_ini_invade_0621_19"),
              read_rds("min_ini_invade_0621_20")
)



Plot <- Data %>%
  ggplot(aes(x = ac, y = as.numeric(Prop_min_ini),
            color = as.factor(eigp))) +
  geom_line(linewidth = 3) +
  theme_classic() +
  labs(x = "Non-selective aggression",
       y = "Minimum FAW - MStbr initail populational ratio for invasion",
       color = "IGP effect") +
  scale_color_manual(values = c("0.7" = "#FB7E00", "0.8" = "#FFCC3F", "0.9" = "#79B4B0", "1" = "#9FC089")) +
  ylim(0, 2) +
  theme_classic() +
  theme(
    legend.position = "none",
    panel.background = element_blank(),
    panel.grid = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 20)
  )

emf("plot.emf", width=8, height=16)
plot(Plot)
dev.off()
