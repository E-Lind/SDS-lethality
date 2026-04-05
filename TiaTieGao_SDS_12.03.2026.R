library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)
library(purrr)
library(tibble)
library(tidyverse)

Gao <- list(
  SDS0.01percent = c(-0.560395051,	-3.157077068,	0.238584032,	2.996171559),
  SDS0.03percent = c(-3.118237807,	-3.157077068,	-0.4549742,	3.467791156),
  SDS0.1percent = c(-12.23991566,	-11.42429118,	7.107584753,	6.230927149),
  SDS0.3percent = c(-2.74094213,	-4.011540809,	2.080674693,	11.20790102),
  ctrl = c(11.10248016,	22.193863,	100)
)

Tia <- list(
  SDS0.01percent = c(26.52115779,	5.184459803,	3.055184146,	1.116739798),
  SDS0.03percent = c(2.010633824,	0.681092007,	0.128685587,	-0.103576204),
  SDS0.1percent = c(1.571219625,	-0.973616316,	-1.140593711,	-7.523398806),
  SDS0.3percent = c(0.666026377,	1.587540724,	-2.961023961,	2.347099552),
  ctrl = c(100,	91.02088473,	71.44435447)
)

Tie <- list(
  SDS0.01percent = c(-0.232439481,	0.515902262,	-1.135397286,	-0.768441831),
  SDS0.03percent = c(0.037623242,	-1.489983456,	-0.970473486,	-1.529152859),
  SDS0.1percent = c(4.358626803,	-2.898020399,	-5.951172247,	-6.215050328),
  SDS0.3percent = c(12.32650789,	5.008014266,	1.435352447,	2.23317133),
  ctrl = c(94.50391436,	73.23286725,	100)
)

# ---------------------------
# 1. Alle Datensätze bündeln
# ---------------------------
all_data <- list(
  Gao = Gao,
  Tia = Tia,
  Tie = Tie
)

# ---------------------------
# 2. DataFrame erstellen
# ---------------------------
df <- imap_dfr(all_data, function(dataset, dataset_name){
  imap_dfr(dataset, function(values, compound){
    tibble(
      Dataset = dataset_name,
      Compound = compound,
      Wert = values
    )
  })
})

# Reihenfolge der Compounds festlegen
df$Compound <- factor(df$Compound,
                      levels = c("ctrl",
                                 "SDS0.01percent",
                                 "SDS0.03percent",
                                 "SDS0.1percent",
                                 "SDS0.3percent"))

# ---------------------------
# 3. Plot
# ---------------------------
ggplot(df, aes(x = Compound, y = Wert, colour = Dataset)) +
  
  geom_jitter(position = position_jitterdodge(jitter.width = 0.15,
                                              dodge.width = 0.6),
              size = 3) +
  
  stat_summary(aes(group = Dataset),
               fun = mean,
               geom = "crossbar",
               position = position_dodge(width = 0.6),
               width = 0.5) +
  
  stat_summary(aes(group = Dataset),
               fun.data = mean_sdl,
               fun.args = list(mult = 1),
               geom = "errorbar",
               position = position_dodge(width = 0.6),
               width = 0.25) +
  
  scale_x_discrete(labels = c(
    ctrl = "Control",
    SDS0.01percent = "0,01%",
    SDS0.03percent = "0,03%",
    SDS0.1percent = "0,1%",
    SDS0.3percent = "0,3%"
  )) +
  
  scale_colour_discrete(
    name = NULL,
    labels = c(
      Gao = "Gaoua",
      Tia = "Tiassale",
      Tie = "Tiefora"
    )
  ) +
  
  labs(x = "SDS",
       y = "Normalised FI after 48h") +
  theme_bw() +
  theme(
    text = element_text(size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
    
    panel.grid.major.y = element_line(color = "gray80", linewidth = 0.3),
    panel.grid.minor.y = element_line(color = "gray90", linewidth = 0.15),
    
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank()
  )