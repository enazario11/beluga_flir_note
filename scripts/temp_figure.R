#libraries 
library(tidyverse)
library(here)
library(MetBrewer)
library(tidyquant)
library(patchwork)
library(ggdist)

#data
bel_dat <- read.csv(here("data/beluga.csv")) %>% filter(Trial_type == "rest")
dolph_dat <- read.csv(here("data/dolphin.csv")) %>% filter(Trial_type == "rest")

#count sample sizes 
temp_bel <- bel_dat %>% mutate(un_id = paste0(Animal, Date))
temp_dolph <- dolph_dat %>% mutate(un_id = paste0(Animal, Date))

  #DR/DF
temp_bel %>% filter(Window_location == "DR") %>% summarise(sample_size = length(unique(un_id)))
temp_dolph %>% filter(Window_location == "DF") %>% summarise(sample_size = length(unique(un_id)))

  #flank
temp_bel %>% filter(Window_location == "Flank") %>% summarise(sample_size = length(unique(un_id)))
temp_dolph %>% filter(Window_location == "Flank") %>% summarise(sample_size = length(unique(un_id)))

#merge dataframes
all_dat <- rbind(bel_dat, dolph_dat)
all_dat <- all_dat %>% filter(Species == "Beluga")

#put into long format to get a column of all means, mins, and maxs
#remove duplicates and create new dfs for mean and max values
all_dat_mean <- all_dat %>%
  pivot_longer(cols = contains("mean"), names_to = "mean_spot_n", values_to = "mean_values") %>%
  subset(select = c(Species, Animal, Date, Window_location, Trial_type, Spot_number, Image_time, Ref_spot, mean_spot_n, mean_values)) %>%
  mutate(id = paste0(Animal, "_", Window_location, "_", Date, "_", mean_spot_n)) %>%
  distinct(id, .keep_all = TRUE) 

all_dat_max <- all_dat %>%
  pivot_longer(cols = contains("max"), names_to = "max_spot_n", values_to = "max_values") %>%
  subset(select = c(Species, Animal, Date, Window_location, Trial_type, Spot_number, Image_time, Ref_spot, max_spot_n, max_values)) %>%
  mutate(id = paste0(Animal, "_", Window_location, "_", Date, "_", max_spot_n)) %>%
  distinct(id, .keep_all = TRUE)

#plot -- mean w/ points 
mean_points <- ggplot(all_dat_mean, aes(Species, mean_values, color = Window_location, group = Window_location)) +
  geom_point(size = 4, alpha = 0.6, position = position_jitter(width = 0.15)) + 
  theme_minimal()+
  ylab("Mean spot temperature (°C)")+
  xlab("")+
  labs(color = "Window location")+
  scale_color_manual(values = met.brewer("Egypt", n = 3))+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "top", 
        legend.justification = "left")

#plots -- max w/ points
max_points <- ggplot(all_dat_max, aes(Species, max_values, color = Window_location, group = Window_location)) +
  geom_point(size = 4, alpha = 0.6, position = position_jitter(width = 0.15)) + 
  theme_minimal()+
  ylab("Max spot temperature (°C)")+
  xlab("")+
  labs(color = "Window location")+
  scale_color_manual(values = met.brewer("Egypt", n = 3))+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "none")

points_fig <- mean_points/max_points
#ggsave("figs/points_fig.png", points_fig, height = 9, width = 6, units = c("in"))

#summarize dataframes
#means
ref_dat <- all_dat %>% 
  group_by(Species) %>% 
  summarise(mean_spot = mean(Ref_spot, na.r = TRUE), 
            sd_spot = sd(Ref_spot, na.rm = TRUE)) %>%
  mutate(Window_location = "Control")

dat_mean_sum <- all_dat_mean %>%
  group_by(Species, Window_location) %>%
  summarise(mean_spot = mean(mean_values, na.rm = TRUE), 
            sd_spot = sd(mean_values, na.rm = TRUE))

dat_mean_sum <- rbind(dat_mean_sum, ref_dat)

#maxs
dat_max_sum <- all_dat_max %>%
  group_by(Species, Window_location) %>%
  summarise(mean_spot = mean(max_values, na.rm = TRUE), 
            sd_spot = sd(max_values, na.rm = TRUE))

dat_max_sum <- rbind(dat_max_sum, ref_dat)

#plot -- mean w/ errorbars
mean_sum <- ggplot(dat_mean_sum, aes(x = Species, color = Window_location, group = Window_location)) +
  geom_errorbar(aes(ymin= mean_spot - 2*sd_spot, ymax = mean_spot + 2*sd_spot), width = 0, size = 1, position = position_dodge(width = 0.3))+
  geom_point(aes(y = mean_spot), size = 6, position = position_dodge(width = 0.3)) + 
  theme_minimal()+
  ylab("Mean spot temperature (°C)")+
  xlab("")+
  labs(color = "Thermal window location")+
  ylim(10, 35)+
  scale_color_manual(values = c("#0B035D","#6A0EA8", "#CD287F", "#FD8B0B"))+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "top", 
        legend.justification = "left")

#plot -- max w/ errorbars
max_sum <- ggplot(dat_max_sum, aes(x = Species, color = Window_location, group = Window_location)) +
  geom_errorbar(aes(ymin= mean_spot - 2*sd_spot, ymax = mean_spot + 2*sd_spot), width = 0, size = 1, position = position_dodge(width = 0.3))+
  geom_point(aes(y = mean_spot), size = 6, position = position_dodge(width = 0.3)) + 
  theme_minimal()+
  ylab("Max spot temperature (°C)")+
  xlab("")+
  labs(color = "Thermal window location")+
  scale_color_manual(values = c("#0B035D","#6A0EA8", "#CD287F", "#FD8B0B"))+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "none")

sum_fig <- mean_sum/max_sum

#ggsave("figs/sum_fig.png", sum_fig, height = 9, width = 7, units = c("in"))

#plot -- point + sd spot numbers 
dat_num_sum <- all_dat_mean %>%
  group_by(Species, Window_location) %>%
  summarise(mean_spot = mean(Spot_number, na.rm = TRUE), 
            sd_spot = sd(Spot_number, na.rm = TRUE), 
            n = n())

spot_num <- ggplot(dat_num_sum, aes(Window_location, mean_spot, color = Window_location)) + 
  geom_errorbar(aes(ymin= mean_spot - sd_spot, ymax = mean_spot + sd_spot), width = 0, size = 1, position = position_dodge(width = 0.3))+
  geom_point(aes(y = mean_spot), size = 6, position = position_dodge(width = 0.3)) + 
  theme_minimal()+
  ylab("Mean number of thermal windows")+
  xlab("")+
  labs(color = "Thermal window location")+
  scale_color_manual(values = c("#E93B71", "#FF6E46"))+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "none")

#plot -- raincloud means 
temp_win <- all_dat_mean %>% subset(select= c(Window_location, mean_values))
temp_ref <- all_dat_mean %>% group_by(Animal, Date, Window_location) %>% summarise(mean_ref = mean(Ref_spot, na.rm = TRUE))
temp_ref <- temp_ref %>% subset(select = c(mean_ref, Window_location)) %>% mutate(Window_location = paste("Control:", Window_location, sep = " "))
colnames(temp_ref) <- c("mean_values", "Window_location")

mean_dat_rain <- rbind(temp_win, temp_ref) %>% mutate(Window_location = as.factor(Window_location))
mean_dat_rain$Window_location <- fct_relevel(mean_dat_rain$Window_location, c("Control: DR", "DR", "Control: Flank", "Flank"))

mean_dat_rain %>% group_by(Window_location) %>% summarise(mean_temp = mean(mean_values, na.rm = TRUE), 
                                                          sd_temp = sd(mean_values, na.rm = TRUE))

mean_rain <- ggplot(mean_dat_rain, aes(Window_location, mean_values, color = Window_location, fill = Window_location)) + 
  stat_halfeye(adjust = 0.5, width = 0.4, .width = 0, point_colour = NA, alpha = 0.9, slab_linewidth = 2) + 
  stat_dots(side = "left", dotsize = 3, justification = 1.05, binwidth = 0.1, alpha = 0.6)+
  scale_color_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  scale_fill_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  ylab("Mean spot temperature (°C)")+
  xlab("")+
  theme_minimal()+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "none")
  
# plot -- raincloud max
temp_win <- all_dat_max %>% subset(select= c(Window_location, max_values))
temp_ref <- all_dat_max %>% group_by(Animal, Date, Window_location) %>% summarise(mean_ref = mean(Ref_spot, na.rm = TRUE))
temp_ref <- temp_ref %>% subset(select = c(mean_ref, Window_location)) %>% mutate(Window_location = paste("Control:", Window_location, sep = " "))
colnames(temp_ref) <- c("max_values", "Window_location")

max_dat_rain <- rbind(temp_win, temp_ref) %>% mutate(Window_location = as.factor(Window_location))
max_dat_rain$Window_location <- fct_relevel(mean_dat_rain$Window_location, c("Control: DR", "DR", "Control: Flank", "Flank"))

max_dat_rain %>% group_by(Window_location) %>% summarise(mean_temp = mean(max_values, na.rm = TRUE), 
                                                         sd_temp = sd(max_values, na.rm = TRUE))
                                                          
max_rain <- ggplot(max_dat_rain, aes(Window_location, max_values, color = Window_location, fill = Window_location)) + 
  stat_halfeye(adjust = 0.5, width = 0.4, .width = 0, point_colour = NA, alpha = 0.9, slab_linewidth = 2) + 
  stat_dots(side = "left", dotsize = 6, justification = 1.05, binwidth = 0.1, alpha = 0.6)+
  scale_color_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  scale_fill_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  ylab("Max spot temperature (°C)")+
  #ylim(15, 23)+
  xlab("")+
  theme_minimal()+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "none")

#all plots 
all_plots <- spot_num/mean_rain/max_rain
ggsave(here("figs/sum_fig.png"), all_plots, height = 11.5, width = 6, units = c("in"))

#summary stats for methods 
#n trials
bel_dat %>% mutate(n_trial = paste(Animal, Date, Window_location, sep = "_")) %>% group_by(Window_location) %>% summarise(n = length(unique(n_trial)))

#n thermal windows
all_dat_mean %>% group_by(Window_location) %>% summarise(n = length(unique(id)))

#n control measurements per window location
temp_ref %>% group_by(Window_location) %>% summarise(n = n())

#mean mean temp of DR and DR control
mean_dat_rain %>% group_by(Window_location) %>% summarise(mean_t = mean(mean_values, na.rm = TRUE), 
                                                          sd_t = sd(mean_values, na.rm = TRUE))
#mean max temp of flank and flank control
max_dat_rain %>% group_by(Window_location) %>% summarise(mean_t = mean(max_values, na.rm = TRUE), 
                                                         sd_t = sd(max_values, na.rm = TRUE))
                                                          
