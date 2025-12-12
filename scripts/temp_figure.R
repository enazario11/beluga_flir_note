#libraries 
library(tidyverse)
library(here)
library(MetBrewer)
library(tidyquant)
library(patchwork)
library(ggdist)
library(emmeans)
library(glmmTMB)
library(DHARMa)

#data
bel_dat <- read.csv(here("data/beluga_rev.csv")) %>% filter(Trial_type == "rest")
dolph_dat <- read.csv(here("data/dolphin.csv")) %>% filter(Trial_type == "rest")

#count sample sizes 
temp_bel <- bel_dat %>% mutate(un_id = paste0(Animal, Date))
#temp_dolph <- dolph_dat %>% mutate(un_id = paste0(Animal, Date))

  #DR/DF
temp_bel %>% filter(Window_location == "DR") %>% summarise(sample_size = length(unique(un_id)))
#temp_dolph %>% filter(Window_location == "DF") %>% summarise(sample_size = length(unique(un_id)))

  #flank
temp_bel %>% filter(Window_location == "Flank") %>% summarise(sample_size = length(unique(un_id)))
#temp_dolph %>% filter(Window_location == "Flank") %>% summarise(sample_size = length(unique(un_id)))

#merge dataframes
all_dat <- rbind(bel_dat, dolph_dat)
all_dat <- all_dat %>% filter(Species == "Beluga")

all_dat <- all_dat %>% mutate(time_format = hms(Image_time), 
                              time_hour = hour(time_format), 
                              id_mod = paste(Animal, Date, time_hour))

#put into long format to get a column of all means, mins, and maxs
#remove duplicates and create new dfs for mean and max values
all_dat_mean <- all_dat %>%
  pivot_longer(cols = contains("mean"), names_to = "mean_spot_n", values_to = "mean_values") %>%
  subset(select = c(Species, Animal, Date, Window_location, Trial_type, Spot_number, Image_time, Ref_spot, mean_spot_n, mean_values, id_mod)) %>%
  mutate(id = paste0(Animal, "_", Window_location, "_", Date, "_", mean_spot_n)) %>%
  distinct(id, .keep_all = TRUE) 

all_dat_max <- all_dat %>%
  pivot_longer(cols = contains("max"), names_to = "max_spot_n", values_to = "max_values") %>%
  subset(select = c(Species, Animal, Date, Window_location, Trial_type, Spot_number, Image_time, Ref_spot, max_spot_n, max_values, id_mod)) %>%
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
  mutate(Window_location = "Baseline")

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

#plot -- means 
temp_win <- all_dat_mean %>% subset(select= c(Window_location, mean_values))
temp_ref <- all_dat_mean %>% group_by(Animal, Date, Window_location) %>% summarise(mean_ref = mean(Ref_spot, na.rm = TRUE))
temp_ref <- temp_ref %>% subset(select = c(mean_ref, Window_location)) %>% mutate(Window_location = paste("Baseline:", Window_location, sep = " "))
colnames(temp_ref) <- c("mean_values", "Window_location")

mean_dat_rain <- rbind(temp_win, temp_ref) %>% mutate(Window_location = as.factor(Window_location))
mean_dat_rain$Window_location <- fct_relevel(mean_dat_rain$Window_location, c("Baseline: DR", "DR", "Baseline: Flank", "Flank"))

mean_dot <- mean_dat_rain %>% 
  group_by(Window_location) %>% 
  summarise(mean_temp = mean(mean_values, na.rm = TRUE), 
                        sd_temp = sd(mean_values, na.rm = TRUE)) %>%
  ggplot(aes(Window_location, mean_temp, color = Window_location, fill = Window_location)) + 
  #stat_halfeye(adjust = 0.5, width = 0.4, .width = 0, point_colour = NA, alpha = 0.9, slab_linewidth = 2) + 
  #stat_dots(side = "left", dotsize = 3, justification = 1.05, binwidth = 0.1, alpha = 0.6)+
  geom_errorbar(aes(ymin= mean_temp - sd_temp, ymax = mean_temp + sd_temp), width = 0, size = 1, position = position_dodge(width = 0.3))+
  geom_point(aes(y = mean_temp), size = 6, position = position_dodge(width = 0.3)) + 
  scale_color_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  scale_fill_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  ylab("Mean spot temperature (°C)")+
  xlab("")+
  scale_y_continuous(limits = c(15,26), breaks = c(15, 17, 19, 21, 23, 25))+
  scale_x_discrete(labels = c("Baseline: DR", "TW: DR", "Baseline: Flank", "TW: Flank")) +
  theme_minimal()+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "none")

# plot -- max
temp_win <- all_dat_max %>% subset(select= c(Window_location, max_values))
temp_ref <- all_dat_max %>% group_by(Animal, Date, Window_location) %>% summarise(mean_ref = mean(Ref_spot, na.rm = TRUE))
temp_ref <- temp_ref %>% subset(select = c(mean_ref, Window_location)) %>% mutate(Window_location = paste("Baseline:", Window_location, sep = " "))
colnames(temp_ref) <- c("max_values", "Window_location")

max_dat_rain <- rbind(temp_win, temp_ref) %>% mutate(Window_location = as.factor(Window_location))
max_dat_rain$Window_location <- fct_relevel(max_dat_rain$Window_location, c("Baseline: DR", "DR", "Baseline: Flank", "Flank"))

max_dot <- max_dat_rain %>% 
  group_by(Window_location) %>% 
  summarise(mean_temp = mean(max_values, na.rm = TRUE),
            sd_temp = sd(max_values, na.rm = TRUE)) %>%
  ggplot(aes(Window_location, mean_temp, color = Window_location, fill = Window_location)) + 
  #stat_halfeye(adjust = 0.5, width = 0.4, .width = 0, point_colour = NA, alpha = 0.9, slab_linewidth = 2) + 
  #stat_dots(side = "left", dotsize = 6, justification = 1.05, binwidth = 0.1, alpha = 0.6)+
  geom_errorbar(aes(ymin= mean_temp - sd_temp, ymax = mean_temp + sd_temp), width = 0, size = 1, position = position_dodge(width = 0.3))+
  geom_point(aes(y = mean_temp), size = 6, position = position_dodge(width = 0.3)) + 
  scale_color_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  scale_fill_manual(values = c("#104A98", "#E93B71", "#7F2278", "#FF6E46"))+
  ylab("Max spot temperature (°C)")+
  scale_y_continuous(limits = c(15,26), breaks = c(15, 17, 19, 21, 23, 25))+
  scale_x_discrete(labels = c("Baseline: DR", "TW: DR", "Baseline: Flank", "TW: Flank")) +
  xlab("")+
  theme_minimal()+
  theme(axis.title = element_text(size = 16), 
        axis.text = element_text(size = 14, color = "black"), 
        legend.title = element_text(size = 16), 
        legend.text = element_text(size = 14), 
        legend.position = "none")

#all plots 
all_plots <- spot_num/mean_dot/max_dot
ggsave(here("figs/sum_fig.png"), all_plots, height = 11.5, width = 6, units = c("in"))

#summary stats for methods 
#n trials
bel_dat %>% mutate(n_trial = paste(Animal, Date, Window_location, sep = "_")) %>% group_by(Window_location) %>% summarise(n = length(unique(n_trial)))

#n thermal windows
all_dat_mean %>% group_by(Window_location) %>% summarise(n = length(unique(id)))

#n Baseline measurements per window location
temp_ref %>% group_by(Window_location) %>% summarise(n = n())

#mean mean temp of DR and DR Baseline
mean_dat_rain %>% group_by(Window_location) %>% summarise(mean_t = mean(mean_values, na.rm = TRUE), 
                                                          sd_t = sd(mean_values, na.rm = TRUE))
#mean max temp of flank and flank Baseline
max_dat_rain %>% group_by(Window_location) %>% summarise(mean_t = mean(max_values, na.rm = TRUE), 
                                                         sd_t = sd(max_values, na.rm = TRUE))
                                                          
### supporting statistics: temp diffs between TW and Baseline regions ####
#mean temperature all
mean_mod_df <- all_dat_mean %>% subset(select= c(Animal, Window_location, mean_values, id_mod))
temp_ref_mod <- all_dat_mean %>% group_by(Animal, id_mod, Window_location) %>% summarise(mean_ref = mean(Ref_spot, na.rm = TRUE))
temp_ref_mod <- temp_ref_mod %>% subset(select = c(Animal, Window_location, mean_ref, id_mod)) %>% mutate(Window_location = paste("Baseline:", Window_location, sep = " "))
colnames(temp_ref_mod) <- c("Animal", "Window_location", "mean_values", "id_mod")

mean_mod_df <- rbind(mean_mod_df, temp_ref_mod)
mean_mod_df <- mean_mod_df %>% 
  mutate(tw_Baseline = ifelse(str_detect(Window_location, "Baseline"), "Baseline", "TW"), 
         body_region = ifelse(str_detect(Window_location, "DR"), "DR", "Flank"))

mean_mod <- glmmTMB(mean_values ~ body_region*tw_Baseline + Animal + (1|id_mod), 
    data = mean_mod_df, 
    family = "gaussian")
summary(mean_mod)
r_mod <- simulateResiduals(mean_mod)
plot(r_mod)

em_mean <- emmeans(mean_mod, c("body_region", "tw_Baseline"))
contrast(em_mean, "pairwise", adjust = "Tukey")

#mean temp -- DR
mean_mod_dr <- glmmTMB(mean_values ~ tw_Baseline + Animal + (1|id_mod), 
                  data = filter(mean_mod_df, body_region == "DR"), 
                  family = "gaussian")
summary(mean_mod_dr)
r_mod <- simulateResiduals(mean_mod_dr)
plot(r_mod)

em_mean_dr <- emmeans(mean_mod_dr, "tw_Baseline")
contrast(em_mean_dr, "pairwise", adjust = "Tukey")

#mean temp -- flank
mean_mod_f <- glmmTMB(mean_values ~ tw_Baseline + Animal + (1|id_mod), 
                 data = filter(mean_mod_df, body_region == "Flank"), 
                 family = "gaussian")
summary(mean_mod_f)
r_mod <- simulateResiduals(mean_mod_f)
plot(r_mod)

em_mean_f <- emmeans(mean_mod_f, "tw_Baseline")
contrast(em_mean_f, "pairwise", adjust = "Tukey")

#max temperature all
max_mod_df <- all_dat_max %>% subset(select= c(Animal, Window_location, max_values, id_mod))
temp_ref_mod <- all_dat_max %>% group_by(Animal, id_mod, Window_location) %>% summarise(mean_ref = mean(Ref_spot, na.rm = TRUE))
temp_ref_mod <- temp_ref_mod %>% subset(select = c(Animal, Window_location, mean_ref, id_mod)) %>% mutate(Window_location = paste("Baseline:", Window_location, sep = " "))
colnames(temp_ref_mod) <- c("Animal", "Window_location", "max_values", "id_mod")

max_mod_df <- rbind(max_mod_df, temp_ref_mod)
max_mod_df <- max_mod_df %>% 
  mutate(tw_Baseline = ifelse(str_detect(Window_location, "Baseline"), "Baseline", "TW"), 
         body_region = ifelse(str_detect(Window_location, "DR"), "DR", "Flank"))

max_mod <- glmmTMB(max_values ~ body_region*tw_Baseline + Animal + (1|id_mod), 
                data = max_mod_df, 
                family = "gaussian")
summary(max_mod)
r_mod <- simulateResiduals(max_mod)
plot(r_mod)

em_max <- emmeans(max_mod, c("body_region", "tw_Baseline"))
contrast(em_max, "pairwise", adjust = "Tukey")

#max temp -- DR
max_mod_dr <- glmmTMB(max_values ~ tw_Baseline + Animal + (1|id_mod), 
               data = filter(max_mod_df, body_region == "DR"), 
               family = "gaussian")
summary(max_mod_dr)
r_mod <- simulateResiduals(max_mod_dr)
plot(r_mod)

em_max_dr <- emmeans(max_mod_dr, "tw_Baseline")
contrast(em_max_dr, "pairwise", adjust = "Tukey")

#max temp -- flank
max_mod_f <- glmmTMB(max_values ~ tw_Baseline + Animal + (1|id_mod), 
               data = filter(max_mod_df, body_region == "Flank"), 
               family = "gaussian")
summary(max_mod_f)
r_mod <- simulateResiduals(max_mod_f)
plot(r_mod)

em_max_f <- emmeans(max_mod_f, "tw_Baseline")
contrast(em_max_f, "pairwise", adjust = "Tukey")

