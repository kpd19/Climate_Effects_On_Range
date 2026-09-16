library(tidyverse)
library(geosphere)
library(cowplot)
library(gridExtra)

`%ni%` <- Negate(`%in%`)

all_geo2 <- st_read("../landscape/gadm/all_geo2.shp")

habitat_features <- read_csv("../landscape/data/all_habitat_features.csv")
population_records <- read_csv("data/population_records_1947-2025.csv")

habitat_features <- habitat_features %>% select(lat,lon, elev2)

habitat_features <- habitat_features %>% mutate(lat = round(lat,5),
                            lon = round(lon,5))
population_records <- population_records %>% mutate(lat = round(lat,5),
                                                lon = round(lon,5))

population_records2 <- merge(population_records, habitat_features, all.x = TRUE)

population_records2[population_records2$manual_id == 50223 & population_records2$source == "Defoliation surveys",]$elev2 <- 2604

population_records2 <- population_records2 %>% mutate(period = case_when(year <= 1984 ~ "1947-1984",
                                               year >= 1985 & year <= 2010 ~ "1985-2010",
                                               year >= 2011 & year <= 2025 ~ "2011-2025")) %>% 
  mutate(period2 = ifelse(year <= 2010, "1947-2010", "2011-2025"))

population_records2 <- population_records2[!duplicated(population_records2),]

population_records2 %>% count(period)

population_records2 %>% count(period2)

in1 <- c('Pheromone trapping',
         'Defoliation surveys', "Lab Collections")
in2 <- c('Pheromone trapping',
         'Defoliation surveys','iNaturalist', "Lab Collections")

bin <- 2

###################
#
# ELEVATION
# - With iNaturalist
#
###################

means_df <- population_records2 %>% filter(source %in% in2) %>%
  select(all_of(c('period2','elev2','lat'))) %>% 
  mutate(bin_lat = round(lat/bin)*bin,
         bin_elev = round(elev2/100)*100) %>% 
  mutate(n = 1) %>% 
  group_by(bin_lat,period2) %>% 
  summarize(mean_elev = mean(elev2),
            sd_elev = sd(elev2),
            mean_lat = mean(lat),
            sd_lat = sd(lat),
            sum_n = sum(n),
            max_elev = max(elev2),
            min_elev = min(elev2),
            med_elev = median(elev2)) %>% 
  mutate(period3 = case_when(period2 == '1947-2010' ~'p1',
                             period2 == '2011-2025' ~'p2')) %>% 
  select(-period2) 

means_df_p1 <- means_df %>% filter(period3 == 'p1') %>% rename(mean_elev_p1 = mean_elev,
                                                               mean_lat_p1 = mean_lat,
                                                               max_elev_p1 = max_elev,
                                                               min_elev_p1 = min_elev,
                                                               med_elev_p1 = med_elev,
                                                               n_p1 = sum_n) %>% select(-c(period3,sd_elev,sd_lat))

means_df_p2 <- means_df %>% filter(period3 == 'p2') %>% rename(mean_elev_p2 = mean_elev,
                                                               mean_lat_p2 = mean_lat,
                                                               max_elev_p2 = max_elev,
                                                               med_elev_p2 = med_elev,
                                                               min_elev_p2 = min_elev,
                                                               n_p2 = sum_n) %>% select(-c(period3,sd_elev,sd_lat))

means_df2 <- merge(means_df_p1,means_df_p2, all = TRUE)


means_df2 <- means_df2 %>% group_by(bin_lat) %>%
  mutate(max_both = max(max_elev_p1,max_elev_p2, na.rm = TRUE))

means_df2 %>% mutate(diff_mean = mean_elev_p2 - mean_elev_p1,
                     diff_max = max_elev_p2 - max_elev_p1,
                     diff_min = min_elev_p2 - min_elev_p1) %>%
  summarize(mean_diff = mean(diff_mean),
            sd_diff = sd(diff_mean),
            max_diff = mean(diff_max),
            min_diff = mean(diff_min))


means_df2 %>% arrange(desc(max_elev_p1)) %>% head(1) %>% pull(max_elev_p1)
means_df2 %>% arrange(desc(max_elev_p2)) %>% head(1) %>% pull(max_elev_p2)

means_df2 %>% arrange(min_elev_p1) %>% select(bin_lat,min_elev_p1) %>% head(10)
means_df2 %>% arrange(min_elev_p2) %>% select(bin_lat,min_elev_p2) %>% head(10)

means_df2 %>% mutate(diff_max_elev = max_elev_p2 - max_elev_p1,
                     diff_min_elev = min_elev_p2 - min_elev_p1) %>%
  select(bin_lat,max_elev_p1, max_elev_p2,diff_max_elev, 
         min_elev_p1, min_elev_p2,diff_min_elev) %>% 
  arrange(diff_min_elev)

diff_df2 <- means_df2 %>% mutate(diff = round(med_elev_p2 - med_elev_p1,0)) %>% select(bin_lat, diff) %>% 
  mutate(isneg = ifelse(diff  <= 0, TRUE, FALSE)) %>% mutate(label = ifelse(isneg == TRUE, paste0(diff,"m"), paste0("+",diff,"m")))

plt_elev <- population_records2 %>% filter(source %in% in2) %>%
  mutate(bin_lat = round(lat/bin)*bin,
         bin_elev = round(elev2/100)*100) %>% 
  mutate(bin_lat2 = case_when(period2 == "2011-2025" ~ bin_lat + 0.4,
                              period2 == "1947-2010" ~ bin_lat - 0.4)) %>% 
  ggplot() + aes(x = jitter(bin_lat2), y = elev2, group = interaction(period2,bin_lat2), color = period2) +
  geom_point(alpha = 0.5, size = 0.5) +
  geom_segment(data = means_df2, aes(x = bin_lat - 0.2, xend = bin_lat - 0.6, y = med_elev_p1),
               color = "black", inherit.aes = FALSE, size = 1.2) +
  geom_segment(data = means_df2, aes(x = bin_lat + 0.2, xend = bin_lat + 0.6, y = med_elev_p2),
               color = "black", inherit.aes = FALSE, size = 1.2) +
  #geom_boxplot(alpha = 0.4, width = 1, position = position_dodge(width = 1.8), outlier.size = 1, outlier.alpha = 0.5, outlier.shape = 20) +
  theme_classic(base_size = 15)  +
  scale_color_manual("", values = c("1947-2010" = "#6894E0", 
                                    "2011-2025" = '#d95f02')) +  
  ylab("Elevation (m)") + xlab(expression("Latitude")) +
  geom_segment(data = means_df2, aes(x = bin_lat, y = med_elev_p1, xend = bin_lat, yend = med_elev_p2),
               arrow = arrow(length = unit(0.2,'cm')), color = 'black', size = 0.75, alpha = 1, inherit.aes =FALSE) +
  geom_text(data = diff_df2, aes(x = bin_lat, y = 3850, label = label),
            color = 'black', size = 5, alpha = 1, inherit.aes = FALSE, hjust = 0) +
  theme(legend.position = 'top') +
  geom_text(data = means_df2, aes(x = bin_lat - 0.45, y = 4475, label = n_p1),
            color = '#6894E0', size = 3, alpha = 1, inherit.aes = FALSE, hjust = 0.5) +
  geom_text(data = means_df2, aes(x = bin_lat + 0.45, y = 4475, label = n_p2),
            color = '#d95f02', size = 3, alpha = 1, inherit.aes = FALSE, hjust = 0.5) +
  scale_x_continuous(breaks = c(seq(32,52,2)), labels = function(x) paste0(x, "\u00b0N"), limits = c(31.3,52.7)) +
  coord_flip() + 
  scale_y_continuous(limits = c(0,4500)) +
  guides(color = guide_legend(override.aes = list(size = 5)))

max_latitudes <- population_records2 %>%  group_by(period2) %>% filter(lat == max(lat)) %>% 
  select(source,period2,lat,lon,elev2)

# keeping the longitude the same, to only get northward expansion
distm(x = rbind(c(max_latitudes$lon[1], max_latitudes$lat[1]),c(max_latitudes$lon[1], max_latitudes$lat[6])))/1000

min_latitudes <- population_records2 %>%  group_by(period2) %>% filter(lat == min(lat)) %>% 
  select(source,period2,lat,lon)

distm(x = rbind(c(min_latitudes$lon[1], min_latitudes$lat[1]),c(min_latitudes$lon[1], min_latitudes$lat[2])))/1000

###################
#
# MAP
# - With iNaturalist
#
###################

obs_per_p3 <-  population_records2 %>% mutate(n = 1) %>% 
  group_by(lat_coord,lon_coord,period) %>% summarize(sum_n = sum(n))

obs_per_all_periods <- obs_per_p3 %>% mutate(period2 = recode(period, '1947-1984' = 'p0', '1985-2010' = "p1", 
                                                             '2011-2025' = 'p2')) %>% select(-period) %>% 
  pivot_wider(names_from = period2, values_from = sum_n) %>%  mutate_at(c('p0','p1','p2'), ~replace_na(.,0)) %>%
  mutate(bin = case_when(p0 == 0 & p1 >= 1 & p2 >= 1 ~ '1985-2010 and 2011-2025',
                         p0 >= 1 & p1 >= 1 & p2 == 0 ~ 'Pre-1985 and 1985-2010',
                         p0 >= 1 & p1 == 0 & p2 >= 1 ~ 'Pre-1985 and 2011-2025',
                         p0 >= 1 & p1 == 0 & p2 == 0 ~ "Pre-1985 only",
                         p0 == 0 & p1 == 0 & p2 >= 1 ~ "2011-2025 only",
                         p0 == 0 & p1 >= 1 & p2 == 0 ~ "1985-2010 only",
                         p0 >= 1 & p1 >= 1 & p2 >= 1 ~ "All three time periods")) %>% 
  mutate(bin = factor(bin, levels = c("All three time periods",
                                      "Pre-1985 only", 'Pre-1985 and 1985-2010', 'Pre-1985 and 2011-2025',
                                      "1985-2010 only", '1985-2010 and 2011-2025', "2011-2025 only"))) %>% 
  mutate(bin2 = case_when(bin == "Pre-1985 only" ~ "Early contraction (1947-1984 only)",
                          bin %in% c("1985-2010 only", 'Pre-1985 and 1985-2010') ~ "Late contraction (1947-2010 only)",
                          bin == "2011-2025 only" ~ "Expansion (2011-2025 only)",
                          bin %in% c('1985-2010 and 2011-2025','Pre-1985 and 2011-2025', "All three time periods") ~ "Present (1947-2010 and 2011-2025)")) %>% 
  mutate(bin2 = factor(bin2, levels = c("Present (1947-2010 and 2011-2025)",
                                        "Early contraction (1947-1984 only)",
                                        "Late contraction (1947-2010 only)",
                                        "Expansion (2011-2025 only)")))

obs_per_all_periods %>% ungroup() %>% count(bin)

obs_per_all_periods %>% ungroup() %>% count(bin2) %>% 
  mutate(sum_n = sum(n)) %>% mutate(p = n/sum_n*100)

num_each_class <- obs_per_all_periods %>% 
  ungroup() %>% count(bin)

pdf("figures/changes_all_periods2.pdf", height = 8, width = 12)
obs_per_all_periods %>% 
  ggplot() + 
  geom_sf(data = all_geo2, aes(geometry = geometry), fill = 'grey90', color = 'grey35')  + 
  geom_tile(aes(x = lon_coord, y = lat_coord, color = bin, fill = bin)) +
  theme_classic() + 
  scale_fill_brewer("", palette = "Set1")+
  scale_color_brewer("", palette = "Set1")+
  xlab("Longitude") + ylab("Latitude") +
  coord_sf(ylim = c(31.25,52.75), xlim = c(-127.125,-103.875)) + 
  facet_wrap(~bin,nrow = 2) + 
  theme(legend.position = 'top') + 
  geom_text(data = num_each_class, aes(x = -125, y = 32, label = paste0("n = ", n)), color = 'black')
dev.off()

plt_map <- obs_per_all_periods %>% 
  ggplot() + 
  geom_sf(data = all_geo2, aes(geometry = geometry), fill = 'grey90', color = 'grey35')  + 
  geom_tile(aes(x = lon_coord, y = lat_coord, color = bin2, fill = bin2)) +
  theme_classic(base_size = 15) + 
  scale_fill_manual("", values = c("Early contraction (1947-1984 only)" = "#8BC7FC", 
                                   "Late contraction (1947-2010 only)" = "#4561C3", 
                                   "Expansion (2011-2025 only)" = '#d95f02',
                                   'Present (1947-2010 and 2011-2025)' = '#FFCC33'))+
  scale_color_manual("", values = c("Early contraction (1947-1984 only)" = "#8BC7FC", 
                                    "Late contraction (1947-2010 only)" = "#4561C3", 
                                    "Expansion (2011-2025 only)" = '#d95f02',
                                    'Present (1947-2010 and 2011-2025)' = '#FFCC33'))+
  xlab("Longitude") + ylab("Latitude") +
  guides(color = guide_legend(nrow = 2, byrow = TRUE),
         fill = guide_legend(nrow = 2, byrow = TRUE)) +
  coord_sf(ylim = c(31.3,52.7), xlim = c(-127,-103))  + 
  theme(legend.position = 'top') + 
  xlab("Longitude") + ylab("Latitude") + 
  scale_y_continuous(breaks = c(seq(32,52,2)))

pdf("figures/option6_iNat.pdf",height = 10, width = 16)
plot_grid(plt_map,plt_elev, labels = c("A)", "B)"), label_fontface = "plain", align = "hv")
dev.off()

###################
#
# ELEVATION
# - Without iNaturalist
#
###################

means_df_noiNat <- population_records2 %>% filter(source %in% in1) %>%
  select(all_of(c('period2','elev2','lat'))) %>% 
  mutate(bin_lat = round(lat/bin)*bin,
         bin_elev = round(elev2/100)*100) %>% 
  mutate(n = 1) %>% 
  group_by(bin_lat,period2) %>% 
  summarize(mean_elev = mean(elev2),
            sd_elev = sd(elev2),
            mean_lat = mean(lat),
            sd_lat = sd(lat),
            sum_n = sum(n),
            max_elev = max(elev2),
            min_elev = min(elev2),
            med_elev = median(elev2)) %>% 
  mutate(period3 = case_when(period2 == '1947-2010' ~'p1',
                             period2 == '2011-2025' ~'p2')) %>% 
  select(-period2) 

means_df_p1_noiNat <- means_df_noiNat %>% filter(period3 == 'p1') %>% rename(mean_elev_p1 = mean_elev,
                                                               mean_lat_p1 = mean_lat,
                                                               max_elev_p1 = max_elev,
                                                               min_elev_p1 = min_elev,
                                                               med_elev_p1 = med_elev,
                                                               n_p1 = sum_n) %>% select(-c(period3,sd_elev,sd_lat))

means_df_p2_noiNat <- means_df_noiNat %>% filter(period3 == 'p2') %>% rename(mean_elev_p2 = mean_elev,
                                                               mean_lat_p2 = mean_lat,
                                                               max_elev_p2 = max_elev,
                                                               med_elev_p2 = med_elev,
                                                               min_elev_p2 = min_elev,
                                                               n_p2 = sum_n) %>% select(-c(period3,sd_elev,sd_lat))

means_df2_noiNat <- merge(means_df_p1_noiNat,means_df_p2_noiNat, all = TRUE)


means_df2_noiNat <- means_df2_noiNat %>% group_by(bin_lat) %>%
  mutate(max_both = max(max_elev_p1,max_elev_p2, na.rm = TRUE))

means_df2_noiNat %>% mutate(diff_mean = mean_elev_p2 - mean_elev_p1,
                     diff_max = max_elev_p2 - max_elev_p1,
                     diff_min = min_elev_p2 - min_elev_p1) %>%
  summarize(mean_diff = mean(diff_mean),
            sd_diff = sd(diff_mean),
            max_diff = mean(diff_max),
            min_diff = mean(diff_min))


means_df2_noiNat %>% arrange(desc(max_elev_p1)) %>% head(1) %>% pull(max_elev_p1)
means_df2_noiNat %>% arrange(desc(max_elev_p2)) %>% head(1) %>% pull(max_elev_p2)

means_df2_noiNat %>% arrange(min_elev_p1) %>% select(bin_lat,min_elev_p1) %>% head(10)
means_df2_noiNat %>% arrange(min_elev_p2) %>% select(bin_lat,min_elev_p2) %>% head(10)

means_df2_noiNat %>% mutate(diff_max_elev = max_elev_p2 - max_elev_p1,
                     diff_min_elev = min_elev_p2 - min_elev_p1) %>%
  select(bin_lat,max_elev_p1, max_elev_p2,diff_max_elev, 
         min_elev_p1, min_elev_p2,diff_min_elev)

diff_df2_noiNat <- means_df2_noiNat %>% mutate(diff = round(med_elev_p2 - med_elev_p1,0)) %>% select(bin_lat, diff) %>% 
  mutate(isneg = ifelse(diff  <= 0, TRUE, FALSE)) %>% mutate(label = ifelse(isneg == TRUE, paste0(diff,"m"), paste0("+",diff,"m")))

plt_elev_noiNat <- population_records2 %>% filter(source %in% in1) %>%
  mutate(bin_lat = round(lat/bin)*bin,
         bin_elev = round(elev2/100)*100) %>% 
  mutate(bin_lat2 = case_when(period2 == "2011-2025" ~ bin_lat + 0.4,
                              period2 == "1947-2010" ~ bin_lat - 0.4)) %>% 
  ggplot() + aes(x = jitter(bin_lat2), y = elev2, group = interaction(period2,bin_lat2), color = period2) +
  geom_point(alpha = 0.5, size = 0.5) +
  geom_segment(data = means_df2_noiNat, aes(x = bin_lat - 0.2, xend = bin_lat - 0.6, y = med_elev_p1),
               color = "black", inherit.aes = FALSE, size = 1.2) +
  geom_segment(data = means_df2_noiNat, aes(x = bin_lat + 0.2, xend = bin_lat + 0.6, y = med_elev_p2),
               color = "black", inherit.aes = FALSE, size = 1.2) +
  #geom_boxplot(alpha = 0.4, width = 1, position = position_dodge(width = 1.8), outlier.size = 1, outlier.alpha = 0.5, outlier.shape = 20) +
  theme_classic(base_size = 15)  +
  scale_color_manual("", values = c("1947-2010" = "#6894E0", 
                                    "2011-2025" = '#d95f02')) +  
  ylab("Elevation (m)") + xlab(expression("Latitude")) +
  geom_segment(data = means_df2_noiNat, aes(x = bin_lat, y = med_elev_p1, xend = bin_lat, yend = med_elev_p2),
               arrow = arrow(length = unit(0.2,'cm')), color = 'black', size = 0.75, alpha = 1, inherit.aes =FALSE) +
  geom_text(data = diff_df2_noiNat, aes(x = bin_lat, y = 3850, label = label),
            color = 'black', size = 5, alpha = 1, inherit.aes = FALSE, hjust = 0) +
  theme(legend.position = 'top') +
  geom_text(data = means_df2_noiNat, aes(x = bin_lat - 0.45, y = 4475, label = n_p1),
            color = '#6894E0', size = 3, alpha = 1, inherit.aes = FALSE, hjust = 0.5) +
  geom_text(data = means_df2_noiNat, aes(x = bin_lat + 0.45, y = 4475, label = n_p2),
            color = '#d95f02', size = 3, alpha = 1, inherit.aes = FALSE, hjust = 0.5) +
  scale_x_continuous(breaks = c(seq(32,52,2)), labels = function(x) paste0(x, "\u00b0N"), limits = c(31.3,52.7)) +
  coord_flip() + 
  scale_y_continuous(limits = c(0,4500)) +
  guides(color = guide_legend(override.aes = list(size = 5)))

max_latitudes_noiNat <- population_records2 %>%  filter(source %in% in1) %>% group_by(period2) %>% filter(lat == max(lat)) %>% 
  select(source,period2,lat,lon,elev2)

# keeping the longitude the same, to only get northward expansion
distm(x = rbind(c(max_latitudes_noiNat$lon[1], max_latitudes_noiNat$lat[1]),c(max_latitudes_noiNat$lon[1], max_latitudes_noiNat$lat[6])))/1000

min_latitudes_noiNat <- population_records2 %>%  filter(source %in% in1) %>%  group_by(period2) %>% filter(lat == min(lat)) %>% 
  select(source,period2,lat,lon)

distm(x = rbind(c(min_latitudes_noiNat$lon[1], min_latitudes_noiNat$lat[1]),c(min_latitudes_noiNat$lon[1], min_latitudes_noiNat$lat[2])))/1000

###################
#
# MAP
# - With iNaturalist
#
###################

obs_per_p3_noiNat <-  population_records2 %>% filter(source %in% in1) %>% mutate(n = 1) %>% 
  group_by(lat_coord,lon_coord,period) %>% summarize(sum_n = sum(n))

obs_per_all_periods_noiNat <- obs_per_p3_noiNat %>% mutate(period2 = recode(period, '1947-1984' = 'p0', '1985-2010' = "p1", 
                                                              '2011-2025' = 'p2')) %>% select(-period) %>% 
  pivot_wider(names_from = period2, values_from = sum_n) %>%  mutate_at(c('p0','p1','p2'), ~replace_na(.,0)) %>%
  mutate(bin = case_when(p0 == 0 & p1 >= 1 & p2 >= 1 ~ '1985-2010 and 2011-2025',
                         p0 >= 1 & p1 >= 1 & p2 == 0 ~ 'Pre-1985 and 1985-2010',
                         p0 >= 1 & p1 == 0 & p2 >= 1 ~ 'Pre-1985 and 2011-2025',
                         p0 >= 1 & p1 == 0 & p2 == 0 ~ "Pre-1985 only",
                         p0 == 0 & p1 == 0 & p2 >= 1 ~ "2011-2025 only",
                         p0 == 0 & p1 >= 1 & p2 == 0 ~ "1985-2010 only",
                         p0 >= 1 & p1 >= 1 & p2 >= 1 ~ "All three time periods")) %>% 
  mutate(bin = factor(bin, levels = c("All three time periods",
                                      "Pre-1985 only", 'Pre-1985 and 1985-2010', 'Pre-1985 and 2011-2025',
                                      "1985-2010 only", '1985-2010 and 2011-2025', "2011-2025 only"))) %>% 
  mutate(bin2 = case_when(bin == "Pre-1985 only" ~ "Early contraction (1947-1984 only)",
                          bin %in% c("1985-2010 only", 'Pre-1985 and 1985-2010') ~ "Late contraction (1947-2010 only)",
                          bin == "2011-2025 only" ~ "Expansion (2011-2025 only)",
                          bin %in% c('1985-2010 and 2011-2025','Pre-1985 and 2011-2025', "All three time periods") ~ "Present (1947-2010 and 2011-2025)")) %>% 
  mutate(bin2 = factor(bin2, levels = c("Present (1947-2010 and 2011-2025)",
                                        "Early contraction (1947-1984 only)",
                                        "Late contraction (1947-2010 only)",
                                        "Expansion (2011-2025 only)")))

obs_per_all_periods_noiNat %>% ungroup() %>% count(bin)

obs_per_all_periods_noiNat %>% ungroup() %>% count(bin2) %>%
  mutate(sum_n = sum(n)) %>% mutate(p = n/sum_n*100)

num_each_class_noiNat <- obs_per_all_periods_noiNat %>% 
  ungroup() %>% count(bin)

pdf("figures/changes_all_periods_noiNat.pdf", height = 8, width = 12)
obs_per_all_periods_noiNat %>% 
  ggplot() + 
  geom_sf(data = all_geo2, aes(geometry = geometry), fill = 'grey90', color = 'grey35')  + 
  geom_tile(aes(x = lon_coord, y = lat_coord, color = bin, fill = bin)) +
  theme_classic() + 
  scale_fill_brewer("", palette = "Set1")+
  scale_color_brewer("", palette = "Set1")+
  xlab("Longitude") + ylab("Latitude") +
  coord_sf(ylim = c(31.25,52.75), xlim = c(-127.125,-103.875)) + 
  facet_wrap(~bin,nrow = 2) + 
  theme(legend.position = 'top') + 
  geom_text(data = num_each_class, aes(x = -125, y = 32, label = paste0("n = ", n)), color = 'black')
dev.off()

plt_map_noiNat <- obs_per_all_periods_noiNat %>% 
  ggplot() + 
  geom_sf(data = all_geo2, aes(geometry = geometry), fill = 'grey90', color = 'grey35')  + 
  geom_tile(aes(x = lon_coord, y = lat_coord, color = bin2, fill = bin2)) +
  theme_classic(base_size = 15) + 
  scale_fill_manual("", values = c("Early contraction (1947-1984 only)" = "#8BC7FC", 
                                   "Late contraction (1947-2010 only)" = "#4561C3", 
                                   "Expansion (2011-2025 only)" = '#d95f02',
                                   'Present (1947-2010 and 2011-2025)' = '#FFCC33'))+
  scale_color_manual("", values = c("Early contraction (1947-1984 only)" = "#8BC7FC", 
                                    "Late contraction (1947-2010 only)" = "#4561C3", 
                                    "Expansion (2011-2025 only)" = '#d95f02',
                                    'Present (1947-2010 and 2011-2025)' = '#FFCC33'))+
  xlab("Longitude") + ylab("Latitude") +
  guides(color = guide_legend(nrow = 2, byrow = TRUE),
         fill = guide_legend(nrow = 2, byrow = TRUE)) +
  coord_sf(ylim = c(31.3,52.7), xlim = c(-127,-103))  + 
  theme(legend.position = 'top') + 
  xlab("Longitude") + ylab("Latitude") + 
  scale_y_continuous(breaks = c(seq(32,52,2)))

pdf("figures/option6_noiNat.pdf",height = 10, width = 16)
plot_grid(plt_map_noiNat,plt_elev_noiNat, labels = c("A)", "B)"), label_fontface = "plain", align = "hv")
dev.off()

##########
#END

means_df_noiNat <- population_records2 %>% filter(source %in% in1) %>%
  select(all_of(c('period','elev2','lat'))) %>% 
  mutate(bin_lat = round(lat/bin)*bin,
         bin_elev = round(elev2/100)*100) %>% 
  mutate(n = 1) %>% 
  group_by(bin_lat,period) %>% 
  summarize(mean_elev = mean(elev2),
            sd_elev = sd(elev2),
            mean_lat = mean(lat),
            sd_lat = sd(lat),
            sum_n = sum(n),
            max_elev = max(elev2),
            min_elev = min(elev2),
            med_elev = median(elev2)) %>% 
  mutate(period2 = ifelse(period == '1985-2010','p1','p2')) %>% 
  select(-period) 

means_df_p1_noiNat <- means_df_noiNat %>% filter(period2 == 'p1') %>% rename(mean_elev_p1 = mean_elev,
                                                               mean_lat_p1 = mean_lat,
                                                               max_elev_p1 = max_elev,
                                                               min_elev_p1 = min_elev,
                                                               med_elev_p1 = med_elev,
                                                               n_p1 = sum_n) %>% select(-c(period2,sd_elev,sd_lat))

means_df_p2_noiNat <- means_df_noiNat %>% filter(period2 == 'p2') %>% rename(mean_elev_p2 = mean_elev,
                                                               mean_lat_p2 = mean_lat,
                                                               max_elev_p2 = max_elev,
                                                               med_elev_p2 = med_elev,
                                                               min_elev_p2 = min_elev,
                                                               n_p2 = sum_n) %>% select(-c(period2,sd_elev,sd_lat))

means_df2_noiNat <- merge(means_df_p1_noiNat,means_df_p2_noiNat)

means_df2_noiNat <- means_df2_noiNat %>% group_by(bin_lat) %>% mutate(max_both = max(max_elev_p1,max_elev_p2))

sum(means_df2$n_p1)
sum(means_df2$n_p2)

means_df2_noiNat %>% mutate(diff_mean = mean_elev_p2 - mean_elev_p1,
                     diff_max = max_elev_p2 - max_elev_p1,
                     diff_min = min_elev_p2 - min_elev_p1) %>%
  summarize(mean_diff = mean(diff_mean),
            sd_diff = sd(diff_mean),
            max_diff = mean(diff_max),
            min_diff = mean(diff_min))


means_df2_noiNat %>% arrange(desc(max_elev_p1)) %>% head(1) %>% pull(max_elev_p1)
means_df2_noiNat %>% arrange(desc(max_elev_p2)) %>% head(1) %>% pull(max_elev_p2)

means_df2_noiNat %>% arrange(min_elev_p1) %>% select(bin_lat,min_elev_p1) %>% head(10)
means_df2_noiNat %>% arrange(min_elev_p2) %>% select(bin_lat,min_elev_p2) %>% head(10)

means_df2_noiNat %>% mutate(diff_max_elev = max_elev_p2 - max_elev_p1,
                     diff_min_elev = min_elev_p2 - min_elev_p1) %>% select(bin_lat,max_elev_p1, max_elev_p2,diff_max_elev, 
                                                                           min_elev_p1, min_elev_p2,diff_min_elev)

max_latitudes_noiNat <- population_records2 %>% filter(source %in% in1) %>%  group_by(period) %>% filter(lat == max(lat)) %>% 
  select(source,period,lat,lon,elev2)

distm(x = rbind(c(max_latitudes_noiNat$lon[1], max_latitudes_noiNat$lat[1]),c(max_latitudes_noiNat$lon[1], max_latitudes_noiNat$lat[11])))/1000

min_latitudes_noiNat <- population_records2 %>% filter(source %in% in1) %>%  group_by(period) %>% filter(lat == min(lat)) %>% 
  select(source,period,lat,lon)

distm(x = rbind(c(min_latitudes_noiNat$lon[1], min_latitudes_noiNat$lat[1]),c(min_latitudes_noiNat$lon[1], min_latitudes_noiNat$lat[4])))/1000

obs_per_noiNat <- population_records2 %>% mutate(lat_coord = round(lat/0.25)*0.25,
                                 lon_coord = round(lon/0.25)*0.25,
                                 n = 1) %>% 
  filter(source %in% in1) %>% 
  group_by(lat_coord,lon_coord,period) %>% summarize(sum_n = sum(n))

obs_per_noiNat2 <- obs_per_noiNat %>% mutate(period = ifelse(period == '1985-2010', 'p1','p2')) %>% 
  pivot_wider(names_from = period, values_from = sum_n) %>%  mutate_at(c('p1','p2'), ~replace_na(.,0)) %>% 
  mutate(bin = case_when(p1 >=1 & p2 >=1 ~'Both time periods',
                         p1 <1 & p2 >=1 ~ "2011-2025 only",
                         p1 >=1 & p2 <=1 ~ "1985-2010 only"))

obs_per_noiNat2 <- obs_per_noiNat2 %>% mutate(bin = factor(bin, levels = c('Both time periods',"1985-2010 only","2011-2025 only")))

obs_per_noiNat2 %>% ungroup() %>% count(bin) %>% mutate(p = n/length(obs_per2$lat_coord))

diff_df2_noiNat <- means_df2_noiNat %>% mutate(diff = round(med_elev_p2 - med_elev_p1,0)) %>% select(bin_lat, diff) %>% 
  mutate(isneg = ifelse(diff  <= 0, TRUE, FALSE)) %>% mutate(label = ifelse(isneg == TRUE, paste0(diff,"m"), paste0("+",diff,"m")))

plt1 <- population_records2 %>% filter(source %in% in1) %>% mutate(bin_lat = round(lat/bin)*bin,
                                                                                bin_elev = round(elev2/100)*100) %>%  
  ggplot() + aes(x = bin_lat, y = elev2, group = interaction(period,bin_lat), color = period, fill = period) +
  geom_boxplot(alpha = 0.4, width = 1, position = position_dodge(width = 1.8)) + theme_classic(base_size = 15)  +
  scale_color_brewer("", palette = "Dark2") + 
  scale_fill_brewer("", palette = "Dark2") + 
  ylab("Elevation (m)") + xlab(expression("Latitude")) +
  geom_segment(data = means_df2_noiNat, aes(x = bin_lat, y = med_elev_p1, xend = bin_lat, yend = med_elev_p2),
               arrow = arrow(length = unit(0.2,'cm')), color = 'black', size = 1, alpha = 1, inherit.aes =FALSE) +
  geom_text(data = diff_df2_noiNat, aes(x = bin_lat, y = 3900, label = label),
            color = 'black', size = 5, alpha = 1, inherit.aes = FALSE, hjust = 0) +
  theme(legend.position = 'top') +
  scale_x_continuous(breaks = c(seq(32,52,2)), labels = function(x) paste0(x, "\u00b0N"), limits = c(31.3,52.7)) +
  coord_flip() + 
  scale_y_continuous(limits = c(0,4150))

plt2 <- ggplot() + geom_sf(data = all_geo2, aes(geometry = geometry), fill = 'grey90', color = 'grey35')  + 
  geom_tile(data = obs_per_noiNat2, aes(x = lon_coord, y = lat_coord, fill = bin)) + 
  theme_classic(base_size = 15) +
  scale_fill_manual("", values = c("1985-2010 only" = "#1b9e77", "2011-2025 only" = '#d95f02', 'Both time periods' = '#FFCC33'))+
  coord_sf(ylim = c(31.3,52.7), xlim = c(-127,-103))  + 
  theme(legend.position = 'top') + 
  xlab("Longitude") + ylab("Latitude") + 
  scale_y_continuous(breaks = c(seq(32,52,2)))

pdf("figures/option4_noiNat2.pdf", height = 8.5, width = 14)
grid.arrange(plt2, plt1,nrow = 1, widths = c(1,1))
dev.off()

obs_per_noiNat2 %>% ungroup() %>% count(bin)

plt3 <- population_records2 %>% filter(source %in% in1, manual_id %ni% c(50445, 50381)) %>% mutate(bin_lat = round(lat/bin)*bin,
                                                                                                   bin_elev = round(elev2/100)*100) %>% 
  mutate(bin_lat2 = ifelse(period == "2011-2025", bin_lat + 0.3, bin_lat - 0.3)) %>% 
  ggplot() + aes(x = jitter(bin_lat2), y = elev2, group = interaction(period,bin_lat2), color = period, fill = period) +
  geom_point(alpha = 0.5, size = 0.5) +
  geom_segment(data = means_df2_noiNat, aes(x = bin_lat -0.5, xend = bin_lat - 0.1, y = med_elev_p1),
               color = "black", inherit.aes = FALSE, size = 1.2) +
  geom_segment(data = means_df2_noiNat, aes(x = bin_lat +0.5, xend = bin_lat + 0.1, y = med_elev_p2),
               color = "black", inherit.aes = FALSE, size = 1.2) +
  #geom_boxplot(alpha = 0.4, width = 1, position = position_dodge(width = 1.8), outlier.size = 1, outlier.alpha = 0.5, outlier.shape = 20) +
  theme_classic(base_size = 15)  +
  scale_color_brewer("", palette = "Dark2") + 
  scale_fill_brewer("", palette = "Dark2") + 
  ylab("Elevation (m)") + xlab(expression("Latitude")) +
  geom_segment(data = means_df2_noiNat, aes(x = bin_lat, y = med_elev_p1, xend = bin_lat, yend = med_elev_p2),
               arrow = arrow(length = unit(0.2,'cm')), color = 'black', size = 0.75, alpha = 1, inherit.aes =FALSE) +
  geom_text(data = diff_df2_noiNat, aes(x = bin_lat, y = 3850, label = label),
            color = 'black', size = 5, alpha = 1, inherit.aes = FALSE, hjust = 0) +
  theme(legend.position = 'top') +
  geom_text(data = means_df2, aes(x = bin_lat - 0.45, y = 4475, label = n_p1),
            color = '#1b9e77', size = 3, alpha = 1, inherit.aes = FALSE, hjust = 0.5) +
  geom_text(data = means_df2, aes(x = bin_lat + 0.45, y = 4475, label = n_p2),
            color = '#d95f02', size = 3, alpha = 1, inherit.aes = FALSE, hjust = 0.5) +
  scale_x_continuous(breaks = c(seq(32,52,2)), labels = function(x) paste0(x, "\u00b0N"), limits = c(31.3,52.7)) +
  coord_flip() + 
  scale_y_continuous(limits = c(0,4500))


pdf("figures/option5_noiNat4.pdf",height = 8.5, width = 14)
plot_grid(plt2, plt3,nrow = 1, rel_widths = c(1,1), align = "hv")
dev.off()


#################
#################

population_records2 %>% filter(source %in% in2) %>% count(period2)
population_records2 %>% filter(source %in% in1) %>% count(period2)


obs_per_all_periods %>% ungroup() %>% count(bin2) %>% 
  mutate(sum_n = sum(n)) %>% mutate(p = n/sum_n*100)

obs_per_all_periods_noiNat %>% ungroup() %>% count(bin2) %>% 
  mutate(sum_n = sum(n)) %>% mutate(p = n/sum_n*100)


#################
#################

pdf("figures/survey_methods.pdf", height = 6, width = 8)
population_records2 %>% filter(manual_id %ni% c(50445, 50381)) %>%
  mutate(type = ifelse(source == "iNaturalist", "iNaturalist", "Surveys")) %>%
  group_by(lat_coord,lon_coord, period)  %>% count(type) %>% pivot_wider(values_from = n, names_from = type) %>% 
  mutate(iNaturalist = ifelse(is.na(iNaturalist), 0, iNaturalist),
         Surveys = ifelse(is.na(Surveys), 0, Surveys)) %>% 
  mutate(iNat_pres = ifelse(iNaturalist>0,1,0),
         Survey_pres = ifelse(Surveys>0,1,0)) %>% 
  mutate(type2 = case_when(iNat_pres == 0 & Survey_pres == 1~ "Survey methods only",
                           iNat_pres == 1 & Survey_pres == 0 ~ "iNaturalist only",
                           iNat_pres == 1 & Survey_pres == 1 ~ "Both methods",
                           iNat_pres == 0 & Survey_pres == 0 ~ "Neither method")) %>% 
  mutate(type2 = factor(type2, levels = c("Survey methods only", 'iNaturalist only', "Both methods"))) %>% 
  ggplot() +
  geom_sf(data = all_geo2, aes(geometry = geometry), fill = 'grey94', color = 'grey35', inherit.aes = FALSE) +
  geom_tile(aes(x = lon_coord, y= lat_coord, color = type2, fill = type2)) +
  theme_classic(base_size = 15) + 
  facet_wrap(~period) +
  scale_color_brewer("", palette = "Set1") +
  scale_fill_brewer("", palette = "Set1") +
  coord_sf(ylim = c(31,53), xlim = c(-128.125,-103.875)) +
  ylab("Latitude") + xlab("Longitude") +
  theme(legend.position = 'top')
dev.off()