library(tidyverse)
library(geosphere)
library(cowplot)
library(gridExtra)

`%ni%` <- Negate(`%in%`)

all_geo2 <- st_read("../landscape/gadm/all_geo2.shp")
states <- read_csv("../anthropogenic/data/state_info.csv")

pop_records <- read_csv("data/population_records_1947-2025.csv")

xy <- SpatialPointsDataFrame(
  matrix(c(pop_records$lon,pop_records$lat), ncol=2), data.frame(ID=seq(1:length(pop_records$lon))),
  proj4string=CRS("+proj=longlat +ellps=WGS84 +datum=WGS84"))

# use the distm function to generate a geodesic distance matrix in meters
mdist <- distm(xy)

# cluster all points using a hierarchical clustering approach
hc <- hclust(as.dist(mdist), method="average")

d = 5000
xy$clust <- cutree(hc, h=d)

xy2 <- xy[,c('clust')]

xy_sf <- st_as_sf(xy2)

centroids_grouped <- xy_sf %>% group_by(clust) %>% summarize(st_union(geometry)) %>%
  st_centroid() #%>% st_geometry()

centroids_df <- data.frame(clust = centroids_grouped$clust, cbind(st_coordinates(centroids_grouped)))

dim(centroids_df)

ll_clust <- pop_records

ll_clust$ID <- xy$ID
ll_clust$clust <- xy$clust

ll_clust <- merge(ll_clust,centroids_df)

ll_clust$dist_cent <- distGeo(ll_clust[,4:3],ll_clust[,11:12])

ll_clust %>% group_by(clust) %>% count(clust) %>% arrange(desc(n)) %>% head(5)
ll_clust %>% group_by(clust) %>% count(clust) %>% arrange(desc(n)) %>% tail(5)

ll_clust %>% 
  ggplot() + aes(x = lon, y = lat, color = as.factor(clust), label = clust) + geom_text() +geom_point() +
  theme_classic() + 
  theme(legend.position = 'none')

clust_counts <- ll_clust %>% count(clust)

dim(clust_counts)
min(clust_counts$n)
max(clust_counts$n)
median(clust_counts$n)
median(ll_clust$dist_cent)

write_csv(ll_clust, "data/clustered_populations.csv")

xy_cent <- SpatialPointsDataFrame(
  matrix(c(centroids_df$X,centroids_df$Y), ncol=2), data.frame(ID=centroids_df$clust),
  proj4string=CRS("+proj=longlat +ellps=WGS84 +datum=WGS84"))

# use the distm function to generate a geodesic distance matrix in meters
mdist_cent <- distm(xy_cent)/1000

num_clusts <- dim(xy_cent)[1]
nums <- 1:num_clusts

cent_dist <- c()
for(i in 1:dim(mdist_cent)[1]){
  
  nums_vals <- nums!=i
  nums_clust = nums[nums_vals]
  dist_vals <- mdist_cent[i,nums_vals]
  
  min_dist <- dist_vals[which.min(dist_vals)]
  min_clust <- nums_clust[which.min(dist_vals)]
  
  temp <- data.frame(clust_a = i, clust_b = min_clust, dist = min_dist)
  cent_dist <- rbind(temp, cent_dist)
  
}

median(cent_dist$dist)

cent_dist %>% ggplot() + aes(x = dist) + geom_histogram() + theme_classic() +
  scale_x_log10()

write_csv(cent_dist, "data/cluster_centroid_distances.csv")

min_clust_observed <- ll_clust %>% 
  group_by(clust, X, Y) %>% summarize(min_year = min(year)) 

min_clust_observed <- min_clust_observed %>% rename(lon = X, lat = Y)

new_rate_all <- c()
new_dist_all <- c()
new_dist_p2 <- c()
for(i in 1:dim(min_clust_observed)[1]){
  new_ll <- min_clust_observed[i,]
  
  temp_pop <- min_clust_observed %>% filter(clust != new_ll$clust, min_year < new_ll$min_year)
  
  if (length(temp_pop$clust) >0){
    dist_to_old <- distm(c(new_ll$lon, new_ll$lat), cbind(temp_pop$lon, temp_pop$lat))
    
    diff_year = new_ll$min_year - temp_pop$min_year
    
    rate_to_old <- dist_to_old/(diff_year)
    
    min_rate_id <- order(rate_to_old)[1]
    
    min_dist_id <- order(dist_to_old)[1]
    
    temp_rate <- data.frame(new_lat = new_ll$lat, new_lon = new_ll$lon, new_year = new_ll$min_year,
                       new_id = new_ll$clust,
                       old_lat = temp_pop$lat[min_rate_id], old_lon = temp_pop$lon[min_rate_id], 
                       old_year = temp_pop$min_year[min_rate_id],
                       distm = dist_to_old[min_rate_id],
                       diffyear = diff_year[min_rate_id], 
                       rate = rate_to_old[min_rate_id],
                       old_id = temp_pop$clust[min_rate_id])
    
    
    temp_dist <- data.frame(new_lat = new_ll$lat, new_lon = new_ll$lon, new_year = new_ll$min_year,
                            new_id = new_ll$clust,
                            old_lat = temp_pop$lat[min_dist_id], old_lon = temp_pop$lon[min_dist_id], 
                            old_year = temp_pop$min_year[min_dist_id],
                            distm = dist_to_old[min_dist_id],
                            old_id = temp_pop$clust[min_dist_id])
    
    if (new_ll$min_year > 2010){
      temp_pop2 <- temp_pop %>% filter(min_year <= 2010)
      
      dist_to_old_p2 <- distm(c(new_ll$lon, new_ll$lat), cbind(temp_pop2$lon, temp_pop2$lat))
      
      min_dist_p2 <- order(dist_to_old_p2)[1]
      
      temp_p2 <- data.frame(new_lat = new_ll$lat, new_lon = new_ll$lon, new_year = new_ll$min_year,
                              new_id = new_ll$clust,
                              old_lat = temp_pop2$lat[min_dist_p2], old_lon = temp_pop2$lon[min_dist_p2], 
                              old_year = temp_pop2$min_year[min_dist_p2],
                              distm = dist_to_old_p2[min_dist_p2],
                              old_id = temp_pop2$clust[min_dist_p2])
      
      new_dist_p2 <- rbind(new_dist_p2, temp_p2)
      
    }
    
  } else{
    temp_rate <- data.frame(new_lat = new_ll$lat, new_lon = new_ll$lon, new_year = new_ll$min_year,
                       new_id = new_ll$clust, 
                       old_lat = NA, old_lon = NA, 
                       old_year = NA,
                       distm = NA,
                       diffyear = NA, 
                       rate = NA,
                       old_id = NA)
    
    temp_dist <- data.frame(new_lat = new_ll$lat, new_lon = new_ll$lon, new_year = new_ll$min_year,
                            new_id = new_ll$clust, 
                            old_lat = NA, old_lon = NA, 
                            old_year = NA,
                            distm = NA,
                            old_id = NA)
  }
  
  new_rate_all <- rbind(new_rate_all, temp_rate)
  new_dist_all <- rbind(new_dist_all, temp_dist)
  
  if (i %% 1000 == 0){
    print(i)
  }
}

new_dist_all <- new_dist_all %>% mutate(p2 = case_when(new_year < 1985 ~ "1947-1984", 
                                       new_year >= 1985 & new_year <= 2010 ~ "1985-2010", 
                                       new_year >=2011 ~ "2011-2025")) 

new_rate_all <- new_rate_all %>% mutate(p2 = case_when(new_year < 1985 ~ "1947-1984", 
                                                       new_year >= 1985 & new_year <= 2010 ~ "1985-2010", 
                                                       new_year >=2011 ~ "2011-2025")) 

write_csv(new_dist_all, "data/distance_to_all_clust.csv")
write_csv(new_rate_all, "data/rates_to_all_clust.csv")
write_csv(new_dist_p2, "data/rates_to_p2_clust.csv")

new_dist_all <- read_csv("data/distance_to_all_clust.csv")
new_rate_all <- read_csv("data/rates_to_all_clust.csv")
new_dist_p2 <- read_csv("data/rates_to_p2_clust.csv")

###################
#
# RATES
#
###################

p2_only_clust <- new_rate_all %>% filter(new_year > 2010, new_id %ni% c(211,179))

median_rate2 <- median(p2_only_clust$rate, na.rm=TRUE)

min(p2_only_clust$rate, na.rm=TRUE)/1000
max(p2_only_clust$rate, na.rm=TRUE)/1000

new_p2_meds_rate <- p2_only_clust %>% drop_na(rate) %>% filter(rate>0) %>% mutate(n = 1) %>%
  group_by(p2) %>% summarize(median_rate = median(rate),
                             mean_rate = mean(rate),
                             sum_n = sum(n),
                             sd_rate = sd(rate),
                             q025 = quantile(rate, probs = 0.025),
                             q05 = quantile(rate, probs = 0.05),
                             q95 = quantile(rate, probs = 0.95),
                             q975 = quantile(rate, probs = 0.975)) %>% 
  mutate(se_rate = sd_rate/sqrt(sum_n))

plt_rates <- p2_only_clust %>% 
  ggplot() + aes(x = rate/1000, fill = after_stat(x), color = after_stat(x)) + geom_histogram(bins = 25) +
  theme_bw(base_size = 15) +
  #scale_x_log10(breaks = c(1e-4, 1e-3, 1e-2, 1e-1, 1, 10), labels = c('0.0001','0.001', "0.01", "0.1", "1", '10'), limits = c(1e-2,11)) +
  geom_vline(xintercept = median_rate2/1000, linetype = 'dashed', color = 'red') +
  xlab("Rate to new clusters (km/year)") + ylab("Count") +
  scale_fill_gradient2("km/year", low = "#fed98e", mid = "#ed5f4e", high = "black", midpoint = 5, limits = c(0,max(p2_only_clust$rate)*1.01/1000)) +
  scale_color_gradient2("km/year", low = "#fed98e", mid = "#ed5f4e", high = "black", midpoint = 5, limits = c(0,max(p2_only_clust$rate)*1.01/1000)) +
  theme(legend.position = 'none') +
  geom_text(data = new_p2_meds_rate[new_p2_meds_rate$p2 == "2011-2025",], 
            aes(x = 9, y = Inf,
                label = paste0("Mean: ", 
                               round(mean_rate/1000,3), " \u00B1 ", 
                               round(se_rate/1000,3),
                               "\n95%: (", round(q025/1000,3),",", round(q975/1000,3), ")")),
            vjust = 1, color = 'black')

###################
#
# MAP
#
###################

observed_before <- pop_records %>% filter(year <= 2010) %>% group_by(lat_coord,lon_coord) %>% 
  count(lat_coord)

poly_grid <- st_make_grid(st_bbox(c(xmin = -126.125, xmax = -102.875, ymin = 31.375, ymax = 51.675)),
                          cellsize = 0.25, what = 'polygons')
poly_grid <- st_sf(poly_grid)

poly_grid$id <- 1:nrow(poly_grid)

poly_coords <- st_coordinates(st_centroid(poly_grid))
poly_grid$lat_coord <- poly_coords[,2]
poly_grid$lon_coord <- poly_coords[,1]

poly_grid2 <- merge(poly_grid, observed_before, all.x = TRUE)

poly_grid2 %>% drop_na(n) %>% ggplot() + geom_sf(aes(geometry = poly_grid, color = n), fill = NA)

poly_before <- poly_grid2 %>% drop_na(n) %>% select(-n) %>% rename(geometry = poly_grid)

poly_before2 <- poly_before %>%
  summarise(geometry = st_union(geometry)) %>% st_cast("POLYGON")

poly_before2 %>% ggplot() + geom_sf(aes(geometry = geometry), color= 'red', fill = NA)

poly_before2 <- poly_before2 %>% st_set_crs(4326) 

plt6 <- p2_only_clust %>% 
  ggplot() + 
  geom_sf(data = all_geo2, aes(geometry = geometry), inherit.aes = FALSE, color = 'grey45', fill = 'grey98') +
  geom_sf(data = poly_before2, aes(geometry = geometry), inherit.aes = FALSE, color = 'grey55', fill = NA) +
  geom_segment(aes(x = old_lon, y = old_lat, xend = new_lon, yend = new_lat, color = rate/1000),
               alpha = 0.8,  arrow = arrow(length = unit(0.12,'cm'))) +
  geom_point(aes(x = new_lon, y = new_lat, color = rate/1000), size = 0.4) +
  theme_classic() +
  #scale_color_viridis_c("km/year", option = pal, limits = c(0, max(p2_only$rate)*1.05/1000), direction = -1) +
  scale_color_gradient2("km/year", low = "#fed98e", mid = "#ed5f4e", high = "black", midpoint = 5, limits = c(0,max(p2_only_clust$rate)*1.05/1000)) +
  coord_sf(xlim = c(-126,-103), ylim = c(32,51.5)) +
  xlab("Longitude") + ylab("Latitude")


pdf("figures/rates_p2_only_map.pdf",height = 10, width = 10)
plt_map
dev.off()

###################
#
# CARDINAL DIRECTIONS
#
###################

p2_only_clust$angles <- bearing(cbind(p2_only_clust$old_lon, p2_only_clust$old_lat), cbind(p2_only_clust$new_lon, p2_only_clust$new_lat))

p2_only_clust <- p2_only_clust %>% mutate(compass_angles = ifelse(angles <0, 360 - abs(angles), angles))
#p2_only_clust$compass_angles <- p2_only_clust$angles + 360
p2_only_clust$angle_rad <- (90 - p2_only_clust$compass_angles)*pi/180

p2_only_clust$x_end <- p2_only_clust$distm/1000 * cos(p2_only_clust$angle_rad)
p2_only_clust$y_end <- p2_only_clust$distm/1000 * sin(p2_only_clust$angle_rad)

plt_cardinal <- p2_only_clust %>% 
  ggplot() +
  geom_segment(aes(x = 0, y = 0, xend = x_end, yend = y_end, color = rate/1000),
               arrow = arrow(length = unit(0.2, "cm")), linewidth = 0.5) +
  coord_fixed(ylim = c(-340, 340), xlim = c(-340, 340)) +
  geom_vline(xintercept = 0, linetype = "dashed", alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.5) +
  labs(
    x = "Kilometers West (-) / Kilometers East (+)",
    y = "Kilometers South (-) / Kilometers North (+)"
  ) +
  theme_bw(base_size = 15) +
  scale_color_gradient2("km/year", low = "#fed98e", mid = "#ed5f4e", high = "black", midpoint = 5, limits = c(0,max(p2_only_clust$rate)*1.05/1000))  +
  scale_y_continuous(breaks = c(-300, -200, -100, 0, 100, 200, 300)) +
  scale_x_continuous(breaks = c(-300, -200, -100, 0, 100, 200, 300))

###################
#
# DISTANCES
#
###################

p2_only_dist <- new_dist_p2 %>% filter(new_id %ni% c(211,179))

median_distance2 <- median(p2_only_dist$distm/1000, na.rm=TRUE)

min(p2_only_dist$distm, na.rm=TRUE)/1000
max(p2_only_dist$distm, na.rm=TRUE)/1000

new_p2_meds_dist <- p2_only_dist %>% mutate(n = 1) %>%
  summarize(median_dist = median(distm),
            mean_dist = mean(distm),
            sum_n = sum(n),
            sd_dist = sd(distm),
            q025 = quantile(distm, probs = 0.025),
            q05 = quantile(distm, probs = 0.05),
            q95 = quantile(distm, probs = 0.95),
            q975 = quantile(distm, probs = 0.975)) %>% 
  mutate(se_dist = sd_dist/sqrt(sum_n))

plt_dist <- p2_only_dist %>% 
  ggplot() + aes(x = distm/1000, fill = after_stat(x), color = after_stat(x)) + geom_histogram(bins = 25) +
  theme_bw(base_size = 15) +
  #scale_x_log10(breaks = c(1e-4, 1e-3, 1e-2, 1e-1, 1, 10), labels = c('0.0001','0.001', "0.01", "0.1", "1", '10'), limits = c(1e-2,11)) +
  geom_vline(xintercept = median_distance2, linetype = 'dashed', color = 'red') +
  xlab("Nearest distance to new clusters (km)") + ylab("Count") +
  scale_fill_gradient2("distance (km)", low = "#e0ecf4", mid = "#8c96c6", high = "#4d004b", midpoint = 80) +
  scale_color_gradient2("distance (km)", low = "#e0ecf4", mid = "#8c96c6", high = "#4d004b", midpoint = 80) +
  theme(legend.position = 'none') +
  geom_text(data = new_p2_meds_dist, 
            aes(x = 205, y = Inf,
                label = paste0("Mean: ", 
                               round(mean_dist/1000,1), " \u00B1 ", 
                               round(se_dist/1000,1),
                               "\n95%: (", round(q025/1000,1),",", round(q975/1000,1), ")")),
            vjust = 1, color = 'black')


pdf("figures/distance_rates_directions.pdf", height = 8, width = 16)
plot_grid(plot_grid(plt_dist, plt_rates,nrow = 2, labels = c("A)", "B)"), label_fontface = "plain"),plt_cardinal,
          labels = c("", "C)"), label_fontface = "plain",
          nrow = 1, rel_widths = c(0.6,1))
dev.off()