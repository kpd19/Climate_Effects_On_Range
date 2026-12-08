library(tidyverse)
library(zoo)
library(scico)
library(gridExtra)
library(RColorBrewer)
library(geosphere)
library(ape)
library(geosphere)
library(cowplot)

all_geo2 <- st_read("../landscape/gadm/all_geo2.shp")

avg5 <- read_csv("../range_modeling/data/avg5_weather_1940-2025.csv")
land_lls <- read_csv("../weather/data/land_lls.csv")

avg5 <- merge(avg5, land_lls)

vi_all <- read_csv("../model_comparison/data/vi_0-40.csv")
var_names <- read_csv("../range_modeling/data/var_names_pa2.csv")

var_names <- var_names %>% filter(category %in% c("climatic variable","climatic variable- lag")) %>%
  select(variables,name,category) %>%
  rename(param = variables)

vi35 <- vi_all %>% filter(lag == 35) %>%
  select(MeanDecreaseAccuracy, MeanDecreaseGini, variables, lag) %>% select(-lag)

df1 <- data.frame(variables = params, param = params, type2 = "Concurrent")
df2 <- data.frame(variables = paste0(params, "_lag"), param = params, type2 = "Lagged")
df3 <- rbind(df1,df2)

vi35 <- merge(vi35,df3)

vi35 <- merge(vi35,var_names)

vi35_avg <- vi35 %>% group_by(name) %>% summarize(meanG = mean(MeanDecreaseGini)) %>% 
  arrange(desc(meanG))

vi35_lag <- vi35 %>% filter(type2 == "Lagged") %>% arrange(desc(MeanDecreaseGini))

###############
###############

var_names <- var_names %>% filter(category == "climatic variable") %>% select(variables,name) %>%
  rename(param = variables)

#vi35 <- vi_all %>% filter(lag == 35)

name_df <- data.frame(year = 1940:2025)
name_df$year1 <- paste0("X", name_df$year)

params <- colnames(avg5)[4:13]

params_cor <- c()
for (i in 1:length(params)){
  p2 <- params[i]
  
  temp <- avg5 %>% select(lat,lon,year, sym(p2)) %>% filter(year >= 1945) %>% 
    pivot_wider(values_from = sym(p2), names_from = year) %>% select(-c(lat,lon))
  
  cor_df <- data.frame(cor(temp, use = 'complete.obs'))
  cor_df$year2 <- as.numeric(rownames(cor_df))
  
  cor_df <- cor_df %>% pivot_longer(cols = colnames(cor_df[1:81]), names_to = "year1", values_to = 'cor')
  cor_df$param <- p2
  
  params_cor <- rbind(params_cor, cor_df)
  
}

params_cor <- merge(params_cor, name_df)

params_cor <- merge(params_cor, var_names)

avg_cor <- params_cor %>% mutate(lag = year - year2) %>% filter(lag == 35, year >= 1985, year <= 2010) %>% 
  group_by(name) %>% summarize(avg_cor = mean(cor)) %>% arrange(avg_cor)

params_cor$name <- factor(params_cor$name, levels = vi35_lag$name)

vi35$name <- factor(vi35$name, levels = vi35_lag$name)

vi35_avg <- vi35 %>% group_by(name) %>% summarize(meanG = mean(MeanDecreaseGini))
vi35_avg$name <- factor(vi35_avg$name, levels = vi35_lag$name)

params_cor_int <- params_cor %>% mutate(lag = year - year2) %>%
  filter(lag >=1, lag <= 40, year >= 1985, year <= 2010)

pdf("figures/LaggedWeatherGiniTraining.pdf",height = 6, width = 12)
params_cor_int %>% mutate(lag = year - year2) %>%
  filter(lag >=1, lag <= 40, year >= 1985, year <= 2010) %>% 
  ggplot() + 
  #geom_vline(xintercept = 35, color = 'red', linetype = 'dashed') +
  aes(x = lag, y = cor) + geom_point(color = 'grey45', size = 0.5) + theme_classic(base_size =15) +
  geom_point(data = params_cor_int[params_cor_int$lag == 35,], aes(x = lag, y = cor), color = 'orange') +
  geom_smooth(method = 'loess', se = FALSE) + 
  facet_wrap(~name,nrow = 2, scales = "free_y") + 
  scale_color_gradient("Mean\nDecrease\nGini", low = 'blue', high = 'orange') +
  xlab("Lag (years)") + ylab("Temporal Correlation") +
  scale_x_continuous(breaks = c(1,10,20,30,40)) 
dev.off()  

write_csv(params_cor, "data/temporal_correlation.csv")

minmax_tempcor <- params_cor %>% mutate(lag = year - year2) %>% 
  filter(lag >=1, lag <= 40, year >= 1985, year <= 2010) %>% 
  group_by(name) %>% 
  summarize(min_cor = min(cor),
            max_cor = max(cor)) %>% 
  arrange(min_cor)

params_cor %>% mutate(lag = year - year2) %>% 
  filter(lag >=1, lag <= 40, year >= 1985, year <= 2010) %>% group_by(name) %>% count(lag)

###############
###############

#vi35 <- vi_all %>% filter(lag == 35)
#vi35_c <- vi35 %>% filter(type2 == "Concurrent") %>% select(-lag) #%>% group_by(name) %>% summarize(meanG = mean(MeanDecreaseGini))

lags <- 0:40

params <- colnames(avg5)[4:13]

for (p2 in params){
  
  temps_wide <- avg5 %>% arrange(desc(year)) %>% select(lat,lon,year, sym(p2)) %>% filter(year >= 1945) %>% 
    pivot_wider(values_from = sym(p2), names_from = year) 
  
  temps_scaled <- temps_wide
  for (i in 3:length(temps_wide)){
    temps_scaled[[i]] <- as.numeric(scale(temps_wide[[i]], center = TRUE, scale = TRUE))
  }
  
  dists <- as.matrix(distm(cbind(temps_scaled$lon, temps_scaled$lat)))
  weights <- 1/dists
  diag(weights) <- 0
  
  cols_i <- 18:43
  
  colnames(temps_scaled)[cols_i]
  
  auto_cor_scaled_df <- c()
  for (i in cols_i){
    
    spatial_auto_0 <- Moran.I(temps_scaled[[i]], weights, na.rm= TRUE)
    
    temp0 <- data.frame(year = colnames(temps_scaled[i]), lag = 0, morans_i = spatial_auto_0$observed)
    
    t2 <- i + 40
    
    if (dim(temps_scaled)[2] < t2) {
      cols_j <- (i + 1):dim(temps_scaled)[2]
      
    } else{
      cols_j <- (i + 1):t2
    }
    
    for (j in cols_j){
      
      spatial_auto_lag <- Moran.I(temps_scaled[[i]] - temps_scaled[[j]], weights, na.rm= TRUE)
      
      temp1 <- data.frame(year = colnames(temps_scaled[i]), lag = i - j, morans_i = spatial_auto_lag$observed)
      
      temp0 <- rbind(temp0, temp1)
    }
    
    auto_cor_scaled_df <- rbind(auto_cor_scaled_df, temp0)
    print(paste0("Finishing year: ", colnames(temps_wide[i])))
  }
  
  auto_cor_scaled_df$param <- p2
  
  write_csv(auto_cor_scaled_df, paste0("data/spatial_autocor_",p2,"_scaled.csv"))
}

auto_all <- c()
for(p2 in params){
  temp <- read_csv(paste0("data/spatial_autocor_",p2,"_scaled.csv"))
  temp$param <- p2
  
  auto_all <- rbind(auto_all, temp)
}

auto_all <- auto_all %>% mutate(lag = -lag)

write_csv(auto_all,"data/spatial_autocor_all_scaled.csv")

auto_all <- merge(auto_all, vi35)

auto_lag_means <- auto_all %>% group_by(name,lag) %>% summarize(mean_mi = mean(morans_i),
                                                                median_mi = median(morans_i))

auto_all <- auto_all %>% mutate(name = factor(name, levels = vi35_lag$name))
auto_lag_means <- auto_lag_means %>% mutate(name = factor(name, levels = vi35_lag$name))

  
pdf("figures/spatial_autocorr_scaled.pdf",height = 6, width = 12)
auto_all %>% filter(year >= 1985, year <= 2010, lag != 0) %>% 
  ggplot() + aes(x = lag, y = morans_i) + geom_point(size = 0.5, color = 'grey55') + 
  #geom_line() +
  theme_bw() + 
  scale_color_viridis_c(option = 'turbo')  + 
  facet_wrap(~name, nrow = 2, scales = "free_y") +
  geom_point(data = auto_all[auto_all$lag == 0,], aes(x = lag - 5, y = morans_i), color = 'blue') +
  geom_point(data = auto_all[auto_all$lag == 35,], aes(x = lag, y = morans_i), color = 'orange') +
  geom_point(data = auto_lag_means[auto_lag_means$lag !=0,], aes(x = lag, y = median_mi), color = 'red') +
  geom_line(data = auto_lag_means[auto_lag_means$lag !=0,], aes(x = lag, y = median_mi), color = 'red') + 
  ylab(expression("Moran's I [Scaled "*p[0]*" - Scaled "* p[lag]*"]")) + 
  xlab("Lag (years)") + 
  scale_x_continuous(breaks = c(-5, 1, 10, 20, 30, 40), labels = c(expression(t[0]), 1, 10, 20, 30, 40))
dev.off()

############
############

params <- colnames(avg5)[4:13]

cols_i <- 18:83

indiv_years_cor <- c()
for (p2 in params){
  
  temps_wide <- avg5 %>% arrange(desc(year)) %>% select(lat,lon,year, sym(p2)) %>% filter(year >= 1945) %>% 
    pivot_wider(values_from = sym(p2), names_from = year) 
  
  temps_scaled <- temps_wide
  for (i in 3:length(temps_wide)){
    temps_scaled[[i]] <- as.numeric(scale(temps_wide[[i]], center = TRUE, scale = TRUE))
  }
  
  dists <- as.matrix(distm(cbind(temps_scaled$lon, temps_scaled$lat)))
  weights <- 1/dists
  diag(weights) <- 0
  
  for (i in cols_i){
    
    spatial_auto_0 <- Moran.I(temps_scaled[[i]], weights, na.rm= TRUE)
    
    temp0 <- data.frame(year = colnames(temps_scaled[i]), lag = 0, 
                        morans_i = spatial_auto_0$observed,
                        param = p2)
  
    indiv_years_cor <- rbind(indiv_years_cor, temp0)
  }
  
  print(paste0("Finishing parameter: ", p2))
  
}

write_csv(indiv_years_cor, "data/indiv_years_spatial.csv")

indiv_years_cor2 <- merge(indiv_years_cor, vi35)

indiv_years_cor2 <- indiv_years_cor2 %>% mutate(name = factor(name, levels = vi35_lag$name)) %>% 
  mutate(year = as.numeric(year))

indiv_cor1 <- indiv_years_cor2 %>% filter(year >= 1985, year <= 2010) %>% 
  mutate(type = "Training")
indiv_cor2 <- indiv_years_cor2 %>% mutate(year = year + 35) %>% filter(year >= 1985, year <= 2010) %>% 
  mutate(type = "Lagged")

test <- rbind(indiv_cor1, indiv_cor2)

pdf("figures/spatial_autocorr_scaled.pdf",height = 6, width = 12)
test %>% #filter(year >= 1985, year <= 2010, lag != 0) %>% 
  ggplot() + aes(x = type, y = morans_i, color = type) + geom_point(size = 0.5) + 
  #geom_line() +
  theme_bw() + 
  facet_wrap(~name, nrow = 2, scales = "free_y") +
  ylab(expression("Moran's I [Scaled "*p[0]*" - Scaled "* p[lag]*"]")) + 
  xlab("Lag (years)") 
dev.off()

##########
##########

cols_i <- 18:43

spatial_diff_df <- c()
for (p in 1:length(params)){
  
  p2 <- params[p]
  
  temps_wide <- avg5 %>% arrange(desc(year)) %>% select(lat,lon,year, sym(p2)) %>% filter(year >= 1945) %>% 
    pivot_wider(values_from = sym(p2), names_from = year) 
  
  temps_scaled <- temps_wide
  for (i in 3:length(temps_wide)){
    temps_scaled[[i]] <- as.numeric(scale(temps_wide[[i]], center = TRUE, scale = TRUE))
  }
  
  for (i in cols_i){
    
    cols_j <- i + 35
    
    for (j in cols_j){
      
      temp <- temps_scaled[c(1,2,i,j)]
      
      temp1 <- data.frame(lat = temp$lat, lon = temp$lon, scaled1 = temp[[3]], scaled2 = temp[[4]],
                          year = as.numeric(colnames(temps_wide[i])), lag = j - i, param = p2)
      
      spatial_diff_df <- rbind(spatial_diff_df, temp1)
    }
    
    
  }
  print(paste0("Finishing param: ", p2))
  
}

write_csv(spatial_diff_df, "data/spatial_scaled_35.csv")

params_ordered <- vi35_lag$param
year_pick <- c("2010")

plt_scaled <- list()

for(p in 1:length(params_ordered)){
  param_pick <- params_ordered[p]
  
  plt1 <- spatial_diff_df %>% filter(param == param_pick, year %in% year_pick) %>% 
    ggplot() + aes(x = lon, y = lat, color = scaled1, fill = scaled1) + geom_tile() + 
    theme_bw() + facet_wrap(~year) + 
    scale_color_gradient2("", low = "blue", high = "red", mid = 'white') + 
    scale_fill_gradient2("", low = "blue", high = "red", mid = 'white') +
    #ggtitle(expression("Scaled "*p[0])) +
    theme(legend.position = 'inside',
          legend.position.inside = c(0.1,0.3),
          plot.title = element_text(hjust = 0.5),
          legend.background = element_blank()) +
    xlab("Longitude") + ylab("Latitude") 
  
  plt2 <- spatial_diff_df %>% filter(param == param_pick, year %in% year_pick) %>% 
    mutate(year = year - lag) %>% 
    drop_na(scaled2) %>% 
    ggplot() + aes(x = lon, y = lat, color = scaled2, fill = scaled2) + geom_tile() + 
    theme_bw() + facet_wrap(~year) + 
    scale_color_gradient2("", low = "blue", high = "red", mid = 'white') + 
    scale_fill_gradient2("", low = "blue", high = "red", mid = 'white')+
    theme(legend.position = 'inside',
          legend.position.inside = c(0.1,0.3),
          plot.title = element_text(hjust = 0.5),
          legend.background = element_blank()) +
    xlab("Longitude") + ylab("Latitude") 
  
  plt3 <- spatial_diff_df %>% filter(param == param_pick, year %in% year_pick) %>% 
    drop_na(scaled2) %>% 
    mutate(year = "Difference") %>% 
    ggplot() + aes(x = lon, y = lat, color = scaled1 - scaled2, fill = scaled1 - scaled2) + geom_tile() + 
    theme_bw() + facet_wrap(~year) + 
    scale_color_gradient2("", low = "blue", high = "red", mid = 'white') + 
    scale_fill_gradient2("", low = "blue", high = "red", mid = 'white')+
    theme(legend.position = 'inside',
          legend.position.inside = c(0.1,0.3),
          plot.title = element_text(hjust = 0.5),
          legend.background = element_blank()) +
    xlab("Longitude") + ylab("Latitude")
  
  left_text <- ggdraw() + 
    draw_label(
      var_names[var_names$param == param_pick,]$name,
      angle = 90,        # Rotate vertically (use 0 for horizontal text)
      fontface = "plain",
      size = 14
    )
  
  plt_scaled[[p]] <- plot_grid(left_text,plt1,plt2,plt3,nrow = 1, rel_widths = c(0.1,1,1,1),
                               labels = paste0(p,")"))
}

top_text1 <- ggdraw() + 
  draw_label(
    expression("Scaled "*p[0]),
    angle = 0,        # Rotate vertically (use 0 for horizontal text)
    fontface = "plain",
    size = 14
  )

top_text2 <- ggdraw() + 
  draw_label(
    expression("Scaled "*p[lag]),
    angle = 0,        # Rotate vertically (use 0 for horizontal text)
    fontface = "plain",
    size = 14
  )

top_text3 <- ggdraw() + 
  draw_label(
    expression("Scaled "*p[0] - "Scaled "*p[lag]),
    angle = 0,        # Rotate vertically (use 0 for horizontal text)
    fontface = "plain",
    size = 14
  )

pdf(paste0("figures/scaled1_2010.pdf"),height = 20, width = 14)
plot_grid(plot_grid(top_text1, top_text2, top_text3, ncol = 3), 
          plot_grid(plt_scaled[[1]], plt_scaled[[2]],
                    plt_scaled[[3]], plt_scaled[[4]],
                    plt_scaled[[5]],nrow = 5), ncol = 1, rel_heights = c(0.05,1))
dev.off()

pdf(paste0("figures/scaled2_2010.pdf"),height = 20, width = 14)
plot_grid(plot_grid(top_text1, top_text2, top_text3, ncol = 3), 
          plot_grid(plt_scaled[[6]], plt_scaled[[7]],
          plt_scaled[[8]], plt_scaled[[9]],
          plt_scaled[[10]],nrow = 5), ncol = 1, rel_heights = c(0.05,1))
dev.off()
