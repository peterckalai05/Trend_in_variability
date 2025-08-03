




library(magrittr)
library(multipanelfigure)
library(extRemes)
library(Kendall)
library(ggplot2)
library(gridExtra)
library(doParallel)
library(foreach)
#library(rgdal)
library(maps)
library(mapproj)



mk_tests_VR<- function(time_series_pr){
  
  MK_test_pr<- MannKendall(time_series_pr)
  #source("D:/Test_scale/ptr/st_dev_ser.R")
  #source("D:/Test_scale/ptr/abs_diff_ser.R")
  source("D:/Kalai_IITR_office_pc/trend_in_variability/ptr/abs_diff_ser.R")
  
  if (MK_test_pr$sl < 0.1){
    num_ser<- 1:nrow(time_series_pr)
    
    lm_model<- lm(time_series_pr ~ num_ser)
    
    detrend_ser<- time_series_pr - (num_ser*lm_model$coefficients[2])
    #plot(num_ser,time_series)
    #plot(num_ser,detrend_ser)
    #std_series<- st_dev_ser(detrend_ser,window)
    vr_series<- (time_series_pr - (lm_model$coefficients[1] + num_ser*lm_model$coefficients[2]))^2
    root_vr_series<- ((time_series_pr - (lm_model$coefficients[1] + num_ser*lm_model$coefficients[2]))^2)^0.5
    
    
    
    std_series<- abs_diff_ser(detrend_ser,window)
    
    
    mk_test_sd<- MannKendall(std_series)
    mk_test_sd_vr<- MannKendall(vr_series)
  }else {
    #std_series<- st_dev_ser(time_series_pr,window)
    
    
    std_series<- abs_diff_ser(time_series_pr,window)
    
    vr_series<- (time_series_pr - mean(time_series_pr))^2
    root_vr_series<- ((time_series_pr - mean(time_series_pr))^2)^0.5
    
    
    
    mk_test_sd<- MannKendall(std_series)
    
    mk_test_sd_vr<- MannKendall(vr_series)
  }
  
  return(list("MK_location"=MK_test_pr$sl,"MK_scale"=mk_test_sd_vr$sl))
  
}






#directory<- "D:/Test_scale/data/historical/MPI_LR/"
directory<- "D:/Kalai_IITR_office_pc/trend_in_variability/data/historical/MPI_LR/"

#quantty<- "mean"
quantty<- "max"
var_1<- "pr"
var_2<- "tasmax"
var_3<- "tasmin"




list_pr<- list.files(paste(directory,quantty,"/",var_1,sep = ""),full.names = T)
act_list_pr<- c(list_pr[2:length(list_pr)],list_pr[1])

list_tmax<- list.files(paste(directory,quantty,"/",var_2,sep = ""),full.names = T)
act_list_tmax<- c(list_tmax[2:length(list_tmax)],list_tmax[1])

list_tmin<- list.files(paste(directory,quantty,"/",var_3,sep = ""),full.names = T)
act_list_tmin<- c(list_tmin[2:length(list_tmin)],list_tmin[1])




sam_file<- readRDS(act_list_pr[1])
num_grid<- nrow(sam_file)*ncol(sam_file)

window<- 2














N<- detectCores()
cl<-makeCluster(N-3)
registerDoParallel(cl)


oper <- foreach(l=1:length(act_list_pr),.combine = rbind, .multicombine=TRUE,.packages = c("Kendall"),
                .init=list(list(), list(), list(),list(),list(),list())) %dopar% {
                  
                  variable_file_pr<- readRDS(act_list_pr[l])
                  variable_file_tmax<- readRDS(act_list_tmax[l])
                  variable_file_tmin<- readRDS(act_list_tmin[l])
                  
                  
                  
                  #a<- apply(variable_file, 1:2, mean)
                  
                  mk_mu_trend_pr<- matrix(nrow = 1, ncol = 1)
                  mk_sd_trend_pr<- matrix(nrow = 1, ncol = 1)
                  
                  mk_mu_trend_tmax<- matrix(nrow = 1, ncol = 1)
                  mk_sd_trend_tmax<- matrix(nrow = 1, ncol = 1)
                  
                  mk_mu_trend_tmin<- matrix(nrow = 1, ncol = 1)
                  mk_sd_trend_tmin<- matrix(nrow = 1, ncol = 1)
                  for (lo in 1:nrow(variable_file_pr)){
                    
                    for (la in 1:ncol(variable_file_pr)){
                      
                      time_series_pr<- matrix(variable_file_pr[lo,la,],ncol = 1)
                      mk_pr<- mk_tests_VR(time_series_pr)
                      mk_mu_trend_pr<- rbind(mk_mu_trend_pr,mk_pr$MK_location)
                      mk_sd_trend_pr<- rbind(mk_sd_trend_pr,mk_pr$MK_scale)
                      
                      
                      time_series_tmax<- matrix(variable_file_tmax[lo,la,],ncol = 1)
                      mk_tmax<- mk_tests_VR(time_series_tmax)
                      mk_mu_trend_tmax<- rbind(mk_mu_trend_tmax,mk_tmax$MK_location)
                      mk_sd_trend_tmax<- rbind(mk_sd_trend_tmax,mk_tmax$MK_scale)
                      
                      
                      time_series_tmin<- matrix(variable_file_tmin[lo,la,],ncol = 1)
                      mk_tmin<- mk_tests_VR(time_series_tmin)
                      mk_mu_trend_tmin<- rbind(mk_mu_trend_tmin,mk_tmin$MK_location)
                      mk_sd_trend_tmin<- rbind(mk_sd_trend_tmin,mk_tmin$MK_scale)
                      
                      
                      
                      cat(lo*la)
                      
                    }
                    
                  }
                  
                  p_value_mu_pr<- matrix(mk_mu_trend_pr[-1,], ncol = 1)
                  p_value_sigma_pr<- matrix(mk_sd_trend_pr[-1,], ncol = 1)
                  
                  p_value_mu_tmax<- matrix(mk_mu_trend_tmax[-1,], ncol = 1)
                  p_value_sigma_tmax<- matrix(mk_sd_trend_tmax[-1,], ncol = 1)
                  
                  p_value_mu_tmin<- matrix(mk_mu_trend_tmin[-1,], ncol = 1)
                  p_value_sigma_tmin<- matrix(mk_sd_trend_tmin[-1,], ncol = 1)
                  
                  
                  
                  
                  
                  
                  list(p_value_mu_pr,p_value_sigma_pr,p_value_mu_tmax,p_value_sigma_tmax,p_value_mu_tmin,p_value_sigma_tmin)
                  
                  
                }





stopCluster(cl) 


#Long and lat file

long_i<- readRDS("D:/Kalai_IITR_office_pc/trend_in_variability/data/historical/MPI_LR/long_pr.rds")
lat_i<- readRDS("D:/Kalai_IITR_office_pc/trend_in_variability/data/historical/MPI_LR/lat_pr.rds")

long_lat_file<- matrix(nrow = 1, ncol = 2)
for (lo in 1:length(long_i)){
  
  for (la in 1:length(lat_i)){
    
    long_lat_file<- rbind(long_lat_file,matrix(c(long_i[lo],lat_i[la]),nrow = 1, ncol = 2))
    
  }
  
  
}

long_lat_data<- long_lat_file[-1,]

ind_long_gret_180<- which(long_lat_data[,1] > 190)
long_lat_data_trans<- long_lat_data
long_lat_data_trans[ind_long_gret_180,1]<- long_lat_data[ind_long_gret_180,1] - 360


sigfnt_level<- 0.1


## Plot the number of changes _______________________
actul_data<- oper[-1,]

number_trend<- matrix(nrow = nrow(long_lat_data), ncol = 1)
for (v in 1:ncol(actul_data)){
  
  temp_var<- actul_data[,v]
  
  numb_trend_en<- matrix(0,nrow = nrow(long_lat_data), ncol = length(temp_var))
  for (e in 1:length(temp_var)){
    
    temp_en<- temp_var[[e]]
    
    ind_sig<- which(temp_en < sigfnt_level)
    
    numb_trend_en[ind_sig,e]<- 1
  }
  
  sum_numb_trend_en<- apply(numb_trend_en,1,sum)
  
  number_trend<- cbind(number_trend,matrix(sum_numb_trend_en, ncol = 1))
}


data_numb_trend<- number_trend[,-1]


# 
# shp <- readOGR(dsn = file.path("D:/Test_scale/shapefile/world-administrative-boundaries/world-administrative-boundaries.shp"), stringsAsFactors = F)
# #coords <- coordinates(shp)
# summary(shp@data)
# map <- ggplot() + geom_polygon(data = shp, aes(x = long, y = lat, group = group), colour = "black", fill = NA)
# 
# map + theme_void()







mu_ind<- c(1,3,5)
sigma_ind<- c(2,4,6)

var_pr<- c(1,2)
var_tmax<- c(3,4)
var_tmin<- c(5,6)


## GG ploting
for (v in 1:ncol(data_numb_trend)){
  
  temp_data<- cbind(long_lat_data_trans,matrix(data_numb_trend[,v], ncol = 1))
  
  ind_zero<- which(temp_data[,3] == 0)
  
  temp_data[ind_zero,3]<- 0 
  
  df_data<- data.frame(temp_data)
  names(df_data)<- c("lon","lat","var")
  
  
  
  if (v %in% var_pr == T){
    vr<- "Pr"
  }else if (v %in% var_tmax == T){
    vr<- "Tmax"
  }else if (v %in% var_tmin == T){
    vr<- "Tmin"
  }
  
  
  if (v %in% mu_ind == T){
    paramtr<- "mu"
  }else if (v %in% sigma_ind == T){
    paramtr<- "sigma"
  }
  
  
  
  
  
  my_theme <- theme_bw() + theme(panel.ontop=TRUE, panel.background=element_blank())
  my_cols <- scale_color_distiller(vr,palette='Spectral',breaks = c(0, 2.5, 5, 7.5, 10), limits = c(0,10))
  my_fill <- scale_fill_distiller(vr,palette='Spectral',breaks = c(0, 2.5, 5, 7.5, 10), limits = c(0,10))
  
  
  
  
  
  ggplot(df_data, aes(y=lat, x=lon, color=var)) +
    geom_point(size=2, shape=15) +
    borders('world', xlim=range(df_data$lon), ylim=range(df_data$lat), colour='black',size=1) + my_theme + my_cols +
    theme(axis.text.x = element_text(face="bold", color="#993333", size=30, angle=0),
          axis.text.y = element_text(face="bold", color="#993333", size=30, angle=0)) +
    xlab("") + #Record Length
    ylab("") + #Percentage of records with trend at 10% significance level
    #theme(legend.position="none")
    #coord_map('lambert',lat0=30, lat1=65, xlim=c(min(df_data$lon), max(df_data$lon)), ylim=c(min(df_data$lat), max(df_data$lat)))
    
    scale_x_continuous(breaks=c(-100,0,100), labels=c("100W", "0", "100E"))+
    scale_y_continuous(breaks=c(-50,0,50), labels=c("50S", "0", "50N"))
  #scale_x_discrete(breaks=c(-100,0,100), labels=c("100°W", "0°", "100°E"))+
  #scale_y_discrete(breaks=c(-50,0,50), labels=c("50°N", "0°", "50°S"))
  
  
  
  
  ggsave(paste(vr,"_",quantty,"_",paramtr,"_","MPI_LR",".png",sep=""),
         plot = last_plot(),
         device = "png",
         path = "D:/Kalai_IITR_office_pc/trend_scale/cmip6/vr/historical/MPI_LR/",
         scale = 1,
         width = 12,
         height = 7,
         units = c("in"),
         dpi = 300,
         limitsize = TRUE,
         bg = NULL)
  
}














