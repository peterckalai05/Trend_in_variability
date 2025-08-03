




library(magrittr)
library(multipanelfigure)
library(extRemes)
library(Kendall)
library(ggplot2)
library(gridExtra)
library(trend)


data_nino<- read.csv("D:/Kalai_IITR_office_pc/Climate_Indices/Nino_index/nino3.long.anom.csv")
#data_nino<- read.csv("D:/Kalai_IITR_office_pc/Climate_Indices/Nino_index/nino12.long.anom.csv")
#data_nino<- read.csv("D:/Kalai_IITR_office_pc/Climate_Indices/Nino_index/nino34.long.anom.csv")
#data_nino<- read.csv("D:/Kalai_IITR_office_pc/Climate_Indices/Nino_index/nino4.long.anom.csv")

## ____________________ Only do for nino 3 and nino 4 ___________ ONLY mean




years_of_data<- c(1870:2023)

months_of_data<- 12


total_data_points<- length(years_of_data)*months_of_data


data_nino_new<- data_nino[1:total_data_points,]

mean_nino<- matrix(nrow = length(years_of_data), ncol = 1)
max_nino<- matrix(nrow = length(years_of_data), ncol = 1)

for (i in 1:length(years_of_data)){
  
  
  end_ind<- i*12
  start_ind<- (end_ind - 12 )+ 1
  
  temp_series<- data_nino_new[start_ind:end_ind,2]
  
  mean_nino[i,1]<- mean(temp_series)
  max_nino[i,1]<- max(temp_series)
  
  
}




time_series<- mean_nino
#time_series<- max_nino
window<- 2

MK_test<- MannKendall(time_series)
#source("D:/Test_scale/ptr/st_dev_ser.R")
#source("D:/Test_scale/ptr/abs_diff_ser.R")

if (MK_test$sl < 0.1){
  num_ser<- 1:nrow(time_series)
  
  lm_model<- lm(time_series ~ num_ser)
  
  detrend_ser<- time_series - (num_ser*lm_model$coefficients[2])
  #plot(num_ser,time_series)
  #plot(num_ser,detrend_ser)
  #std_series<- st_dev_ser(detrend_ser,window)
  
  std_series<- abs_diff_ser(detrend_ser,window)
  vr_series<- (time_series - (lm_model$coefficients[1] + num_ser*lm_model$coefficients[2]))^2
  root_vr_series<- ((time_series - (lm_model$coefficients[1] + num_ser*lm_model$coefficients[2]))^2)^0.5
  mk_test_sd<- MannKendall(std_series)
  mk_test_vr<- MannKendall(vr_series)
  mk_test_root_vr<- MannKendall(root_vr_series)
}else {
  #std_series<- st_dev_ser(time_series,window)
  
  std_series<- abs_diff_ser(time_series,window)
  vr_series<- (time_series - mean(time_series))^2
  root_vr_series<- ((time_series - mean(time_series))^2)^0.5
  mk_test_sd<- MannKendall(std_series)
  mk_test_vr<- MannKendall(vr_series)
  mk_test_root_vr<- MannKendall(root_vr_series)
}





MK_test_mean<- MK_test
mk_test_sd_mean<- MannKendall(std_series)
mk_test_sd_vr_mean<- MannKendall(vr_series)
mk_test_sd_vr_r_mean<- MannKendall(root_vr_series)
#mk_test_sd_sen_max<- MannKendall(std_series_sen)



#___________________________ Mean Plot
## Plots here_____________________________________________

a<- data.frame(cbind(matrix(1:nrow(std_series)),std_series))
names(a)<- c("time_step","std_ser")
ggplot(data = a,aes(x=time_step,y=std_ser))+geom_point(size=3, shape=16, colour="black")+ylim(-1,2)+geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Absolute difference series")+ ggtitle("Mean") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6),
        
  )+annotate(geom="text", x=135, y=1.8, label=paste("p-value=",round(mk_test_sd_mean$sl,2),sep=""),color="red", size=6)


a<- data.frame(cbind(matrix(1:nrow(time_series)),time_series))
names(a)<- c("time_step","time_series")
ggplot(data = a,aes(x=time_step,y=time_series))+geom_point(size=3, shape=16, colour="black")+ylim(-2,4)+
  #geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Temperature Anomalies (Nino)")+ ggtitle("Mean") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6)
  )+annotate(geom="text", x=135, y=3.8, label=paste("p-value=",round(MK_test_mean$sl,2),sep=""),color="red", size=6)


##Plot for_VR
a<- data.frame(cbind(matrix(1:nrow(vr_series)),vr_series))
names(a)<- c("time_step","time_series")
ggplot(data = a,aes(x=time_step,y=time_series))+geom_point(size=3, shape=16, colour="black")+ylim(-1,2)+
  #geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Series by removal of Expected value as per VR")+ ggtitle("Mean") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6)
  )+annotate(geom="text", x=135, y=1.8, label=paste("p-value=",round(mk_test_sd_vr_mean$sl,2),sep=""),color="red", size=6)





##Plot for root _VR
a<- data.frame(cbind(matrix(1:nrow(root_vr_series)),root_vr_series))
names(a)<- c("time_step","time_series")
ggplot(data = a,aes(x=time_step,y=time_series))+geom_point(size=3, shape=16, colour="black")+ylim(-1,2)+
  #geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Series by removal of Expected value as per RVR")+ ggtitle("Mean") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6)
  )+annotate(geom="text", x=135, y=1.8, label=paste("p-value=",round(mk_test_sd_vr_r_mean$sl,2),sep=""),color="red", size=6)












#__________________________________________________________Max
time_series<- max_nino
window<- 2

MK_test<- MannKendall(time_series)
#source("D:/Test_scale/ptr/st_dev_ser.R")
#source("D:/Test_scale/ptr/abs_diff_ser.R")

source("D:/Kalai_IITR_office_pc/trend_in_variability/ptr/abs_diff_ser.R")

if (MK_test$sl < 0.1){
  num_ser<- 1:nrow(time_series)
  
  lm_model<- lm(time_series ~ num_ser)
  
  detrend_ser<- time_series - (num_ser*lm_model$coefficients[2])
  #plot(num_ser,time_series)
  #plot(num_ser,detrend_ser)
  #std_series<- st_dev_ser(detrend_ser,window)
  
  std_series<- abs_diff_ser(detrend_ser,window)
  vr_series<- (time_series - (lm_model$coefficients[1] + num_ser*lm_model$coefficients[2]))^2
  root_vr_series<- ((time_series - (lm_model$coefficients[1] + num_ser*lm_model$coefficients[2]))^2)^0.5
  mk_test_sd<- MannKendall(std_series)
  mk_test_vr<- MannKendall(vr_series)
  mk_test_root_vr<- MannKendall(root_vr_series)
}else {
  #std_series<- st_dev_ser(time_series,window)
  
  std_series<- abs_diff_ser(time_series,window)
  vr_series<- (time_series - mean(time_series))^2
  root_vr_series<- ((time_series - mean(time_series))^2)^0.5
  mk_test_sd<- MannKendall(std_series)
  mk_test_vr<- MannKendall(vr_series)
  mk_test_root_vr<- MannKendall(root_vr_series)
}




MK_test_max<- MK_test
mk_test_sd_max<- MannKendall(std_series)
mk_test_sd_vr_max<- MannKendall(vr_series)
mk_test_sd_vr_r_max<- MannKendall(root_vr_series)
#mk_test_sd_sen_max<- MannKendall(std_series_sen)



#___________________________ MAx Plot
## Plots here_____________________________________________

a<- data.frame(cbind(matrix(1:nrow(std_series)),std_series))
names(a)<- c("time_step","std_ser")
ggplot(data = a,aes(x=time_step,y=std_ser))+geom_point(size=3, shape=16, colour="black")+ylim(-1,2)+geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Absolute difference series")+ ggtitle("Max") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6),
        
  )+annotate(geom="text", x=135, y=1.8, label=paste("p-value=",round(mk_test_sd_max$sl,2),sep=""),color="red", size=6)


a<- data.frame(cbind(matrix(1:nrow(time_series)),time_series))
names(a)<- c("time_step","time_series")
ggplot(data = a,aes(x=time_step,y=time_series))+geom_point(size=3, shape=16, colour="black")+ylim(-2,4)+
  #geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Generated records (Normal distribution)")+ ggtitle("Max") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6)
  )+annotate(geom="text", x=135, y=3.8, label=paste("p-value=",round(MK_test_max$sl,2),sep=""),color="red", size=6)


##Plot for_VR
a<- data.frame(cbind(matrix(1:nrow(vr_series)),vr_series))
names(a)<- c("time_step","time_series")
ggplot(data = a,aes(x=time_step,y=time_series))+geom_point(size=3, shape=16, colour="black")+ylim(-1,2)+
  #geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Series by removal of Expected value as per VR")+ ggtitle("Max") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6)
  )+annotate(geom="text", x=135, y=1.8, label=paste("p-value=",round(mk_test_sd_vr_max$sl,2),sep=""),color="red", size=6)





##Plot for root _VR
a<- data.frame(cbind(matrix(1:nrow(root_vr_series)),root_vr_series))
names(a)<- c("time_step","time_series")
ggplot(data = a,aes(x=time_step,y=time_series))+geom_point(size=3, shape=16, colour="black")+ylim(-1,2)+
  #geom_smooth(method=lm, se=FALSE)+
  #ggtitle("Plot of length \n by dose") +
  xlab("Time (Year)") + ylab("Series by removal of Expected value as per RVR")+ ggtitle("Max") +
  theme(axis.text.x = element_text(face="bold", color="peru", size=14, angle=0),
        axis.text.y = element_text(face="bold", color="peru", size=14, angle=0),
        #plot.title = element_text(color="red", size=14, face="bold.italic"),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        
        legend.position = c("left","top"),
        legend.justification = c("left", "top"),
        legend.box.just = "right",
        legend.margin = margin(6, 6, 6, 6)
  )+annotate(geom="text", x=135, y=1.8, label=paste("p-value=",round(mk_test_sd_vr_r_max$sl,2),sep=""),color="red", size=6)






## ____________________________________________________________________














MK_test_max
mk_test_sd_max
mk_test_sd_vr_r_max

MK_test_mean
mk_test_sd_mean
mk_test_sd_vr_r_mean










