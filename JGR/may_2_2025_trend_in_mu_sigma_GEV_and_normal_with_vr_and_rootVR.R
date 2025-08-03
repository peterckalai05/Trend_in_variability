

rm(list = ls())
library(magrittr)
library(multipanelfigure)
library(extRemes)
library(Kendall)
library(ggplot2)
library(gridExtra)




type_dist<- "GEV"
#type_dist<- "norm"




#______________________________________________________________________________________________
sample_length<- 1000

percentage_increase<- c(1,2,3,5)

for (i in 1:length(percentage_increase)){
  
  
  record_sample<- c(25,50,75,100,125,150,175,200)
  p_value_mu_sigma<- matrix(nrow = sample_length,ncol = 1)
  for (r in 1:length(record_sample)){
    
    
    mk_mu_trend<- matrix(nrow = sample_length, ncol = 1)
    mk_sd_trend<- matrix(nrow = sample_length, ncol = 1)
    mk_sd_trend_vr<- matrix(nrow = sample_length, ncol = 1)
    mk_sd_trend_vr_r<- matrix(nrow = sample_length, ncol = 1)
    mk_sd_trend_sen<- matrix(nrow = sample_length, ncol = 1)
    for (s in 1:sample_length){
      record_length<- record_sample[r]
      window<- 2
      mu_0<- 10
      mu_1<- (mu_0/100)*percentage_increase[i]
      sigma_0<- 5
      sigma_1<- (sigma_0/100)*percentage_increase[i]
      xi_0<- 0.1
      
      #rnorm(3, mean=10, sd=2)
      time_series<- matrix(nrow = record_length, ncol = 1)
      for (t in 1:record_length){
        
        temp_mu<- mu_0 + (mu_1*t)
        
        temp_sigma<- sigma_0 + (sigma_1*t)
        
        
        if (type_dist == "GEV"){
          time_series[t,1]<- revd(1, loc=temp_mu, scale=temp_sigma,shape = xi_0)
        }else{
          time_series[t,1]<- rnorm(1, mean=temp_mu, sd=temp_sigma)
        }
        
        
        
      }
      
      MK_test<- MannKendall(time_series)
      #source("D:/Test_scale/ptr/st_dev_ser.R")
      #source("D:/Test_scale/ptr/abs_diff_ser.R")
      source("D:/Kalai_IITR_office_pc/trend_in_variability/ptr/abs_diff_ser.R")
      
      
      if (MK_test$sl < 0.1){
        num_ser<- 1:nrow(time_series)
        
        lm_model<- lm(time_series ~ num_ser)
        
        sen_slope<- sens.slope(time_series, conf.level = (1-0.1))
        
        sen_detrend_ser<- time_series - (num_ser*(sen_slope$estimates))
        
        detrend_ser<- time_series - (num_ser*lm_model$coefficients[2])
        
        
        #plot(num_ser,time_series)
        #plot(num_ser,detrend_ser)
        #std_series<- st_dev_ser(detrend_ser,window)
        
        std_series<- abs_diff_ser(detrend_ser,window)
        std_series_sen<- abs_diff_ser(sen_detrend_ser,window)
        #mk_test_sd<- MannKendall(std_series)
        
        std_series_vr<- (time_series - (lm_model$coefficients[1] + (num_ser*lm_model$coefficients[2])))^2
        std_series_vr_r<- ((time_series - (lm_model$coefficients[1] + (num_ser*lm_model$coefficients[2])))^2)^(0.5)
        
        
      }else {
        #std_series<- st_dev_ser(time_series,window)
        std_series<- abs_diff_ser(time_series,window)
        #mk_test_sd<- MannKendall(std_series)
        
        std_series_sen<- abs_diff_ser(time_series,window)
        
        num_ser<- 1:nrow(time_series)
        lm_model<- lm(time_series ~ num_ser)
        
        std_series_vr<- (time_series - (lm_model$coefficients[1]))^2
        std_series_vr_r<- ((time_series - (lm_model$coefficients[1]))^2)^(0.5)
      }
      
      
      mk_test_sd<- MannKendall(std_series)
      mk_test_sd_vr<- MannKendall(std_series_vr)
      mk_test_sd_vr_r<- MannKendall(std_series_vr_r)
      mk_test_sd_sen<- MannKendall(std_series_sen)
      
      #plot(1:nrow(std_series),std_series)
      #MK_test
      #mk_test_sd
      mk_mu_trend[s,1]<- MK_test$sl
      mk_sd_trend[s,1]<- mk_test_sd$sl
      mk_sd_trend_vr[s,1]<- mk_test_sd_vr$sl
      mk_sd_trend_vr_r[s,1]<- mk_test_sd_vr_r$sl
      mk_sd_trend_sen[s,1]<- mk_test_sd_sen$sl
      
      
      cat(s)
    }
    
    p_value_mu_sigma<- cbind(p_value_mu_sigma,mk_mu_trend)
    p_value_mu_sigma<- cbind(p_value_mu_sigma,mk_sd_trend)
    #p_value_mu_sigma<- cbind(p_value_mu_sigma,mk_sd_trend_sen)
    
    p_value_mu_sigma<- cbind(p_value_mu_sigma,mk_sd_trend_vr)
    p_value_mu_sigma<- cbind(p_value_mu_sigma,mk_sd_trend_vr_r)
  }
  
  p_value_mu_sigma<- p_value_mu_sigma[,-1]
  
  
  #Convert to percentage
  signific_lim<- 0.1
  percentage_values_pval<- matrix(nrow = 1, ncol = ncol(p_value_mu_sigma))
  for (c in 1:ncol(p_value_mu_sigma)){
    
    percentage_values_pval[1,c]<- (length(which(p_value_mu_sigma[,c] < signific_lim))/nrow(p_value_mu_sigma))*100
    
  }
  
  # percentage_values_pval<- data.frame(t(percentage_values_pval))
  # #percentage_values_pval<- cbind(percentage_values_pval,c("MU","SIG","MU","SIG","MU","SIG","MU","SIG","MU","SIG","MU","SIG","MU","SIG","MU","SIG"))
  # percentage_values_pval<- cbind(percentage_values_pval,c("MU","SIG","VR","RVR","MU","SIG","VR","RVR","MU","SIG","VR","RVR","MU","SIG","VR","RVR","MU","SIG","VR","RVR","MU","SIG","VR","RVR","MU","SIG","VR","RVR","MU","SIG","VR","RVR"))
  # 
  # 
  # #percentage_values_pval<- cbind(percentage_values_pval,c(25,25,50,50,75,75,100,100,125,125,150,150,175,175,200,200))
  # percentage_values_pval<- cbind(percentage_values_pval,c(25,25,25,25,50,50,50,50,75,75,75,75,100,100,100,100,125,125,125,125,150,150,150,150,175,175,175,175,200,200,200,200))
  # 
  # 
  # #percentage_values_pval<- cbind(percentage_values_pval,c("25","25","50","50","75","75","100","100","125","125","150","150","175","175","200","200"))
  # names(percentage_values_pval)<- c("values","group","record_length")
  # 
  # 
  # p <- ggplot(data=percentage_values_pval, aes(x=record_length, y=values, fill=group)) +
  #   geom_bar(stat="identity", color="black", position=position_dodge(width = 15)) + 
  #   theme(axis.text.x = element_text(face="bold", color="#993333", size=8, angle=90),
  #         axis.text.y = element_text(face="bold", color="#993333", size=12, angle=0)) +
  #   xlab("") + #Record Length
  #   ylab("") + #Percentage of records with trend at 10% significance level
  #   scale_x_continuous(breaks = percentage_values_pval$record_length)
  # #+theme_minimal()
  # # Use custom colors
  # p<- p + scale_fill_manual(values=c('#87CEEB','black','orange','blue'), name="Trend",
  #                           labels=c(expression(paste("  ",mu, sep = "")), expression(paste("  ",sigma, sep = "")),"VR","RT_VR"))
  # 
  # p<- p + theme(legend.title = element_text(colour="black", size=20, face="bold"))
  # if (i==0){
  #   p<- p  + theme(legend.position=c(0.2,0.70))
  # }else{
  #   p<- p  + theme(legend.position="none")
  # }
  # #p<- p  + theme(legend.position=c(0.2,0.70))
  # p<- p + theme(legend.text = element_text(colour="black", size = 25, face = "bold"))
  # p<- p + annotate(geom="text", x=113, y=105, label=paste("Case ",i,": ",percentage_increase[i],"% trend in parameter(s)",sep=""),color="red", size=2)
  # #p + scale_fill_brewer(palette="Blues")
  # 
  # p
  # 
  # ggsave(paste("GEV_sigma_",percentage_increase[i],"_pcnt",".png",sep=""),
  #        plot = last_plot(),
  #        device = "png",
  #        path = "D:/Test_scale/results/year_2024_results/abs_bias",
  #        scale = 1,
  #        width = NA,
  #        height = NA,
  #        units = c("in"),
  #        dpi = 300,
  #        limitsize = TRUE,
  #        bg = NULL)
  # 
  # 
  # 
  # assign(paste("q_",i,sep=""),p)
  
  
  # colors = c('#87CEEB','black','orange','blue','pink')
  # record_length <- c("25","50","75","100","125","150","175","200")
  # method <- c("Mu", "Abs_SD","Abs_sen", "VR", "R_VR")
  # 
  # Values <- matrix(c(percentage_values_pval[1,]),
  #                  nrow = 5, ncol = 8, byrow = F)
  
  
  
  colors = c('#87CEEB','black','blue','pink')
  record_length <- c("25","50","75","100","125","150","175","200")
  method <- c("Mu", "Abs_SD", "VR", "R_VR")
  
  Values <- matrix(c(percentage_values_pval[1,]),
                   nrow = 4, ncol = 8, byrow = F)
  
  
  # Create the bar chart
  if (type_dist == "GEV"){
    png(paste("D:/Kalai_IITR_office_pc/trend_scale/simulation/all/mu_sigma/","GEV_mu_sigma_",percentage_increase[i],"_pcnt",".png",sep=""))
    
  }else{
    png(paste("D:/Kalai_IITR_office_pc/trend_scale/simulation/all/mu_sigma/","nor_mu_sigma_",percentage_increase[i],"_pcnt",".png",sep=""))
    
  }
  # 
  op <- par(mar = c(7,4.5,4,2) + 0.4)
  barplot(Values, main = "", names.arg = record_length,
          xlab = "", ylab = "",#main=paste(percentage_increase[i],"% trend in parameter(s)",sep=""),
          col = colors, beside = TRUE,
          ,lwd=2, cex.names = 1.2,font.axis = 2,boxlty = 1,cex.lab=2,cex.axis=2.2,boxwex=0.4,boxlwd=1,staplewex = 0.5,staplelwd=2,whisklty = 1,whisklwd=2,outpch = 1,outcex = 1,cex.main=1.5,bty="n",outline = F,ylim=c(0,100),las=2,
          xaxt = "n")
  axis(1, at = c(3,8,13,18,23,28,33,38),labels = c(record_length), cex.axis = 1.8,cex.lab=2.2,cex.names = 1.4,las=2)  # Adjust x-axis label size
  
  
  
  #box(lwd=2)
  #annotate(geom="text", x=113, y=105, label=paste("Case ",i,": ",percentage_increase[i],"% trend in parameter(s)",sep=""),color="red", size=2)
  mtext(paste("Case ",i,": ",percentage_increase[i],"% trend in parameter(s)",sep=""), side=3, cex = 2.2, col = "red")
  
  # Add the legend to the chart
  #legend("topleft", method, cex = 1.2, fill = colors)
  
  dev.off()
  # png(paste("D:/Research_IIT_Roorkee/Record_breaking_events/plots/copula/","boxplot_ABiasPercentage.png",sep = ""))
  # op <- par(mar = c(7,4.5,4,2) + 0.4)
  # boxplot(a_bias_percent_df, names = c(names_copula),xlab="",ylab="Percentage A-Bias (%)",main=paste("Percentage A-Bias of the SUM ",sep = ""),boxlty = 1,cex.lab=1.5,cex.axis=1.5,boxwex=0.4,boxlwd=1,staplewex = 0.5,staplelwd=2,whisklty = 1,whisklwd=2,outpch = 1,outcex = 1,cex.main=1.5,bty="n",outline = F,ylim=c(0,40),las=2)
  # #boxplot(euc_dist_mag_samp_df, main=paste(temp_dist," - Mag",sep = ""))
  # box(lwd=2)
  # dev.off()
  
  # # create dummy data
  # data <- data.frame(
  #   name=letters[1:5],
  #   value=sample(seq(4,15),5)
  # )
  # 
  # # barplot
  # barplot( height=data$value, names=data$name , density=c(5,10,20,30,7) , angle=c(0,45,90,11,36) , col="brown"   )
  # 
}




