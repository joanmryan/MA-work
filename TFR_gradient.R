library(tidyverse)
library(foreign)
library(lattice)
library(ggeffects)
library(broom)
library(gridExtra)
library(RColorBrewer)
library(fields)
library(sjPlot)
library(ggplot2)
library(xtable)
library(ggrepel)
library(stargazer)

rm(list=ls())
setwd("C:/Users/joanm/OneDrive/Documents/Penn MA")

raw <- tbl_df(read.csv("data.csv"))
controls <- tbl_df(read.csv("C:/Users/joanm/OneDrive/Documents/Penn MA/data/controls.csv"))
cnts <- tbl_df(read.csv("C:/Users/joanm/OneDrive/Documents/Data/CNTS/2018 CNTSDATA_Africa.csv"))



## TFRrev: Bryant - peak after which 5% drop occurs, IF doesn't rise above 5% drop again, AND IF TFR-0.25 after onset
data <- raw %>% group_by(Location) %>%                        #Method 4: Bryant's revised
  mutate(maxTFR=max(TFR),
         maxYear=min(Year[TFR==maxTFR]),
         Year5=min(Year[TFR<=0.95*maxTFR & Year>maxYear]),
         TFRpeak5=min(maxYear[TFR<=0.95*maxTFR & Year>maxYear]),
         TFRpeak5Lag=TFRpeak5+5,
         TFRrev=ifelse(all(TFR[Year>=Year5]<=0.95*maxTFR[Year>=Year5]),
                       
                       ifelse(TFR[Year==TFRpeak5Lag]<=TFR[Year==TFRpeak5]-0.25,
                              TFRpeak5,
                              TFRpeak5Lag),
                       
                       unique(Year[TFR<=0.95*maxTFR & Year>maxYear])[2])
  )


TFRgrad <- data.frame(data.frame(matrix(ncol = 4, nrow = 0)))
colnames(TFRgrad) <- c("Location", "pre.grad", "post.grad", "TFRrev")


#group_by, grad
#Location
for (i in 1:length(unique(data$Location))) {
  
  temp <- data[data$Location==unique(data$Location)[i],]
  
  TFRgrad[i,1] <- as.character(unique(temp$Location))
  
}

#pregrad
for (i in 1:length(unique(data$Location))) {
    
   temp <- data[data$Location==unique(data$Location)[i],]
  
   temp.reg <- lm(temp$TFR[temp$Year %in% seq(1953,unique(temp$TFRrev),5)] ~ seq(1953,unique(temp$TFRrev),5))
  
   TFRgrad[i,2] <- temp.reg[[1]][2]
  
}

#postgrad
for (i in 1:length(unique(data$Location))) {
  
  temp <- data[data$Location==unique(data$Location)[i],]
  
  temp.reg <- lm(temp$TFR[temp$Year %in% seq(unique(temp$TFRrev),2013,5)] ~ seq(unique(temp$TFRrev),2013,5))
  
  TFRgrad[i,3] <- temp.reg[[1]][2]
  
}

#TFRrev
for (i in 1:length(unique(data$Location))) {
  
  temp <- data[data$Location==unique(data$Location)[i],]
  
  TFRgrad[i,4] <- unique(temp$TFRrev)
  
}

#data %>% group_by(Location) %>%
  #do(lm=lm(TFR[Year %in% seq(1953,unique(TFRrev                                                                                   ),5)] ~ seq(1953,unique(TFRrev),5), data=.)) %>%
  #mutate(preslope=summary(lm)$coeff[2]) %>%
  #select(-lm)

##MOZAMBIQUE is the problem. only two years before TFRrev year
#test <- data %>% filter(Location %in% c("Mozambique"))


#test2 <- test %>% group_by(Location) %>%
  #do(lm=lm(TFR[Year %in% seq(1953,unique(TFRrev),5)] ~ seq(1953,unique(TFRrev),5), data=.)) %>%
  #mutate(preslope=summary(lm)$coeff[2]) %>%
  #select(-lm)

#i give up i'm going to do a loop (refer above)



#creating domestic conflict variable
cnts$Weighted.Conflict.Index

for (i in 1:length(unique(data$LocID))) {
  
  temp <- cnts[cnts$World.Bank.Code==unique(data$LocID)[i],]
  
  temp.TFRrev <- unique(data$TFRrev[data$Location==unique(data$Location)[i],])
  
  conflict[i,1] <- as.character(unique(temp$World.Bank.Code))
  
  conflict[i,2] <- (cnts$Weighted.Conflict.Index[cnts$Year %in% seq(temp.TFRrev:temp.TFRrev+20)])/20

  
}










#joining IV into TFRgrad df
TFRgrad[,5] <- data$Ruler[match(TFRgrad$Location, data$Location)]
TFRgrad[,6] <- data$YInd[match(TFRgrad$Location, data$Location)]
TFRgrad[,7] <- data$NatInd[match(TFRgrad$Location, data$Location)]
colnames(TFRgrad)[5:7] <- c("Ruler", "YInd", "NatInd")


#reg
summary(lm(post.grad~Ruler  + TFRrev + controls$euronew1900 + controls$lat_abst + controls$landlock, data=TFRgrad))
summary(lm(pre.grad~ Ruler + TFRrev  + controls$lat_abst+ controls$landlock + controls$religion, data=TFRgrad))

plot(x=TFRgrad$Ruler, y=TFRgrad$pre.grad)
plot(x=TFRgrad$Ruler, y=TFRgrad$post.grad)
