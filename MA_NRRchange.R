library(tidyverse)
library(foreign)
library(lattice)
library(ggeffects)
library(broom)
library(gridExtra)
library(RColorBrewer)
library(fields)
library(pander)
library(sjPlot)
library(ggplot2)
library(xtable)
library(ggrepel)

rm(list=ls())
setwd("C:/Users/Joan/OneDrive/Documents/Penn MA")

raw <- tbl_df(read.csv("data.csv"))

### IDENTIFYING TIME OF NRR ONSET ###

#method 1: princeton project: first year of 10% decline
#method 2: casterline: 10% decline and onset at peak
#method 3: bongaarts: first year of 5% decline 
#          AND cannot rise above 5% decline again
#method 4: bryant: 5% decline and onset at peak
#          AND decline by 0.25 in next 5 years
#          otherwise, 5 years later considered


## METHOD 1 (NRR10) : first 10% drop
## METHOD 2 (NRRpeak10) : peak after which 10% drop occurs
data <- raw %>% group_by(Location) %>%
  mutate(maxNRR=max(NRR),
         maxYear=min(Year[NRR==maxNRR]),
         NRR10=min(Year[NRR<=0.9*maxNRR & Year>maxYear]),      #Method 1: 10%
         NRRpeak10=min(maxYear[NRR<=0.9*maxNRR & Year>maxYear])  #Method 2: casterline 'peak fertility' rule
  )

## METHOD 3 (NRR5) : Bongaarts - first 5% drop, IF doesn't rise above 5% drop again
data <- data %>% group_by(Location) %>%
  mutate(Year5=min(Year[NRR<=0.95*maxNRR & Year>maxYear]),      #Method 3: bongaarts. 5% AND cannot go past threshold again
         NRR5= ifelse(all(NRR[Year>=Year5]<=0.95*maxNRR[Year>=Year5]),
                      Year5,
                      unique(Year[NRR<=0.95*maxNRR & Year>maxYear])[2])  
  )

## METHOD 4 (NRRrev) : Bryant - peak after which 5% drop occurs, IF doesn't rise above 5% drop again, AND IF NRR-0.25 after onset
data <- data %>% group_by(Location) %>%                        #Method 4: Bryant's revised
  mutate(NRRpeak5=min(maxYear[NRR<=0.95*maxNRR & Year>maxYear]),
         NRRpeak5Lag=NRRpeak5+5,
         NRRrev=ifelse(all(NRR[Year>=Year5]<=0.95*maxNRR[Year>=Year5]),
                       
                       ifelse(NRR[Year==NRRpeak5Lag]<=NRR[Year==NRRpeak5]-0.25,
                              NRRpeak5,
                              NRRpeak5Lag),
                       
                       unique(Year[NRR<=0.95*maxNRR & Year>maxYear])[2])
  )


#View(data[,c("Location", "NRR", "Year", "maxYear", "maxNRR", "NRR10", "NRRpeak10", "Year5", "NRR5", "NRRpeak5", "NRRpeak5Lag", "NRRrev")])
#View(data[,c("Location", "IMR", "Year", "maxYear", "maxIMR", "IMR10", "IMRpeak10", "Year5", "IMR5", "IMRpeak5", "IMRpeak5Lag", "IMRrev")])


#Some countries don't seem to have began transition
#change Inf to NA
data[data$NRR10==Inf,"NRR10"] <- NA
data[data$NRRpeak10==Inf,"NRRpeak10"] <- NA
data[data$NRR5==Inf,"NRR5"] <- NA
data[data$NRRpeak5==Inf, "NRRpeak5"] <- NA


#create new dataframe containing just time-invariant variables i.e. one row for each country
onset <- cbind("Location"=unique(data$Location),
               data[match(unique(data$Location),data$Location),"NRR10"], 
               data[match(unique(data$Location),data$Location),"NRR5"],
               data[match(unique(data$Location),data$Location),"NRRpeak10"],
               data[match(unique(data$Location),data$Location),"NRRrev"],
               data[match(unique(data$Location),data$Location),"Ruler"],
               data[match(unique(data$Location),data$Location),"YInd"],
               data[match(unique(data$Location),data$Location),"NatInd"])

### GRAPHICS ####
#DESCRIPTIVES of COLONIAL VARIABLES##
table(onset$Ruler)

barplot(table(onset$YInd),
        yaxp=c(0,20,5),
        xlab="Year of Independence",
        ylab="Frequency",
        main="Distribution of African Countries By Year of Independence")

table(onset$NatInd)


#in table form
table(onset$NRR10,useNA="always")
table(onset$NRRpeak10,useNA="always")
table(onset$NRR5,useNA="always")
table(onset$NRRrev,useNA="always")

#dist of onsetNRR
barplot(table(onset$NRR10),
        yaxp=c(0,11,11),
        xlab="Onset of NRR Decline (Year)",
        ylab="Frequency",
        main="Princeton 10% Threshold")

barplot(table(onset$NRRpeak10),
        yaxp=c(0,11,11),
        xlab="Onset of NRR Decline (Year)",
        ylab="Frequency",
        main="Casterline's Peak Fertility Rule")


barplot(table(onset$NRR5),
        yaxp=c(0,11,11),
        xlab="Onset of NRR Decline (Year)",
        ylab="Frequency",
        main="Bongaarts' Revised 5% Threshold")


barplot(table(onset$NRRrev),
        yaxp=c(0,11,11),
        xlab="Onset of NRR Decline (Year)",
        ylab="Frequency",
        main="Bryant's Revised Peak Fertility Rule")

#combining onsets grouped by the four methods
method.onset <- rbind( cbind(onset$NRR10,"Princeton 10% Threshold"),
                       cbind(onset$NRRpeak10,"Casterline's Peak (10%)"),
                       cbind(onset$NRR5, "Bongaarts' 5% Threshold"),
                       cbind(onset$NRRrev, "Bryant's Revised Peak (5%)") )

sjp.setTheme(title.align="center")
sjp.grpfrq(method.onset[,1], method.onset[,2], show.prc=F,show.n=F,show.na=T,
           title="Frequency of Onsets of Fertility Decline Among African Countries Using Various Methods",
           legend.title="Method of Identifying Onset",
           axis.titles=c("Year of Onset of Fertility Decline","Frequency"))


##################
##COLONIAL RULER##

#DESCRIPTIVE PLOT

glob.Princeton <- ggplot(onset, aes(x = Ruler, y = NRR10, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Princeton 10% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler") +
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

glob.Casterline <- ggplot(onset, aes(x = Ruler, y = NRRpeak10, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Casterline's Peak Fertility (10%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

glob.Bongaarts <- ggplot(onset, aes(x = Ruler, y = NRR5, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Bongaarts' 5% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

glob.Bryant<- ggplot(onset, aes(x = Ruler, y = NRRrev, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Bryant's Revised Peak Fertility (5%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

grid.arrange(glob.Princeton, glob.Casterline, glob.Bongaarts,glob.Bryant,nrow=2,ncol=2)

#BIVARIATE OLS
onset$Ruler <- relevel(onset$Ruler, ref="Belgium")

ols.Rul.NRR10 <- lm(NRR10~Ruler,data=onset)
ols.Rul.NRRpeak10 <- lm(NRRpeak10~Ruler,data=onset)
ols.Rul.NRR5 <- lm(NRR5~Ruler,data=onset)
ols.Rul.NRRrev <- lm(NRRrev~Ruler,data=onset)

sjt.lm(ols.Rul.NRR10, ols.Rul.NRRpeak10, ols.Rul.NRR5, ols.Rul.NRRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_rul")


########################
##YEAR OF INDEPENDENCE##

#Descriptive Plot
globYear.Princeton <- ggplot(onset, aes(x = YInd, y = NRR10)) + 
  geom_point()+ geom_text_repel(aes(label=Location), size=2.5, box.padding=unit(0.2,"lines")) +
  ggtitle("Princeton 10% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Year of Independence") +
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8)) +
  scale_y_continuous(limits = c(1960,2015))

globYear.Casterline <-  ggplot(onset, aes(x = YInd, y = NRRpeak10)) + 
  geom_point() +geom_text_repel(aes(label=Location), size=2.5, box.padding=unit(0.2,"lines")) +
  ggtitle("Casterline's Peak Fertility (10%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Year of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8)) +
  scale_y_continuous(limits = c(1960,2015))

globYear.Bongaarts <- ggplot(onset, aes(x = YInd, y = NRR5)) + 
  geom_point() + geom_text_repel(aes(label=Location), size=2.5, box.padding=unit(0.2,"lines")) +
  ggtitle("Bongaarts' 5% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Year of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8)) +
  scale_y_continuous(limits = c(1960,2015))

globYear.Bryant<- ggplot(onset, aes(x = YInd, y = NRRrev)) + 
  geom_point() + geom_text_repel(aes(label=Location), size=2.5, box.padding=unit(0.2,"lines")) +
  ggtitle("Bryant's Revised Peak Fertility (5%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Year of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8)) +
  scale_y_continuous(limits = c(1960,2015))

grid.arrange(globYear.Princeton, globYear.Casterline, globYear.Bongaarts,globYear.Bryant,nrow=2,ncol=2)

#BIVARIATE OLS
ols.YInd.NRR10 <- lm(NRR10~YInd,data=onset)
ols.YInd.NRRpeak10 <- lm(NRRpeak10~YInd,data=onset)
ols.YInd.NRR5 <- lm(NRR5~YInd,data=onset)
ols.YInd.NRRrev <- lm(NRRrev~YInd,data=onset)

sjt.lm(ols.YInd.NRR10, ols.YInd.NRRpeak10, ols.YInd.NRR5, ols.YInd.NRRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_YInd")


##########################
##NATURE OF INDEPENDENCE##

#descriptive plots
globNat.Princeton <- ggplot(onset, aes(x = NatInd, y = NRR10, group=Location, colour=NatInd)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Princeton 10% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Nature of Independence") +
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

globNat.Casterline <- ggplot(onset, aes(x = NatInd, y = NRRpeak10, group=Location, colour=NatInd)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Casterline's Peak Fertility (10%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Nature of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

globNat.Bongaarts <- ggplot(onset, aes(x = NatInd, y = NRR5, group=Location, colour=NatInd)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Bongaarts' 5% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Nature of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

globNat.Bryant<- ggplot(onset, aes(x = NatInd, y = NRRrev, group=Location, colour=NatInd)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Bryant's Revised Peak Fertility (5%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Nature of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

grid.arrange(globNat.Princeton, globNat.Casterline, globNat.Bongaarts,globNat.Bryant,nrow=2,ncol=2)

#BIVARIATE OLS
ols.NatInd.NRR10 <- lm(NRR10~NatInd,data=onset)
ols.NatInd.NRRpeak10 <- lm(NRRpeak10~NatInd,data=onset)
ols.NatInd.NRR5 <- lm(NRR5~NatInd,data=onset)
ols.NatInd.NRRrev <- lm(NRRrev~NatInd,data=onset)

sjt.lm(ols.NatInd.NRR10, ols.NatInd.NRRpeak10, ols.NatInd.NRR5, ols.NatInd.NRRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_NatInd")

###OVERALL OLS REGRESSION###
sjt.lm(ols.Rul.NRRrev, ols.YInd.NRRrev, ols.NatInd.NRRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_all")

#boxplot of col.ruler using NRRrev
ggplot(onset, aes(x=Ruler,y=NRRrev,fill=Ruler)) +
  geom_boxplot() + 
  stat_summary(fun.y=mean, color="black", geom="point", shape=95, size=4) +
  geom_text(data=aggregate(NRRrev~Ruler,onset, mean), aes(label=trunc(NRRrev),y=NRRrev-.3),size=3) +
  scale_y_continuous(name="Year of Onset of NRR Decline") +
  ggtitle("Boxplot Depicting Ex-Colonies' Year of Onset of NRR Decline Grouped by Colonial Ruler") 


