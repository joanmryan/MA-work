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
library(stargazer)

rm(list=ls())
setwd("C:/Users/joanm/OneDrive/Documents/Penn MA")

raw <- tbl_df(read.csv("data.csv"))
controls <- tbl_df(read.csv("C:/Users/joanm/OneDrive/Documents/Penn MA/data/controls.csv"))

### IDENTIFYING TIME OF FERTILITY ONSET ###

#method 1: princeton project: first year of 10% decline
#method 2: casterline: 10% decline and onset at peak
#method 3: bongaarts: first year of 5% decline 
#          AND cannot rise above 5% decline again
#method 4: bryant: 5% decline and onset at peak
#          AND decline by 0.25 in next 5 years
#          otherwise, 5 years later considered


## METHOD 1 (TFR10) : first 10% drop
## METHOD 2 (TFRpeak10) : peak after which 10% drop occurs
data <- raw %>% group_by(Location) %>%
 mutate(maxTFR=max(TFR),
        maxYear=min(Year[TFR==maxTFR]),
        TFR10=min(Year[TFR<=0.9*maxTFR & Year>maxYear]),      #Method 1: 10%
        TFRpeak10=min(maxYear[TFR<=0.9*maxTFR & Year>maxYear])  #Method 2: casterline 'peak fertility' rule
        )

## METHOD 3 (TFR5) : Bongaarts - first 5% drop, IF doesn't rise above 5% drop again
data <- data %>% group_by(Location) %>%
  mutate(Year5=min(Year[TFR<=0.95*maxTFR & Year>maxYear]),      #Method 3: bongaarts. 5% AND cannot go past threshold again
         TFR5= ifelse(all(TFR[Year>=Year5]<=0.95*maxTFR[Year>=Year5]),
                     Year5,
                     unique(Year[TFR<=0.95*maxTFR & Year>maxYear])[2])  
         )

## METHOD 4 (TFRrev) : Bryant - peak after which 5% drop occurs, IF doesn't rise above 5% drop again, AND IF TFR-0.25 after onset
data <- data %>% group_by(Location) %>%                        #Method 4: Bryant's revised
  mutate(TFRpeak5=min(maxYear[TFR<=0.95*maxTFR & Year>maxYear]),
         TFRpeak5Lag=TFRpeak5+5,
         TFRrev=ifelse(all(TFR[Year>=Year5]<=0.95*maxTFR[Year>=Year5]),
                      
                       ifelse(TFR[Year==TFRpeak5Lag]<=TFR[Year==TFRpeak5]-0.25,
                             TFRpeak5,
                             TFRpeak5Lag),
                       
                      unique(Year[TFR<=0.95*maxTFR & Year>maxYear])[2])
          )


#View(data[,c("Location", "TFR", "Year", "maxYear", "maxTFR", "TFR10", "TFRpeak10", "Year5", "TFR5", "TFRpeak5", "TFRpeak5Lag", "TFRrev")])
#View(data[,c("Location", "IMR", "Year", "maxYear", "maxIMR", "IMR10", "IMRpeak10", "Year5", "IMR5", "IMRpeak5", "IMRpeak5Lag", "IMRrev")])


#Some countries don't seem to have began transition
#change Inf to NA
data[data$TFR10==Inf,"TFR10"] <- NA
data[data$TFRpeak10==Inf,"TFRpeak10"] <- NA

## DO THE SAME FOR IMR ##
data <- data %>% group_by(Location) %>%
  mutate(maxIMR=max(IMR),
         maxYear=min(Year[IMR==maxIMR]),
         IMR10=min(Year[IMR<=0.9*maxIMR & Year>maxYear]),               #Method 1: 10%
         IMRpeak10=min(maxYear[IMR<=0.9*maxIMR & Year>maxYear]),        #Method 2: casterline 'peak fertility' rule
         Year5=min(Year[IMR<=0.95*maxIMR & Year>maxYear]),              #Method 3: bongaarts. 5% AND cannot go past threshold again
         IMR5= ifelse(all(IMR[Year>=Year5]<=0.95*maxIMR[Year>=Year5]),
                      Year5,
                      unique(Year[IMR<=0.95*maxIMR & Year>maxYear])[2]),#Method 4: bryant's revised peak fertility
         IMRpeak5=min(maxYear[IMR<=0.95*maxIMR & Year>maxYear]),
         IMRpeak5Lag=IMRpeak5+5,
         IMRrev=ifelse(all(IMR[Year>=Year5]<=0.95*maxIMR[Year>=Year5]),
                       
                       ifelse(IMR[Year==IMRpeak5Lag]<=IMR[Year==IMRpeak5]-0.25,
                              IMRpeak5,
                              IMRpeak5Lag),
                       
                       unique(Year[IMR<=0.95*maxIMR & Year>maxYear])[2])
  )

#create new dataframe containing just time-invariant variables i.e. one row for each country
onset <- cbind("Location"=unique(data$Location),
               data[match(unique(data$Location),data$Location),"TFR10"], 
               data[match(unique(data$Location),data$Location),"TFR5"],
               data[match(unique(data$Location),data$Location),"TFRpeak10"],
               data[match(unique(data$Location),data$Location),"TFRrev"],
               data[match(unique(data$Location),data$Location),"IMR10"], 
               data[match(unique(data$Location),data$Location),"IMR5"],
               data[match(unique(data$Location),data$Location),"IMRpeak10"],
               data[match(unique(data$Location),data$Location),"IMRrev"],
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
table(onset$TFR10,useNA="always")
table(onset$TFRpeak10,useNA="always")
table(onset$TFR5,useNA="always")
table(onset$TFRrev,useNA="always")

table(onset$IMR10,useNA="always")
table(onset$IMRpeak10,useNA="always")
table(onset$IMR5,useNA="always")
table(onset$IMRrev,useNA="always")

#dist of onsetTFR
barplot(table(onset$TFR10),
        yaxp=c(0,11,11),
        xlab="Onset of TFR Decline (Year)",
        ylab="Frequency",
        main="Princeton 10% Threshold")

barplot(table(onset$TFRpeak10),
        yaxp=c(0,11,11),
        xlab="Onset of TFR Decline (Year)",
        ylab="Frequency",
        main="Casterline's Peak Fertility Rule")


barplot(table(onset$TFR5),
        yaxp=c(0,11,11),
        xlab="Onset of TFR Decline (Year)",
        ylab="Frequency",
        main="Bongaarts' Revised 5% Threshold")


barplot(table(onset$TFRrev),
        yaxp=c(0,11,11),
        xlab="Onset of TFR Decline (Year)",
        ylab="Frequency",
        main="Bryant's Revised Peak Fertility Rule")

sjp.frq(onset$TFRrev,
        title="Distribution of Onsets of Fertility Decline Among African Countries Using Bryant's Revised Peak Fertility Rule",
        axis.title=c("Year of Onset of Fertility Decline","Frequency"),
        wrap.title=110)
            

#combining onsets grouped by the four methods
method.onset <- rbind( cbind(onset$TFR10,"Princeton 10% Threshold"),
cbind(onset$TFRpeak10,"Casterline's Peak (10%)"),
cbind(onset$TFR5, "Bongaarts' 5% Threshold"),
cbind(onset$TFRrev, "Bryant's Revised Peak (5%)") )

sjp.setTheme(title.align="center")
sjp.grpfrq(method.onset[,1], method.onset[,2], show.prc=F,show.n=F,show.na=T,
           title="Frequency of Onsets of Fertility Decline Among African Countries Using Various Methods",
           legend.title="Method of Identifying Onset",
           axis.titles=c("Year of Onset of Fertility Decline","Frequency"))

#IMR
barplot(table(onset$IMR10),
        yaxp=c(0,11,11),
        xlab="Onset of IMR Decline (Year)",
        ylab="Frequency",
        main="Princeton 10% Threshold")

barplot(table(onset$IMRpeak10),
        yaxp=c(0,11,11),
        xlab="Onset of IMR Decline (Year)",
        ylab="Frequency",
        main="Casterline's Peak Fertility Rule")


barplot(table(onset$IMR5),
        yaxp=c(0,11,11),
        xlab="Onset of IMR Decline (Year)",
        ylab="Frequency",
        main="Bongaarts' Revised 5% Threshold")


barplot(table(onset$IMRrev),
        yaxp=c(0,11,11),
        xlab="Onset of IMR Decline (Year)",
        ylab="Frequency",
        main="Bryant's Revised Peak Fertility Rule")

##################
##COLONIAL RULER##

#DESCRIPTIVE PLOT

glob.Princeton <- ggplot(onset, aes(x = Ruler, y = TFR10, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Princeton 10% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler") +
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

glob.Casterline <- ggplot(onset, aes(x = Ruler, y = TFRpeak10, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Casterline's Peak Fertility (10%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

glob.Bongaarts <- ggplot(onset, aes(x = Ruler, y = TFR5, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Bongaarts' 5% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

glob.Bryant<- ggplot(onset, aes(x = Ruler, y = TFRrev, group=Location, colour=Ruler)) + 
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
grid.arrange(glob.Bryant)

#boxplot of bryant
pdf("bryantRul.pdf")

ggplot(onset, aes(x = Ruler, y = TFRrev, colour=Ruler)) +
  geom_boxplot() +
  ggtitle("Year of Onset of TFR Decline") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")

dev.off()

pdf("bryantRulNA.pdf")

ggplot(reg.data[!is.na(reg.data$logem4) & !is.na(reg.data$euronew1900),], aes(x = Ruler, y = TFRrev, colour=Ruler)) +
  geom_boxplot() +
  ggtitle("Year of Onset of TFR Decline Grouped By Colonial Ruler") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")

dev.off()

##PAPER DESCRIPTIVE PLOTS##
###########################
dev.off()


plotRul <- ggplot(reg.data[!is.na(reg.data$logem4) & !is.na(reg.data$euronew1900),], aes(x = Ruler, y = TFRrev, colour=Ruler)) +
  geom_boxplot() +
  ggtitle("Year of Onset of TFR Decline Grouped By Colonial Ruler") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Colonial Ruler")


plotEuro <- ggplot(reg.data, aes(x = euronew1900, y = TFRrev)) +
  geom_point() +
  ggtitle("Year of Onset of TFR Decline By Percentage of Population of European Descent") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("% of Population of European Descent in 1900")

plotMort <- ggplot(reg.data, aes(x = logem4, y = TFRrev)) +
  geom_line() +
  ggtitle("Year of Onset of TFR Decline By Log Settler Mortality") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Log Settler Mortality in Earliest Year Available")

plotYInd <- ggplot(reg.data, aes(x = YInd, y = TFRrev)) +
  geom_point() +
  ggtitle("Year of Onset of TFR Decline By Countries' Year of Independence") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Countries' Year of Independence From Colonial Rule")

grid.arrange(plotMort,plotEuro,plotRul,plotYInd,ncol=2)


#OLS WITH CONTROLS###
#####################
reg.data <- cbind(onset[onset$Location %in% controls$contr,],controls)

reg.data$Ruler <- relevel(reg.data$Ruler, ref="Britain")

ols.Rul <- glm(TFRrev ~ Ruler + 
                lat_abst + landlock + malfal94
               , data=reg.data)

ols.YInd <- lm(TFRrev ~ YInd + 
                lat_abst +  malfal94 + landlock + goldm 
               + zinc + oilres, data=reg.data)

ols.NatInd <- lm(TFRrev ~ NatInd + 
                   lat_abst +  malfal94   + landlock + goldm + iron
                 +  zinc + oilres, data=reg.data)

ols.Set <- glm(TFRrev ~ euronew1900 +
               lat_abst + malfal94 + landlock 
               , data=reg.data)

sjt.lm(ols.Rul, p.numeric=F, separate.ci.col = F)
sjt.lm(ols.Set, p.numeric=F, separate.ci.col=F)
stargazer(ols.Rul)



ols.Rul.TFR10 <- lm(TFR10~Ruler,data=onset)
ols.Rul.TFRpeak10 <- lm(TFRpeak10~Ruler,data=onset)
ols.Rul.TFR5 <- lm(TFR5~Ruler,data=onset)
ols.Rul.TFRrev <- lm(TFRrev~Ruler,data=onset)

sjt.lm(ols.Rul.TFR10, ols.Rul.TFRpeak10, ols.Rul.TFR5, ols.Rul.TFRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_rul")

#random shit that has significance

#no controls added has most significance with french AND indepenent.
#with landlock dummy and latitude, only has difference with french

m1 <- glm(TFRrev ~ logem4 + euronew1900 + Ruler
    # +logpgp95 control for GDP but this is only in year 1995
    , data=reg.data)

m2 <- glm(TFRrev ~ logem4 + euronew1900 + Ruler
                  + lat_abst + landlock + malfal94
                  , data=reg.data)

m3 <- glm(TFRrev ~ logem4 + euronew1900 + Ruler + YInd
            #+ lat_abst + landlock + malfal94
           , data=reg.data)

m4 <-  glm(TFRrev ~ logem4 + euronew1900 + Ruler + YInd
           + lat_abst + landlock + malfal94
           , data=reg.data)

sjt.lm(m1,m3,m4, p.numeric=F,separate.ci.col=F)
stargazer(m1,m3,m4, type=html)

#summary(glm(TFRrev ~ logem4 + euronew1900 + Ruler + NatInd
            #, data=reg.data)) #not enough var

summary(glm(TFRrev ~ logem4 + euronew1900 + Ruler + YInd + NatInd
            , data=reg.data))

summary(glm(TFRrev ~ logem4 + euronew1900 + Ruler
            , data=reg.data))

#and wtf is happening here?
summary(glm(TFRrev ~ logem4 + Ruler + euronew1900*NatInd
                 , data=reg.data))

summary(glm(TFRrev ~ logem4 +  euronew1900*Ruler
            , data=reg.data))



########################
##YEAR OF INDEPENDENCE##

#Descriptive Plot
globYear.Princeton <- ggplot(onset, aes(x = YInd, y = TFR10)) + 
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

globYear.Casterline <-  ggplot(onset, aes(x = YInd, y = TFRpeak10)) + 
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

globYear.Bongaarts <- ggplot(onset, aes(x = YInd, y = TFR5)) + 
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

globYear.Bryant<- ggplot(onset, aes(x = YInd, y = TFRrev)) + 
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
ols.YInd.TFR10 <- lm(TFR10~YInd,data=onset)
ols.YInd.TFRpeak10 <- lm(TFRpeak10~YInd,data=onset)
ols.YInd.TFR5 <- lm(TFR5~YInd,data=onset)
ols.YInd.TFRrev <- lm(TFRrev~YInd,data=onset)

sjt.lm(ols.YInd.TFR10, ols.YInd.TFRpeak10, ols.YInd.TFR5, ols.YInd.TFRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_YInd")


##########################
##NATURE OF INDEPENDENCE##

#descriptive plots
globNat.Princeton <- ggplot(onset, aes(x = NatInd, y = TFR10, group=Location, colour=NatInd)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Princeton 10% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Nature of Independence") +
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

globNat.Casterline <- ggplot(onset, aes(x = NatInd, y = TFRpeak10, group=Location, colour=NatInd)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Casterline's Peak Fertility (10%)") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Nature of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

globNat.Bongaarts <- ggplot(onset, aes(x = NatInd, y = TFR5, group=Location, colour=NatInd)) + 
  geom_point(position = position_dodge(width=.3)) +
  ggtitle("Bongaarts' 5% Threshold") +
  ylab("Year of Onset of Fertility Decline") +
  xlab("Nature of Independence")+
  theme(plot.title = element_text(face="bold", size=10), 
        axis.title.x=element_text(face="bold", size=10), 
        axis.title.y=element_text(face="bold",size=10),
        axis.text=element_text(size=8),
        legend.text=element_text(size=8))

globNat.Bryant<- ggplot(onset, aes(x = NatInd, y = TFRrev, group=Location, colour=NatInd)) + 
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
ols.NatInd.TFR10 <- lm(TFR10~NatInd,data=onset)
ols.NatInd.TFRpeak10 <- lm(TFRpeak10~NatInd,data=onset)
ols.NatInd.TFR5 <- lm(TFR5~NatInd,data=onset)
ols.NatInd.TFRrev <- lm(TFRrev~NatInd,data=onset)

sjt.lm(ols.NatInd.TFR10, ols.NatInd.TFRpeak10, ols.NatInd.TFR5, ols.NatInd.TFRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_NatInd")

###OVERALL OLS REGRESSION###
sjt.lm(ols.Rul.TFRrev, ols.YInd.TFRrev, ols.NatInd.TFRrev,
       p.numeric=F,separate.ci.col=F,
       file="onset_all")

#boxplot of col.ruler using TFRrev
ggplot(onset, aes(x=Ruler,y=TFRrev,fill=Ruler)) +
  geom_boxplot() + 
  stat_summary(fun.y=mean, color="black", geom="point", shape=95, size=4) +
  geom_text(data=aggregate(TFRrev~Ruler,onset, mean), aes(label=trunc(TFRrev),y=TFRrev-.3),size=3) +
  scale_y_continuous(name="Year of Onset of TFR Decline") +
  ggtitle("Boxplot Depicting Ex-Colonies' Year of Onset of TFR Decline Grouped by Colonial Ruler") 
  


#IMR
ggplot(onset, aes(x = Ruler, y = IMR10, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3))

summary(lm(IMR10~Ruler,data=onset))

ggplot(onset, aes(x = Ruler, y = IMRpeak10, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3))

summary(lm(IMRpeak10~Ruler,data=onset))

ggplot(onset, aes(x = Ruler, y = IMR5, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3))

summary(lm(IMR5~Ruler,data=onset))


ggplot(onset, aes(x = Ruler, y = IMRrev, group=Location, colour=Ruler)) + 
  geom_point(position = position_dodge(width=.3))

summary(lm(IMRrev~Ruler,data=onset))
