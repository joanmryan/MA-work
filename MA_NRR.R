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


rm(list=ls())
setwd("C:/Users/joanm/OneDrive/Documents/Penn MA")

WPP <- tbl_df(read.csv("C:/Users/joanm/OneDrive/Documents/Penn MA/data/WPP2017Pres_AfricanCountries.csv", stringsAsFactors=FALSE))
#WB.original <- tbl_df(read.csv("WBHealthNutritionPop_Africa.csv", stringsAsFactors=FALSE, na.strings=".."))
DV <- tbl_df(read.csv("data/DV_ColonialMeasures.csv", stringsAsFactors = FALSE, na.strings="."))

##cleaning WB dataframe
#names(WB.original)[-c(1:4)] <- seq(1960,2016)
#names(WB.original)[1:4] <- c("Location", "LocID", "Series", "SerID")

#WB <- WB.original %>% 
#  gather(year, value, as.character(1960:2016)) %>%
#  select(-Series) %>%
#  spread("SerID", value)

#  write.csv(WB, "WBAfrica.csv")
WB <- tbl_df(read.csv("data/WBAfrica.csv", stringsAsFactors=FALSE, na.strings="NA"))

#making separate df for colonies, adding three IVs: ruler, year indep, violent/not indep
WPP.Col <- WPP[!(WPP$Location %in% c("France", "Portugal", "United Kingdom", "Belgium", "Spain", "Italy", "Germany")),]
WPP.Col <- cbind(WPP.Col, "Ruler"=NA, "YInd"=NA, "NatInd"=NA, "Col"=NA)

#for ( i in unique(DV$Ruler) ) {
#  WPP.Col$Ruler[WPP.Col$Location %in% DV$Loc[DV$Ruler==i]] <- i
#}

WPP.Col$Ruler <- DV$Ruler[match(WPP.Col$Location, DV$Loc)]
WPP.Col$YInd <- DV$YInd[match(WPP.Col$Location, DV$Loc)]
WPP.Col$NatInd <- DV$NatInd[match(WPP.Col$Location, DV$Loc)]
WPP.Col$Col <- DV$Col[match(WPP.Col$Location, DV$Loc)]

#Combine WB anad WPP into one dataframe...
#combining based on WPP mid-period year
data <- merge(WPP.Col, WB, by=c("Location", "LocID", "Year"))

##REGRESSION TIME###
#condense all variables into 50 rows for each country
#create start NRR, NRR% change, last NRR (3 columns for NRR)
#similar vars: 
# pri education completion rate: SE.PRM.CMPT.FE.ZS ; SE.PRM.CMPT.MA.ZS ; SE.PRM.CMPT.ZS
# SRB: SRB
#GNI: NY.GNP.PCAP.CD
#let's make the names more accessible


data <- rename(data, pri.f="SE.PRM.CMPT.FE.ZS",
               pri.m="SE.PRM.CMPT.MA.ZS",
               pri.t="SE.PRM.CMPT.ZS",
               GNI="NY.GNP.PCAP.CD")
write.csv(data, "data.csv")

####COUNTRY LEVEL DATA DOESNT MAKE SENSE. CAN USE COUNTRY YEARS
#### (start should be year of independence)
#nrr.start <- data$NRR[data$Year==1963]
#nrr.end <- data$NRR[data$Year==2013]
#nrr.pct <- (data$NRR[data$Year==2013]-data$NRR[data$Year==1963])/data$NRR[data$Year==1963]

#srb.start <- data$SRB[data$Year==1963]
#srb.end <- data$SRB[data$Year==2013]
#srb.pct <- (data$SRB[data$Year==2013]-data$SRB[data$Year==1963])/data$SRB[data$Year==1963]

#pri.start <- data$SE.PRM.CMPT.ZS[data$Year==1963]
#pri.end <- data$SE.PRM.CMPT.ZS[data$Year==2013]
#pri.pct <- (data$SE.PRM.CMPT.ZS[data$Year==2013]-
              #data$SE.PRM.CMPT.ZS[data$Year==1963])/data$SE.PRM.CMPT.ZS[data$Year==1963]

#pri.m.start <- data$SE.PRM.CMPT.MA.ZS[data$Year==1963]
#pri.m.end <- data$SE.PRM.CMPT.MA.ZS[data$Year==2013]
#pri.m.pct <- (data$SE.PRM.CMPT.MA.ZS[data$Year==2013]-
                #data$SE.PRM.CMPT.MA.ZS[data$Year==1963])/data$SE.PRM.CMPT.MA.ZS[data$Year==1963]

#pri.f.start <- data$SE.PRM.CMPT.FE.ZS[data$Year==1963]
#pri.f.end <- data$SE.PRM.CMPT.FE.ZS[data$Year==2013]
#pri.f.pct <- (data$SE.PRM.CMPT.FE.ZS[data$Year==2013]-
                #data$SE.PRM.CMPT.FE.ZS[data$Year==1963])/data$SE.PRM.CMPT.FE.ZS[data$Year==1963]

#gni.start <- data$NY.GNP.PCAP.CD[data$Year==1963]
#gni.end <- data$NY.GNP.PCAP.CD[data$Year==2013]
#gni.pct <- (data$NY.GNP.PCAP.CD[data$Year==2013]-
              #data$NY.GNP.PCAP.CD[data$Year==1963])/data$NY.GNP.PCAP.CD[data$Year==1963]

#country-level dataset
#c.data <- cbind(DV, 
#                nrr.start, nrr.end, nrr.pct,
#                srb.start, srb.end, srb.pct,
#                pri.start, pri.end, pri.pct,
#                pri.m.start, pri.m.end, pri.m.pct,
#                pri.f.start, pri.f.end, pri.f.pct,
#                gni.start, gni.end, gni.pct)


#releveling both c.data and data to set independent as ref level for ruler
data$Ruler <- relevel(factor(data$Ruler), ref="Britain")


##CHUCK STUFF
##############################RULER############################################
#important?

lm1.r <- lm(NRR ~ Ruler + pri.f + GNI + Year, data=data )
lm2.r <- lm(NRR ~ Ruler + pri.f + GNI + Year+ I(Year*Year), data=data )
lm3.r <- lm(NRR ~ Ruler:Year + pri.f +  GNI + Year, data=data)

summary(lm1.r)
summary(lm2.r)
summary(lm3.r)

sjt.lm(lm1.r, lm2.r, lm3.r, show.aic=TRUE)

lm21.r <- lm(NRR ~ Ruler + Year+ I(Year*Year), data=data )
lm22.r <- lm(NRR ~ Ruler + GNI + Year+ I(Year*Year), data=data )
lm23.r <- lm(NRR ~ Ruler + pri.f + Year+ I(Year*Year), data=data )
lm24.r <- lm(NRR ~ Ruler + pri.f + GNI + Year+ I(Year*Year), data=data)

sjt.lm(lm21.r, lm22.r, lm23.r, lm24.r, p.numeric=FALSE, separate.ci.col = FALSE, 
       group.pred = FALSE, show.aic=TRUE)

###################################Year Independence###########################################################
#also unimportant

lm1.YInd <- lm(NRR ~ YInd + pri.f + SRB + GNI + Year, data=data )
lm2.YInd <- lm(NRR ~ YInd + pri.f + SRB + GNI + Year+ I(Year*Year), data=data ) ##choose model 2
lm3.YInd <- lm(NRR ~ YInd:Year + pri.f + SRB + GNI + Year, data=data)

sjt.lm( lm1.YInd, lm2.YInd, lm3.YInd, show.aic=TRUE)

summary(lm1.yInd)
summary(lm2.yInd)
summary(lm3.yInd)

lm21.YInd <- lm(NRR ~ YInd + Year+ I(Year*Year), data=data )
lm22.YInd <- lm(NRR ~ YInd + GNI + Year+ I(Year*Year), data=data )
lm23.YInd <- lm(NRR ~ YInd + pri.f + Year+ I(Year*Year), data=data )
lm24.YInd <- lm(NRR ~ YInd + pri.f + GNI + Year+ I(Year*Year), data=data)

sjt.lm(lm21.YInd, lm22.YInd, lm23.YInd, lm24.YInd, p.numeric=FALSE, separate.ci.col = FALSE, group.pred = FALSE, show.aic=TRUE)


######################################Nature of Independence###########################################################
#turns out to be unimportant

lm1.NatInd <- lm(NRR ~ NatInd + pri.f + SRB + GNI + Year, data=data )
lm2.NatInd <- lm(NRR ~ NatInd + pri.f + SRB + GNI + Year+ I(Year*Year), data=data) #choose model 2
lm3.NatInd <- lm(NRR ~ NatInd:Year + pri.f + SRB + GNI + Year, data=data)

sjt.lm(lm1.NatInd, lm2.NatInd, lm3.NatInd, show.aic=TRUE)

summary(lm1.natInd)
summary(lm2.natInd)
summary(lm3.natInd)

lm21.NatInd <- lm(NRR ~ NatInd + Year+ I(Year*Year), data=data )
lm22.NatInd <- lm(NRR ~ NatInd + GNI + Year+ I(Year*Year), data=data )
lm23.NatInd <- lm(NRR ~ NatInd + pri.f + Year+ I(Year*Year), data=data )
lm24.NatInd <- lm(NRR ~ NatInd + pri.f + GNI + Year+ I(Year*Year), data=data)

sjt.lm(lm21.NatInd, lm22.NatInd, lm23.NatInd, lm24.NatInd, p.numeric=FALSE, separate.ci.col = FALSE, group.pred = FALSE, show.aic=TRUE)


#######################################################################################################################
lm1.r %>% ggpredict(terms=c("Year", "Ruler")) %>% plot(facet=TRUE)
lm2.r %>% ggpredict(terms=c("Year", "Ruler")) %>% plot(facet=TRUE)
lm3.r %>% ggpredict(terms=c("Year", "Ruler")) %>% plot(facet=TRUE)

lm2.r %>% ggpredict(terms=c("GNI", "Ruler")) %>% plot(facet=TRUE)
lm2.r %>% ggpredict(terms=c("SRB", "Ruler")) %>% plot(facet=TRUE)
lm2.r %>% ggpredict(terms=c("pri.f", "Ruler")) %>% plot(facet=TRUE)

# Here are fit statistics for all models
rbind(glance(lm1.r), glance(lm2.r), glance(lm3.r))

# Here are all parameter estimates
rbind(cbind(Model=1, tidy(lm1.r, conf.int = T)),
      cbind(Model=2, tidy(lm2.r, conf.int = T)),
      cbind(Model=3, tidy(lm3.r, conf.int = T)))


##choose model 2
####################DESCRIPTIVE PLOTS######################################
###########################################################################

#creating separate df for each colonial ruler (for plotting...?)
for ( i in unique(DV$Ruler) ) {
   assign(paste0("WPP.", i), WPP.Col %>% filter(Ruler==i))
}

#NRR over years grouped by colonies
#colonies NRR plot
dev.off()

pdf("BritNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.Britain, 
                           main="NRR of British Colonies (21)",
                           index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("FrenNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.France, 
                           main="NRR of French Colonies (20)",
                           index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("BelgNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.Belgium, 
       main="NRR of Belgian Colonies (3)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("PortNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.Portugal, 
       main="NRR of Portugese Colonies (5)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("ItalNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.Italy, 
       main="NRR of Italian Colonies (2)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("SpanNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.Spain, 
       main="NRR of Spanish Colonies (1)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()


#ruler NRR plot
WPP.UK <- WPP %>% filter(Location=="United Kingdom")
pdf("UKNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.UK, main="NRR of Britain", box.ratio=0.2)
dev.off()

WPP.France <- WPP %>% filter(Location=="France")
pdf("FranceNRR.pdf")
xyplot(NRR ~ Year | Location, data = WPP.France, main="NRR of France")
dev.off()

WPP.Belgium <- WPP %>% filter(Location=="Belgium")
pdf("BelgiumNRR.pdf")
xyplot(NRR ~ MidPeriod | Location, data = WPP.Belgium, main="NRR of Belgium")
dev.off()

WPP.Portugal <- WPP %>% filter(Location=="Portugal")
pdf("PortugalNRR.pdf")
xyplot(NRR ~ MidPeriod | Location, data = WPP.Portugal, main="NRR of Portugal")
dev.off()

WPP.Italy <- WPP %>% filter(Location=="Italy")
pdf("ItalyNRR.pdf")
xyplot(NRR ~ MidPeriod | Location, data = WPP.Italy, main="NRR of Italy")
dev.off()

WPP.Spain <- WPP %>% filter(Location=="Spain")
pdf("SpainNRR.pdf")
xyplot(NRR ~ MidPeriod | Location, data = WPP.Spain, main="NRR of Spain")
dev.off()



#NRR over years by YInd plot
colour <- colorRampPalette(brewer.pal(9, "Blues"))

png("YInd_dist.png")
hist(DV$YInd, ylim=c(0,30),
     main = "Distribution of Year of Independence (N=52)", 
     xlab = "Year of Independence")
dev.off()

png("NRR_YInd.png")

c.YInd <- data$YInd[match(unique(data$Location), data$Location)]
c.YInd <- c.YInd[!is.na(c.YInd)]

v <- colour(19)
col <- v[match(c.YInd, sort(unique(data$YInd[!is.na(data$YInd)])))]


xyplot(NRR ~ Year, groups=Location, data=data[!is.na(data$YInd),], type="l",
       
       legend.lab="Year of Independence", legend.line=2.2,
       par.settings=
         list(superpose.line   = list(col=col)),                 ## color of line
       key=list(space="right",
                lines=list(col=c(colour(19))),
                text=list(as.character(sort(unique(data$YInd[!is.na(data$YInd)]))))),
       main="NRR Across Years By Year of Independence"
       )

dev.off()

#NRR over years by NatInd plot
png("NRR_NatInd.png")

c.NatInd <- data$NatInd[match(unique(data$Location), data$Location)]
c.NatInd <- c.NatInd[!is.na(c.NatInd)]

col <- ifelse(c.NatInd=="Violent","red","blue")

xyplot(NRR ~ Year, groups=Location, data=data[!is.na(data$NatInd),], type="l",
       legend.line=2.2,
       par.settings=
         list(superpose.line   = list(col=col)),                 ## color of lines
       key=list(space="right",
                lines=list(col=c("red","blue")),
                text=list(c("Violent (8)", "Non-violent (44)"))),
       main="NRR Across Years By Nature of Independence"
)

       
dev.off()
       
