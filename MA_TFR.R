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

WPP <- tbl_df(read.csv("data/WPP2017Pres_AfricanCountries.csv", stringsAsFactors=FALSE))
DV <- tbl_df(read.csv("data/DV_ColonialMeasures.csv", stringsAsFactors = FALSE, na.strings="."))
#making separate df for colonies, adding three IVs: ruler, year indep, violent/not indep
WPP.Col <- WPP[!(WPP$Location %in% c("France", "Portugal", "United Kingdom", "Belgium", "Spain", "Italy", "Germany")),]
WPP.Col <- cbind(WPP.Col, "Ruler"=NA, "YInd"=NA, "NatInd"=NA, "Col"=NA)

#for ( i in unique(DV$Ruler) ) {
#  WPP.Col$Ruler[WPP.Col$Location %in% DV$Loc[DV$Ruler==i]] <- i
#}

WPP.Col$Ruler <- DV$Ruler2[match(WPP.Col$Location, DV$Loc)]
WPP.Col$YInd <- DV$YInd[match(WPP.Col$Location, DV$Loc)]
WPP.Col$NatInd <- DV$NatInd[match(WPP.Col$Location, DV$Loc)]
WPP.Col$Col <- DV$Col[match(WPP.Col$Location, DV$Loc)]
write.csv(WPP.Col, "data.csv")


data <- read.csv("data.csv")

#releveling both c.data and data to set independent as ref level for ruler
data$Ruler <- relevel(factor(data$Ruler), ref="France")


##CHOOSE TO INTERACT WITH YEAR##
lm.r <- lm(TFR ~ Ruler*Year + Ruler + Year, data=data)

summary(lm.r)

lm1.r <- lm(TFR ~ Ruler*Year + Ruler + Year, data=data )
lm2.r <- lm(TFR ~ Ruler*Year + Ruler + Year + GNI, data=data )
lm3.r <- lm(TFR ~ Ruler*Year + Ruler + Year + pri.f, data=data )
lm4.r <- lm(TFR ~ Ruler*Year + Ruler + Year + pri.f + GNI, data=data)

sjt.lm(lm1.r, lm2.r, lm3.r, lm4.r, p.numeric=FALSE, separate.ci.col = FALSE, 
       group.pred = FALSE, show.aic=TRUE)

###################################Year Independence###########################################################
#also unimportant

lm1.YInd <- lm(TFR ~ YInd*Year + YInd + Year, data=data )
lm2.YInd <- lm(TFR ~ YInd*Year + YInd + Year +GNI, data=data )
lm3.YInd <- lm(TFR ~ YInd*Year + YInd + Year + pri.f, data=data )
lm4.YInd <- lm(TFR ~ YInd*Year + YInd + Year + pri.f + GNI, data=data)

sjt.lm(lm1.YInd, lm2.YInd, lm3.YInd, lm4.YInd, p.numeric=FALSE, separate.ci.col = FALSE, group.pred = FALSE, show.aic=TRUE)


######################################Nature of Independence###########################################################
#turns out to be unimportant

lm1.NatInd <- lm(TFR ~ NatInd*Year + NatInd + Year, data=data )
lm2.NatInd <- lm(TFR ~ NatInd*Year + NatInd + Year +GNI, data=data )
lm3.NatInd <- lm(TFR ~ NatInd*Year + NatInd + Year + pri.f, data=data )
lm4.NatInd <- lm(TFR ~ NatInd*Year + NatInd + Year + pri.f + GNI, data=data)

sjt.lm(lm1.NatInd, lm2.NatInd, lm3.NatInd, lm4.NatInd, p.numeric=FALSE, separate.ci.col = FALSE, group.pred = FALSE, show.aic=TRUE)

####################DESCRIPTIVE PLOTS######################################
###########################################################################

#creating separate df for each colonial ruler (for plotting...?)
for ( i in unique(DV$Ruler) ) {
  assign(paste0("WPP.", i), WPP.Col %>% filter(Ruler==i))
}

#TFR over years grouped by colonies
#colonies TFR plot
dev.off()

pdf("BritTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Britain, 
       main="TFR of British Colonies (21)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("FrenTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.France, 
       main="TFR of French Colonies (20)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("BelgTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Belgium, 
       main="TFR of Belgian Colonies (3)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("PortTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Portugal, 
       main="TFR of Portugese Colonies (5)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("ItalTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Italy, 
       main="TFR of Italian Colonies (2)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()

pdf("SpanTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Spain, 
       main="TFR of Spanish Colonies (1)",
       index.cond = function(x, y) coef(lm(y ~ x))[2])
dev.off()


#ruler TFR plot
WPP.UK <- WPP %>% filter(Location=="United Kingdom")
pdf("UKTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.UK, main="TFR of Britain", box.ratio=0.2)
dev.off()

WPP.France <- WPP %>% filter(Location=="France")
pdf("FranceTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.France, main="TFR of France")
dev.off()

WPP.Belgium <- WPP %>% filter(Location=="Belgium")
pdf("BelgiumTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Belgium, main="TFR of Belgium")
dev.off()

WPP.Portugal <- WPP %>% filter(Location=="Portugal")
pdf("PortugalTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Portugal, main="TFR of Portugal")
dev.off()

WPP.Italy <- WPP %>% filter(Location=="Italy")
pdf("ItalyTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Italy, main="TFR of Italy")
dev.off()

WPP.Spain <- WPP %>% filter(Location=="Spain")
pdf("SpainTFR.pdf")
xyplot(TFR ~ Year | Location, data = WPP.Spain, main="TFR of Spain")
dev.off()



#TFR over years by YInd plot
colour <- colorRampPalette(brewer.pal(9, "Blues"))

pdf("YInd_dist.pdf")
hist(DV$YInd, ylim=c(0,30),
     main = "Distribution of Year of Independence (N=52)", 
     xlab = "Year of Independence")
dev.off()

pdf("TFR_YInd.pdf")

c.YInd <- data$YInd[match(unique(data$Location), data$Location)]
c.YInd <- c.YInd[!is.na(c.YInd)]

v <- colour(19)
col <- v[match(c.YInd, sort(unique(data$YInd[!is.na(data$YInd)])))]


xyplot(TFR ~ Year, groups=Location, data=data[!is.na(data$YInd),], type="l",
       
       legend.lab="Year of Independence", legend.line=2.2,
       par.settings=
         list(superpose.line   = list(col=col)),                 ## color of line
       key=list(space="right",
                lines=list(col=c(colour(19))),
                text=list(as.character(sort(unique(data$YInd[!is.na(data$YInd)]))))),
       main="TFR Across Years By Year of Independence"
)

dev.off()

#TFR over years by NatInd plot
pdf("TFR_NatInd.pdf")

c.NatInd <- data$NatInd[match(unique(data$Location), data$Location)]
c.NatInd <- c.NatInd[!is.na(c.NatInd)]

col <- ifelse(c.NatInd=="Violent","red","blue")

xyplot(TFR ~ Year, groups=Location, data=data[!is.na(data$NatInd),], type="l",
       legend.line=2.2,
       par.settings=
         list(superpose.line   = list(col=col)),                 ## color of lines
       key=list(space="right",
                lines=list(col=c("red","blue")),
                text=list(c("Violent (8)", "Non-violent (44)"))),
       main="TFR Across Years By Nature of Independence"
)


dev.off()

