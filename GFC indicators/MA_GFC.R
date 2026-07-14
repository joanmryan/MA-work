rm(list=ls())
setwd("C:/Users/joanm/OneDrive/Documents/Penn MA/GFC indicators")

library(tidyverse)
library(readstata13)
library(sjPlot)

load("fsy_country_level_dataset.RData")
gfc <- read.dta13("gfc_age_stz_indicators_hdi.dta")
col <- read.csv("C:/Users/joanm/OneDrive/Documents/Penn MA/data/DV_ColonialMeasures.csv")

#gfc <- gfc %>% filter(region=="MENA" | region=="SSA")
levels(gfc$contr)[levels(gfc$contr)=="Cªte d'Ivoire"] <- "Cote d'Ivoire"

gfc <- gfc %>% filter(contr %in% col$Loc)

gfc.earliest <- gfc %>% group_by(contr) %>% summarise(earliest=min(syear))
gfc.latest <- gfc %>% group_by(contr) %>% summarise(latest=max(syear))
unique(gfc.earliest$earliest)
unique(gfc.latest$latest)

gfc.earliest <- gfc %>% filter(syear==1986)

##FSY COUNTRY LEVEL
dw$prod_fhh
dw <- dw %>% filter(iso3n %in% gfc$iso3n)
dw$contr <- gfc$contr[match(dw$iso3n, gfc$iso3n)]

dw.earliest <- dw %>% group_by(contr) %>% mutate(earliest=min(syea5))
dw.earliest <- dw.earliest %>% filter(syea5==earliest,resid=="overall")

dw.earliest$ruler <- col$Ruler2[match(dw.earliest$contr,col$Loc)]

kruskal.test(dw.earliest$prod_pco, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_pdi, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_prm, dw.earliest$ruler)

kruskal.test(dw.earliest$prod_ewf, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_lma, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_rsp, dw.earliest$ruler)

kruskal.test(dw.earliest$prod_fcx, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_fnu, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_fsm, dw.earliest$ruler)

kruskal.test(dw.earliest$prod_nrr, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_pch, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_con, dw.earliest$ruler)

kruskal.test(dw.earliest$prod_sab, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_sam, dw.earliest$ruler)
kruskal.test(dw.earliest$prod_mbi, dw.earliest$ruler)



##ACEMOGLU CONTROL VARS##
#geog <- read.dta13("C:/Users/joanm/OneDrive/Documents/Penn MA/data/maketable7.dta")
#write.csv(geog, file="controls.csv")
#geog2 <- read.dta("C:/Users/joanm/OneDrive/Documents/Penn MA/data/maketable6.dta")
#write.csv(geog2, file="controls2.csv")
#geog3 <-  read.dta("C:/Users/joanm/OneDrive/Documents/Penn MA/data/maketable3.dta")
#write.csv(geog3, file="controls3.csv")
#geog4 <-  read.dta("C:/Users/joanm/OneDrive/Documents/Penn MA/data/maketable1.dta")
#write.csv(geog4, file="controls4.csv")

controls <- read.csv("C:/Users/joanm/OneDrive/Documents/Penn MA/data/controls.csv")
£controls.dw <- controls %>% filter(controls$contr %in% dw.earliest$contr)
dw.earliest$logem4 <- controls$logem4[match(dw.earliest$contr, controls$contr)]

#settler culture
kruskal.test(dw.earliest$prod_pco, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_pdi, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_prm, dw.earliest$logem4)

kruskal.test(dw.earliest$prod_ewf, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_lma, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_rsp, dw.earliest$logem4)

kruskal.test(dw.earliest$prod_fcx, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_fnu, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_fsm, dw.earliest$logem4)

kruskal.test(dw.earliest$prod_nrr, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_pch, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_con, dw.earliest$logem4)

kruskal.test(dw.earliest$prod_sab, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_sam, dw.earliest$logem4)
kruskal.test(dw.earliest$prod_mbi, dw.earliest$logem4)





