### This code is for summary statistics on plot structure
### Created 7/10/2024 by Kirstine Grab
### Last modified on 5/2/2025 by Kirstine Grab

### reading in data and loading packages
setwd("C:/Users/grabk/Downloads/Salamander Population Model Working Group/Stuff for Cloud Cluster")

#packages
library(lubridate)
library(dplyr)
library(stringr)
library(tidyr)
library(lme4)
library(ggplot2)
#installggplot2#install.packages("lmerTest")
library(lmerTest)
#citation('lmerTest')
#citation("lme4")
#install.packages("ordinal")
library(ordinal)
#citation("ordinal")
library(gridExtra)


#data from the depletion sampling design
dat.d <- read.csv("2021_to_2023_Environmental_Data_Primary QAQC_9APR24.csv")
dat.d$Date <- mdy(dat.d$Sample_Date)
table(dat.d$GrndMoist)

#renaming watersheds 
unique(dat.d$WS_Site)
dat.d$WS_Site[dat.d$WS_Site=="31"] <- "WS31"
dat.d$WS_Site[dat.d$WS_Site=="32"] <- "WS32"
dat.d$WS_Site[dat.d$WS_Site=="WS 31"] <- "WS31"
dat.d$WS_Site[dat.d$WS_Site=="WS 32"] <- "WS32"

#pulling out WS31/WS32 data only

dat.d <- subset(dat.d, WS_Site == "WS31" | WS_Site == "WS32")

dat.d$Litter <- type.convert(read.table(text=dat.d$Litter., sep='%', fill=T, h=F, dec = '/'), as.is = TRUE)
dat.d$Litter. <- as.numeric(dat.d$Litter$V1)

dat.d$Management <- ifelse(dat.d$WS_Site == "WS31","Midstory removal + fire","Reference")

# for the depletion sampling design
dat.d <- subset(dat.d, WS_Site == "WS31" | WS_Site == "WS32")
dat.d$SiteID <- paste(dat.d$WS_Site,dat.d$Plot,sep="")

#checking for NAs

table(is.na(dat.d$GroundVis)) # no NAs
table(is.na(dat.d$GrndMoist)) # 1 NA
table(is.na(dat.d$LitterCode)) # 1 NA
table(is.na(dat.d$Litter.)) # 1 NA
table(is.na(dat.d$VegCode)) # 0 NAs
table(is.na(dat.d$calcVPDkpa_corrected_for_sky_codes)) # 0 NAs
table(is.na(dat.d$measAirTempC)) # 0 NAs

#lm for VPD
lm.vpd <- lmer(calcVPDkpa_corrected_for_sky_codes~WS_Site + (1|SiteID), data = dat.d)
lm.vpd
anova(lm.vpd)
coef(summary(lm.vpd))

#WS31
mean(dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS31")])
min(dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS31")])
max(dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS31")])

#WS32
mean(dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS32")])
min(dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS32")])
max(dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS32")])

#lm for temp
lm.temp <- lmer(measAirTempC ~ WS_Site + (1|SiteID), data = dat.d)
lm.temp
anova(lm.temp)
coef(summary(lm.temp))

#WS31
mean(dat.d$measAirTempC[which(dat.d$WS_Site == "WS31")])
min(dat.d$measAirTempC[which(dat.d$WS_Site == "WS31")])
max(dat.d$measAirTempC[which(dat.d$WS_Site == "WS31")])

#WS32
mean(dat.d$measAirTempC[which(dat.d$WS_Site == "WS32")])
min(dat.d$measAirTempC[which(dat.d$WS_Site == "WS32")])
max(dat.d$measAirTempC[which(dat.d$WS_Site == "WS32")])

#lm for leaf litter percent
lm.lit <- lmer(Litter. ~ WS_Site + (1|SiteID), data = dat.d)
lm.lit
anova(lm.lit)
coef(summary(lm.lit))

#WS31
mean(dat.d$Litter.[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
min(dat.d$Litter.[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
max(dat.d$Litter.[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)

#WS32
mean(dat.d$Litter.[which(dat.d$WS_Site == "WS32")])
min(dat.d$Litter.[which(dat.d$WS_Site == "WS32")])
max(dat.d$Litter.[which(dat.d$WS_Site == "WS32")])


(mean(dat.d$Litter.[which(dat.d$WS_Site == "WS32")]-mean(dat.d$Litter.[which(dat.d$WS_Site == "WS31")], na.rm = TRUE))/mean(dat.d$Litter.[which(dat.d$WS_Site == "WS32")]))


#clm for leaf litter code
#WS31
mean(dat.d$LitterCode[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
min(dat.d$LitterCode[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
max(dat.d$LitterCode[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)

#WS32
mean(dat.d$LitterCode[which(dat.d$WS_Site == "WS32")])
min(dat.d$LitterCode[which(dat.d$WS_Site == "WS32")])
max(dat.d$LitterCode[which(dat.d$WS_Site == "WS32")])


dat.d$LitterCode <- factor(dat.d$LitterCode,
                           levels = c("0","1","2","3","4"))

clm.lit <- clmm(LitterCode~WS_Site+ (1|SiteID), data = dat.d )
summary(clm.lit)
logLik(clm.lit)
vcov(clm.lit)


#clm for ground moisture
#WS31
mean(dat.d$GrndMoist[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
min(dat.d$GrndMoist[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
max(dat.d$GrndMoist[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)

#WS32
mean(dat.d$GrndMoist[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)
min(dat.d$GrndMoist[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)
max(dat.d$GrndMoist[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)

dat.d$GrndMoist <- factor(dat.d$GrndMoist,
                          levels = c("0","1","2","3","4","5"))
clm.gm <- clm(GrndMoist~ WS_Site, data = dat.d)
#slice(clm.gm)
#clm.gm
summary(clm.gm)
aov(clm.gm)


#clm for ground visibility
#WS31
mean(dat.d$GroundVis[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
min(dat.d$GroundVis[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
max(dat.d$GroundVis[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)

#WS32
mean(dat.d$GroundVis[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)
min(dat.d$GroundVis[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)
max(dat.d$GroundVis[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)

dat.d$GroundVis <- factor(dat.d$GroundVis,
                            levels = c("0","1","2","3","4","5"))

clm.vis <- clmm(GroundVis~WS_Site + (1|SiteID), data = dat.d )
summary(clm.vis)

#clm for veg

#WS31
mean(dat.d$VegCode[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
min(dat.d$VegCode[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)
max(dat.d$VegCode[which(dat.d$WS_Site == "WS31")], na.rm = TRUE)

#WS32
mean(dat.d$VegCode[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)
min(dat.d$VegCode[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)
max(dat.d$VegCode[which(dat.d$WS_Site == "WS32")], na.rm = TRUE)

dat.d$VegCode <- factor(dat.d$VegCode,
                          levels = c("0","1","2","3","4","5"))


clm.veg <- clmm(VegCode~WS_Site+ (1|SiteID), data = dat.d )
summary(clm.veg)

dat.d$Watershed <- factor(dat.d$Management,
                          levels = c("Midstory removal + fire","Reference"))



#### ---- Creating Figures ----
## Temp

Temp31<-dat.d$measAirTempC[which(dat.d$WS_Site == "WS31")]

mean(Temp31)
min(Temp31)
max(Temp31)
se.Temp31 <- sd(Temp31,na.rm = TRUE)/sqrt(length(Temp31))
ci.Temp31 <- se.Temp31*1.96
Temp31.upper <- mean(Temp31) + ci.Temp31
Temp31.lower<- mean(Temp31) - ci.Temp31


Temp32 <- dat.d$measAirTempC[which(dat.d$WS_Site == "WS32")]

mean(Temp32)
min(Temp32)
max(Temp32)
se.Temp32 <- sd(Temp31,na.rm = TRUE)/sqrt(length(Temp31))
ci.Temp32 <- se.Temp32*1.96
Temp32.upper <- mean(Temp32) + ci.Temp32
Temp32.lower<- mean(Temp32) - ci.Temp32

temp <- matrix(NA,2,3)
temp <- as.data.frame(temp)
temp[1,] <- c(mean(Temp31),Temp31.lower,Temp31.upper)
temp[2,] <- c(mean(Temp32),Temp32.lower,Temp32.upper)
colnames(temp) <- c("Mean","Lower","Upper")
temp$Management <- c("Midstory removal + fire","Reference")
temp$Treated <- c(1,0)

#wrapping text for legends
temp <- temp %>%
  mutate(Management = str_wrap(Management, width = 15))


tplot <- ggplot(data = temp,aes(x = Management, y = Mean,colour = Management))+
  geom_point(size = 3)+
  geom_errorbar(aes(x = Management, ymin = Lower, ymax=Upper, width = 0.1), size = 1)+
  ylim(0,20)+
  labs(x = "Management",y = "Temperature (C)", title = "A)")+
  #facet_grid(.~Design)+
  theme_classic(base_size = 15)
tplot

## VPD


VPD31d <-dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS31")]

mean(VPD31d)
min(VPD31d)
max(VPD31d)
se.VPD31d <- sd(VPD31d,na.rm = TRUE)/sqrt(length(VPD31d))
ci.VPD31d <- se.VPD31d*1.96
VPD31d.upper <- mean(VPD31d) + ci.VPD31d
VPD31d.lower<- mean(VPD31d) - ci.VPD31d


VPD32d <- dat.d$calcVPDkpa_corrected_for_sky_codes[which(dat.d$WS_Site == "WS32")]
mean(VPD32d)
min(VPD32d)
max(VPD32d)
se.VPD32d <- sd(VPD32d,na.rm = TRUE)/sqrt(length(VPD32d))
ci.VPD32d <- se.VPD32d*1.96
VPD32d.upper <- mean(VPD32d) + ci.VPD32d
VPD32d.lower<- mean(VPD32d) - ci.VPD32d


VPD.d <- matrix(NA,2,3)
VPD.d <- as.data.frame(VPD.d)
VPD.d[1,] <- c(mean(VPD31d),VPD31d.lower,VPD31d.upper)
VPD.d[2,] <- c(mean(VPD32d),VPD32d.lower,VPD32d.upper)
colnames(VPD.d) <- c("Mean","Lower","Upper")
VPD.d$Management <- c("Midstory removal + fire","Reference")
VPD.d$Treated <- c(1,0)

#wrapping text for legends
VPD.d <- VPD.d %>%
  mutate(Management = str_wrap(Management, width = 15))



vpdplot <- ggplot(data = VPD.d,aes(x = Management, y = Mean,colour = Management))+
  geom_point(size = 3)+
  geom_errorbar(aes(x = Management, ymin = Lower, ymax=Upper, width = 0.1), size = 1)+
  ylim(0,0.5)+
  labs(x = "Management",y = "Vapor pressure deficit (kPa)", title = "C)")+
  #facet_grid(.~Design)+
  theme_classic(base_size = 15)

vpdplot


LP32 <- dat.d$Litter.[which(dat.d$WS_Site == "WS32")]
LP31 <- dat.d$Litter.[which(dat.d$WS_Site == "WS31")]

t.test(LP31,LP32)

mean.LP32 <- mean(LP32, na.rm = TRUE)
min(LP32)
max(LP32)
se.LP32 <- sd(LP32,na.rm = TRUE)/sqrt(length(LP32))
ci.LP32 <- se.LP32*1.96
LP32.U <- mean.LP32 + ci.LP32
LP32.L <- mean.LP32 - ci.LP32
LP.32 <- c(mean.LP32,LP32.L,LP32.U)


mean.LP31 <- mean(LP31,na.rm = TRUE)
min(LP31,na.rm = TRUE)
max(LP31,na.rm = TRUE)
se.LP31 <- sd(LP31,na.rm = TRUE)/sqrt(length(LP31))
ci.LP31 <- se.LP31*1.96
LP31.U <- mean.LP31 + ci.LP31
LP31.L <- mean.LP31 - ci.LP31
LP.31 <- c(mean.LP31,LP31.L,LP31.U)

Lit.P <- matrix(NA,2,3)
Lit.P <- as.data.frame(Lit.P)
Lit.P[1,] <- LP.31
Lit.P[2,] <- LP.32
colnames(Lit.P) <- c("Mean","Lower","Upper")
Lit.P$Management <- c("Midstory removal + fire","Reference")
Lit.P$Treated <- c(1,0)
#Lit.P$Metric <- c("Percent")

#wrapping text for legends
Lit.P <- Lit.P %>%
  mutate(Management = str_wrap(Management, width = 15))

lplot <- ggplot(data = Lit.P, aes(x = Management,y = Mean,colour = Management))+
  geom_point(size = 3)+
  geom_errorbar(aes(x = Management, ymin = Lower, ymax=Upper, width = 0.1), size = 1)+
  labs(x = "Management",y="Percent leaf litter cover", title = "B)")+
  ylim(0,100)+
  theme_classic(base_size = 15)

lplot

grid.arrange(tplot, lplot, vpdplot, nrow = 1)

### Categorical
#wrapping text for legends
dat.d <- dat.d %>%
  mutate(Management = str_wrap(Management, width = 15))

gvplot <- ggplot(data = dat.d, aes(x = GroundVis, colour = Management, fill = Management)) +
  geom_bar(position = "dodge") +
  #  geom_vline(xintercept = median(sal.caps$Visit))+
  scale_x_discrete(limits = c(0:5))+
  labs(y = "Frequency", x = "Ground visibility",title = "E)")+
  theme_classic(base_size = 15)
gvplot

gmplot <- ggplot(data = subset(dat.d,!is.na(GrndMoist)), aes(x = GrndMoist, colour = Management, fill = Management)) +
  geom_bar(position = "dodge") +
  labs(y = "Frequency", x = "Ground moisture", title = "G)")+
  theme_classic(base_size = 15)

gmplot

# leaf litter
leaf.lit31 <- table(dat.d$LitterCode[which(dat.d$WS_Site=="WS31")])
leaf.lit31 <- as.data.frame(leaf.lit31)
leaf.lit31$Management <- "Midstory removal + fire"

leaf.lit32 <- table(dat.d$LitterCode[which(dat.d$WS_Site=="WS32")])
leaf.lit32 <- as.data.frame(leaf.lit32)
leaf.lit32$Management <- "Reference"

leaf.lit <- rbind(leaf.lit32,leaf.lit31)
leaf.lit$Var1 <- factor(leaf.lit$Var1, 
                        levels = c("0","1","2","3","4"))
leaf.lit$Watershed <- factor(leaf.lit$Management,
                              levels = c("Midstory removal + fire","Reference"))

#wrapping text for legends
leaf.lit <- leaf.lit %>%
  mutate(Management = str_wrap(Management, width = 15))

llplot <- ggplot(data = leaf.lit, aes(x = Var1, y = Freq, colour = Management, fill = Management)) +
  geom_col(position = "dodge") +
  labs(y = "Frequency", x = "Leaf litter code", title = "D)")+
  theme_classic(base_size = 15)

llplot

#veg code
vegcode31 <- table(dat.d$VegCode[which(dat.d$WS_Site=="WS31")])
vegcode31 <- as.data.frame(vegcode31)
vegcode31$Var1 <- factor(vegcode31$Var1, 
                       levels = c("0","1","2","3","4","5"))
vegcode31[6,] <- c(5,0,"NA")
vegcode31$Management <- "Midstory removal + fire"

vegcode32 <- table(dat.d$VegCode[which(dat.d$WS_Site=="WS32")])
vegcode32 <- as.data.frame(vegcode32)
vegcode32$Management <- "Reference"

vegcode <- rbind(vegcode32,vegcode31)
vegcode$Var1 <- factor(vegcode$Var1, 
                        levels = c("0","1","2","3","4","5"))
vegcode$Freq <- as.numeric(vegcode$Freq)
vegcode$Watershed <- factor(vegcode$Management,
                             levels = c("Midstory removal + fire","Reference"))

#wrapping text for legends
vegcode <- vegcode %>%
  mutate(Management = str_wrap(Management, width = 15))


vcplot <- ggplot(data = vegcode, aes(x = Var1,y=Freq, colour = Management, fill = Management)) +
  geom_col(position = "dodge") +
  #  geom_vline(xintercept = median(sal.caps$Visit))+
  labs(y = "Frequency", x = "Vegetation code", title = "F)")+
  theme_classic(base_size = 15)

vcplot

grid.arrange(llplot, gvplot, nrow = 1)
grid.arrange(vcplot, gmplot, nrow = 1)

