# This code is for creating graphics from the output of the model for the manuscript
# Last modified 7/7/2026 by Kirstine Grab
jags.fit.g <- readRDS("C:/Users/grabk/Downloads/OUT_3_part_Integrated_Model_JAGS3_Hemlock_4classes_2_gPOIS (1).rds")


library(dplyr)
library(MCMCvis)
library(tidyr)
library(readr)
library(gridExtra)
library(ggplot2)
library(ggstats)
library(ggdist)
library(ggforce)
library(jagsUI)
library(lubridate)

results.g <- MCMCsummary(jags.fit.g)
write.csv(results.g, "Summary_part_Integrated_Model_JAGS3_gPOIS_FINAL.csv")

### ---- Observed and Predicted Counts Per Pass ----

Obs.count.age <- na.omit(ws.d.Pleth.count.age)
Obs.count.age$Year <- as.factor(year(Obs.count.age$Date))
Obs.count.age$SiteID <- paste(Obs.count.age$Site, Obs.count.age$Plot, sep = "")
#Obs.count.age$Prop

ggplot(data = Obs.count.age, aes(Pass, y= after_stat(prop))) + 
  geom_bar()+
  facet_grid(~Obs.count.age$AgeClass)+
  ylab("Proportion")+
  theme_classic()

ggplot(data = Obs.count.age, aes(x = Pass,  y= after_stat(prop))) + 
  geom_bar()+ 
  facet_grid(Obs.count.age$Year~Obs.count.age$AgeClass)+
  ylab("Proportion")+
  theme_classic()

ggplot(data = Obs.count.age, aes(x = Pass, y= after_stat(prop))) + 
  geom_bar(aes(fill = AgeClass), position = "dodge")+
  facet_wrap(~Obs.count.age$SiteID, nrow = 3)+
  ylab("Proportion")+
  theme_classic()

Visits.d.ws$SiteID <- paste(Visits.d.ws$Site, Visits.d.ws$Plot, sep = "")
Visits.d.ws$Date <- Visits.d.ws$VisitDate

obs.count.age <- merge(Obs.count.age,Visits.d.ws, by = c("SiteID","Date"))

### graphs with predicted counts:
pred <- jags.fit.g$sims.list$y.pred.d.ws
pred <- pred[mean(1:36000),,,,]
pred[,,,]# <- "pass"

dimnames(pred) <- list (SiteID = c('WS31A','WS31B','WS31C','WS31D','WS31E','WS31F',
                                        'WS31G','WS31H','WS31I','WS31K' ,'WS31L','WS31M'
                                        ,'WS31N','WS31O','WS31P',
                                        'WS32A','WS32B','WS32C','WS32D','WS32E','WS32F',
                                        'WS32G','WS32H','WS32I','WS32J','WS32K','WS32L',
                                        'WS32M','WS32N','WS32O','WS32P','WS32Q','WS32R'),
                        Pass = c(1,2,3,4),
                        Visit = c(1:13), 
                        AgeClass = c('H','J','SA','A'))

pred1 <- as.data.frame.table(pred)
str(pred1)
table(is.na(pred1))

pred.count.age <- na.omit(pred1)
pred.count.age$Visit <- as.integer(pred.count.age$Visit)
pred.count.age$predcount <- as.integer(pred.count.age$Freq)
pred.count.age$Pass <- as.integer(pred.count.age$Pass)
#converting visits to years
#pred.count.age$Year <- NA

Visits.d.ws$SiteID <- paste(Visits.d.ws$Site, Visits.d.ws$Plot, sep = "")
#Visits.d.ws$Date <- Visits.d.ws$VisitDate
#obs.count.age <- merge(Obs.count.age,Visits.d.ws, by = c("SiteID","Date"))

pred.count.age <- merge(Visits.d.ws,pred.count.age, by = c("SiteID","Visit"))
pred.count.age$Year <- year(pred.count.age$Date)
pred.count.age <- subset(pred.count.age, Freq != 0) #removing zero counts
#pred.count.age <- as.data.frame(pred.count.age)

#dev.off()
ggplot(data = pred.count.age, aes(x=Pass, y= after_stat(prop))) + 
  geom_bar()+
  facet_grid(~pred.count.age$AgeClass)+
  ylab("Proportion")+
  theme_classic()

ggplot(data = pred.count.age, aes(x = Pass,  y= after_stat(prop))) + 
  geom_bar()+ 
  facet_grid(pred.count.age$Year~pred.count.age$AgeClass)+
  ylab("Proportion")+
  theme_classic()

ggplot(data = pred.count.age, aes(x = Pass, y= after_stat(prop))) + 
  geom_bar(aes(fill = AgeClass), position = "dodge")+
  facet_wrap(~pred.count.age$SiteID, nrow = 3)+
  ylab("Proportion")+
  theme_classic()



### ---- Summary stats ----
#y.r[i,v,a] + y.d.ws[i,p,v,a]
sum(y.r)  + sum(y.d.ws, na.rm = TRUE)
sum(y.r[1:nPlots.r,1:nVisits.r,1])  + sum(y.d.ws[1:nPlots.d.ws,1:4,,1], na.rm = TRUE)
sum(y.r[1:nPlots.r,1:nVisits.r,2])  + sum(y.d.ws[1:nPlots.d.ws,1:4,,2], na.rm = TRUE)
sum(y.r[1:nPlots.r,1:nVisits.r,3])  + sum(y.d.ws[1:nPlots.d.ws,1:4,,3], na.rm = TRUE)
sum(y.r[1:nPlots.r,1:nVisits.r,4])  + sum(y.d.ws[1:nPlots.d.ws,1:4,,4], na.rm = TRUE)

#Hemlock
sum(y.d.h, na.rm = TRUE)

#estimates of abundance (transformed)
exp(mean(jags.fit.g$sims.list$beta0[,,1],na.rm = TRUE))
exp(sd(jags.fit.g$sims.list$beta0[,,1],na.rm = TRUE))

exp(mean(jags.fit.g$sims.list$beta0[,,2],na.rm = TRUE))
exp(sd(jags.fit.g$sims.list$beta0[,,2],na.rm = TRUE))

exp(mean(jags.fit.g$sims.list$beta0[,,3],na.rm = TRUE))
exp(sd(jags.fit.g$sims.list$beta0[,,3],na.rm = TRUE))

exp(mean(jags.fit.g$sims.list$beta0[,,4],na.rm = TRUE))
exp(sd(jags.fit.g$sims.list$beta0[,,4],na.rm = TRUE))

###adult estimated abundance
#without mgmt effect
round(jags.fit.g$mean$lam.pred.0[4],1)
round(jags.fit.g$q2.5$lam.pred.0[4],1) 
round(jags.fit.g$q97.5$lam.pred.0[4],1) 
#with mgmt effect
round(jags.fit.g$mean$lam.pred.1[4],1)
round(jags.fit.g$q2.5$lam.pred.1[4],1)
round(jags.fit.g$q97.5$lam.pred.1[4],1)

### Percent differences in estimated abundance for each age class
#hatchling
(jags.fit.g$mean$lam.pred.1[1]-jags.fit.g$mean$lam.pred.0[1])/jags.fit.g$mean$lam.pred.0[1]

#juvenile
(jags.fit.g$mean$lam.pred.1[2]-jags.fit.g$mean$lam.pred.0[2])/jags.fit.g$mean$lam.pred.0[2]

#subadult
(jags.fit.g$mean$lam.pred.1[3]-jags.fit.g$mean$lam.pred.0[3])/jags.fit.g$mean$lam.pred.0[3]

#adult
(jags.fit.g$mean$lam.pred.1[4]-jags.fit.g$mean$lam.pred.0[4])/jags.fit.g$mean$lam.pred.0[4]

### ---- Goodness of fit ----
#Robust information
jags.fit.g$mean$bpv.r
jags.fit.g$q2.5$bpv.r
jags.fit.g$q97.5$bpv.r
jags.fit.g$Rhat$bpv.r
jags.fit.g$n.eff$bpv.r

jags.fit.g$mean$c.hat.r
jags.fit.g$q2.5$c.hat.r
jags.fit.g$q97.5$c.hat.r
jags.fit.g$Rhat$c.hat.r
jags.fit.g$n.eff$c.hat.r

plot(as.matrix(jags.fit.g$sims.list$fit.actual.r),as.matrix(jags.fit.g$sims.list$fit.sim.r),xlab = "Discrepancy actual data",ylab ="Discrepancy replicate data" )
abline(a=0,b=1,col="red")

#Depletion information
jags.fit.g$mean$bpv1.d
jags.fit.g$q2.5$bpv1.d
jags.fit.g$q97.5$bpv1.d
jags.fit.g$Rhat$bpv1.d
jags.fit.g$n.eff$bpv1.d

jags.fit.g$mean$c.hat1.d
jags.fit.g$q2.5$c.hat1.d
jags.fit.g$q97.5$c.hat1.d
jags.fit.g$Rhat$c.hat1.d
jags.fit.g$n.eff$c.hat1.d

plot(as.matrix(jags.fit.g$sims.list$fit.actual1.d),as.matrix(jags.fit.g$sims.list$fit.sim1.d),xlab = "Discrepancy actual data",ylab ="Discrepancy replicate data" )
abline(a=0,b=1,col="red")

jags.fit.g$mean$bpv2.d
jags.fit.g$q2.5$bpv2.d
jags.fit.g$q97.5$bpv2.d
jags.fit.g$Rhat$bpv2.d
jags.fit.g$n.eff$bpv2.d

jags.fit.g$mean$c.hat2.d
jags.fit.g$q2.5$c.hat2.d
jags.fit.g$q97.5$c.hat2.d
jags.fit.g$Rhat$c.hat2.d
jags.fit.g$n.eff$c.hat2.d

plot(as.matrix(jags.fit.g$sims.list$fit.actual2.d),as.matrix(jags.fit.g$sims.list$fit.sim2.d),xlab = "Discrepancy actual data",ylab ="Discrepancy replicate data" )
abline(a=0,b=1,col="red")

### ---- Graph for age structure ---- 
age.coef <-  as.matrix(jags.fit.g$samples[,c("AgeStr.31[1,1]","AgeStr.31[1,2]","AgeStr.31[1,3]","AgeStr.31[1,4]",
                                           "AgeStr.31[2,1]","AgeStr.31[2,2]","AgeStr.31[2,3]","AgeStr.31[2,4]",
                                           "AgeStr.31[3,1]","AgeStr.31[3,2]","AgeStr.31[3,3]","AgeStr.31[3,4]",
                                           "AgeStr.31[4,1]","AgeStr.31[4,2]","AgeStr.31[4,3]","AgeStr.31[4,4]",
                                           "AgeStr.31[5,1]","AgeStr.31[5,2]","AgeStr.31[5,3]","AgeStr.31[5,4]",
                                           "AgeStr.31[6,1]","AgeStr.31[6,2]","AgeStr.31[6,3]","AgeStr.31[6,4]",
                                           "AgeStr.32[1,1]","AgeStr.32[1,2]","AgeStr.32[1,3]","AgeStr.32[1,4]",
                                           "AgeStr.32[2,1]","AgeStr.32[2,2]","AgeStr.32[2,3]","AgeStr.32[2,4]",
                                           "AgeStr.32[3,1]","AgeStr.32[3,2]","AgeStr.32[3,3]","AgeStr.32[3,4]",
                                           "AgeStr.32[4,1]","AgeStr.32[4,2]","AgeStr.32[4,3]","AgeStr.32[4,4]",
                                           "AgeStr.32[5,1]","AgeStr.32[5,2]","AgeStr.32[5,3]","AgeStr.32[5,4]",
                                           "AgeStr.32[6,1]","AgeStr.32[6,2]","AgeStr.32[6,3]","AgeStr.32[6,4]")]) 



age.mean <- colMeans(age.coef)
names(age.mean)

age.dat <- matrix(NA, nrow = length(age.mean), ncol = 5)
age.dat[,1] <- names(age.mean)
age.dat[,2] <- age.mean
age.dat[,3] <- rep(c("Midstory removal + fire watershed","Reference watershed"),each = 24) #watershed
age.dat[,4] <- rep(c(2018,2018,2018,2018,2019,2019,2019,2019,
                     2020,2020,2020,2020,2021,2021,2021,2021,
                     2022,2022,2022,2022,2023,2023,2023,2023), by = 2)
age.dat[,5] <- rep(c("Hatchling","Juvenile","Subadult","Adult"), by = 6)
age.dat <- as.data.frame(age.dat)
names(age.dat)[1:5] <- c("name","mean","mgmt","year","age")
age.dat$mean <- as.numeric(age.dat$mean)
age.dat$year <- as.factor(age.dat$year)
age.dat$mgmt <- as.factor(age.dat$mgmt)
age.dat$age <- factor(age.dat$age, levels = c("Hatchling","Juvenile","Subadult","Adult"))
str(age.dat)


ggplot(data = age.dat)+ 
  aes(x = year, fill = age, weight = mean) +
  geom_bar(position = "fill",width = 0.75)+
  facet_grid(cols = vars(mgmt))+  
  theme_classic(base_size = 14) +
  labs(x = "Year", y = "Proportion", fill = "Age Class")+
  scale_fill_brewer(palette="Paired")
#Added lines externally using powerpoint

###---- Convergence and Traceplots ----

 plot(jags.fit.g$samples[,c("beta0[1,2]","beta0[4,1]","beta0[3,2]")])
 plot(jags.fit.g$samples[,c("beta0[1,1]","beta0[1,2]","beta0[1,3]")])
 plot(jags.fit.g$samples[,c("beta0[1,4]","beta0[2,1]","beta0[2,2]")])
 plot(jags.fit.g$samples[,c("beta0[2,3]","beta0[2,4]","beta0[3,1]")])
 plot(jags.fit.g$samples[,c("beta0[3,2]","beta0[3,3]","beta0[3,4]")])
 plot(jags.fit.g$samples[,c("beta0[4,1]","beta0[4,2]","beta0[4,3]")])
 plot(jags.fit.g$samples[,c("beta0[4,4]","beta0[5,1]","beta0[5,2]")])
 plot(jags.fit.g$samples[,c("beta0[5,3]","beta0[5,4]","beta0[6,1]")])
 plot(jags.fit.g$samples[,c("beta0[6,2]","beta0[6,3]","beta0[6,4]")])
 plot(jags.fit.g$samples[,c("beta0.d[1]","beta0.d[2]")])
 plot(jags.fit.g$samples[,c("beta0.d[3]","beta0.d[4]")])

 plot(jags.fit.g$samples[,c('beta.mgmt[1]','beta.mgmt[2]')])
 plot(jags.fit.g$samples[,c('beta.mgmt[3]','beta.mgmt[4]')])
 plot(jags.fit.g$samples[,c("beta.vpd.day[1]","beta.vpd.day[2]")])
 plot(jags.fit.g$samples[,c('beta.vpd.day[3]','beta.vpd.day[4]')])
 plot(jags.fit.g$samples[,c("alpha.vis","p0[1]","p0[2]")])
 plot(jags.fit.g$samples[,c("p0[3]","p0[4]")])  
 plot(jags.fit.g$samples[,c("sd.site","sd.p")])
#plot(jags.fit.g$samples[,c("mu.vis","sd.vis")])
 plot(jags.fit.g$samples[,c("omega.temp","omega.rain1","omega.rain5")])
 plot(jags.fit.g$samples[,c("omega.vpd[1]","omega.vpd[2]")])
 plot(jags.fit.g$samples[,c("omega.vpd[3]","omega.vpd[4]")])
 plot(jags.fit.g$samples[,c("avail0[1]","avail0[2]")])
 plot(jags.fit.g$samples[,c("avail0[3]","avail0[4]")])
 plot(jags.fit.g$samples[,c("r.nb[1]","r.nb[2]")])
 plot(jags.fit.g$samples[,c("r.nb[3]","r.nb[4]")])
 plot(jags.fit.g$samples[,c("r.nb.hem[1]","r.nb.hem[2]")])
 plot(jags.fit.g$samples[,c("r.nb.hem[3]","r.nb.hem[4]")])

pdf(file="Traceplots_3_part_Integrated_Model_JAGS3_June26_2026.pdf", height=11, width=8.5)  # for boxier images 
MCMCtrace(jags.fit.g, iter=600000,params = c("beta.mgmt[1]","beta.mgmt[2]","beta.mgmt[3]","beta.mgmt[4]",
                                           "beta.vpd.day[1]","beta.vpd.day[2]","beta.vpd.day[3]","beta.vpd.day[4]",
                                           "beta.elev",
                                           "lam.pred.0[1]","lam.pred.0[2]","lam.pred.0[3]","lam.pred.0[4]",
                                           "lam.pred.1[1]","lam.pred.1[2]","lam.pred.1[3]","lam.pred.1[4]",
                                           "Ntotal.32", "Ntotal.31.pre", "Ntotal.31.post",
                                           "p0[1]", "p0[2]","p0[3]","p0[4]",
                                           "sd.p","alpha.vis",
                                           "avail0[1]","avail0[2]","avail0[3]","avail0[4]",
                                           "omega.temp", "omega.rain1","omega.rain5", 
                                           "omega.vpd[1]","omega.vpd[2]","omega.vpd[3]","omega.vpd[4]",
                                           "lambda0.hem[1]","lambda0.hem[2]","lambda0.hem[3]","lambda0.hem[4]",
                                           "lambda0[1,1]","lambda0[1,2]","lambda0[1,3]","lambda0[1,4]",
                                           "lambda0[2,1]","lambda0[2,2]","lambda0[2,3]","lambda0[2,4]",
                                           "lambda0[3,1]","lambda0[3,2]","lambda0[3,3]","lambda0[3,4]",
                                           "lambda0[4,1]","lambda0[4,2]","lambda0[4,3]","lambda0[4,4]",
                                           "lambda0[5,1]","lambda0[5,2]","lambda0[5,3]","lambda0[5,4]",
                                           "lambda0[6,1]","lambda0[6,2]","lambda0[6,3]","lambda0[6,4]",
                                           "AgeStr.31[1,1]","AgeStr.31[2,1]","AgeStr.31[3,1]","AgeStr.31[4,1]","AgeStr.31[5,1]","AgeStr.31[6,1]",
                                           "AgeStr.31[1,2]","AgeStr.31[2,2]","AgeStr.31[3,2]","AgeStr.31[4,2]","AgeStr.31[5,2]","AgeStr.31[6,2]",
                                           "AgeStr.31[1,3]","AgeStr.31[2,3]","AgeStr.31[3,3]","AgeStr.31[4,3]","AgeStr.31[5,3]","AgeStr.31[6,3]",
                                           "AgeStr.31[1,4]","AgeStr.31[2,4]","AgeStr.31[3,4]","AgeStr.31[4,4]","AgeStr.31[5,4]","AgeStr.31[6,4]",
                                           "AgeStr.32[1,1]","AgeStr.32[2,1]","AgeStr.32[3,1]","AgeStr.32[4,1]","AgeStr.32[5,1]","AgeStr.32[6,1]",
                                           "AgeStr.32[1,2]","AgeStr.32[2,2]","AgeStr.32[3,2]","AgeStr.32[4,2]","AgeStr.32[5,2]","AgeStr.32[6,2]",
                                           "AgeStr.32[1,3]","AgeStr.32[2,3]","AgeStr.32[3,3]","AgeStr.32[4,3]","AgeStr.32[5,3]","AgeStr.32[6,3]",
                                           "AgeStr.32[1,4]","AgeStr.32[2,4]","AgeStr.32[3,4]","AgeStr.32[4,4]","AgeStr.32[5,4]","AgeStr.32[6,4]"),ISB = FALSE, exact = TRUE, pdf = FALSE)

dev.off()


### ---- graphing posterior distribution estimates ----

# for beta.mgmgt
MCMCplot(jags.fit.g,
         params = "beta.mgmt",
         ci = c(50,95),
         labels = age.names) 

#comparing vpd effects
MCMCplot(jags.fit.g,
         params = c("beta.vpd.day","omega.vpd"))#,
#         labels = c(age.names,age.names)) 

#for abundance
MCMCplot(jags.fit.g,
         params = c("beta.mgmt", "beta.vpd.day"),
         ci = c(50,95),
         labels = c("Midstory removal + fire on hatchlings",
                    "Midstory removal + fire on juveniles",
                    "Midstory removal + fire on subadults",
                    "Midstory removal + fire on adults",
                    "Mean daily VPD on hatchlings","Mean daily VPD on juveniles","Mean daily VPD on subadults","Mean daily VPD on adults"),
         guide_lines = TRUE) 

#for capture probability (availability + detection)
MCMCplot(jags.fit.g,
         params = c("omega.rain1","omega.rain5","omega.vpd","omega.temp","alpha.vis"),
         ci = c(50,95),
         
         labels = c("24-hour rainfall","5-day rainfall",
                    "VPD on hatchlings","VPD on juveniles","VPD on subadults","VPD on adults",
                    "Temperature",
                    "Ground visibility"),
         guide_lines = TRUE,
         xlim = c(-1, 0.75))


###---- Abundance ----


# Create dataframe for graphing
datN <- data.frame(N=jags.fit.g$sims.list$lam.pred.0[,1]) #create initial dataframe of hatchlings from unburned plots
datN <- rbind(datN,data.frame(N=jags.fit.g$sims.list$lam.pred.0[,2])) #add juveniles from unburned plots
datN <- rbind(datN,data.frame(N=jags.fit.g$sims.list$lam.pred.0[,3])) #add subadults from unburned plots
datN <- rbind(datN,data.frame(N=jags.fit.g$sims.list$lam.pred.0[,4])) #add adults from unburned plots

datN$AgeClass <- rep(c("Hatchling","Juvenile","Subadult","Adult"),each=36000) #create and label size classes variable
datN$Treatment <- "Reference" #create and label treatment variable



datNtreat <- data.frame(N=jags.fit.g$sims.list$lam.pred.1[,1]) #add hatchlings from unburned plots post-burn
datNtreat <- rbind(datNtreat,data.frame(N=jags.fit.g$sims.list$lam.pred.1[,2])) #add juveniles from unburned plots post-burn
datNtreat <- rbind(datNtreat,data.frame(N=jags.fit.g$sims.list$lam.pred.1[,3])) #add subadults from unburned plots post-burn
datNtreat <- rbind(datNtreat,data.frame(N=jags.fit.g$sims.list$lam.pred.1[,4])) #add adults from unburned plots post-burn

datNtreat$AgeClass <- rep(c("Hatchling","Juvenile","Subadult","Adult"),each=36000) #create and label size classes variable
datNtreat$Treatment <- "Midstory removal + fire" #create and label treatment variable


dat.all <- rbind(datN,datNtreat) #merge unburned and burned data sets into single dataframe


dat.all$AgeClass <- factor(dat.all$AgeClass, levels = c("Hatchling","Juvenile","Subadult","Adult"))
dat.all$Treatment <- factor(dat.all$Treatment)


#graph results of posterior distributions


p1 <- ggplot(data = dat.all, aes(x = N)) +
  geom_density(aes(fill = Treatment), alpha = 0.5) +
  scale_fill_manual(values = c("blue","red")) +
  facet_grid(~AgeClass) +
  xlim(0,25) +
  theme_classic() +
  labs(fill = "Management") +
  xlab("Abundance (lambda per 25 m^2 plot per year)") 

p1

###---- Detection and ground visibility ----
coef.det <- as.matrix(jags.fit.g$samples[,c("alpha.vis", 
                                          "p0[1]","p0[2]","p0[3]","p0[4]", "sd.p")])

n.iter <- length(coef.det)*0.01
vis.pred <- rep(c(0,1,2,3,4,5), each=20)

det.pred.h <- matrix(NA, nrow=n.iter, ncol=length(vis.pred))  
det.pred.j <- matrix(NA, nrow=n.iter, ncol=length(vis.pred))  
det.pred.s <- matrix(NA, nrow=n.iter, ncol=length(vis.pred))  
det.pred.a <- matrix(NA, nrow=n.iter, ncol=length(vis.pred))  


for(i in 1:n.iter) {
  for (j in 1:length(vis.pred)) {
    det.pred.h[i,j] <- plogis(qlogis(coef.det[i,"p0[1]"]) + coef.det[i,"alpha.vis"]*vis.pred[j])
  }
}
for(i in 1:n.iter) {
  for (j in 1:length(vis.pred)) {
    det.pred.j[i,j] <- plogis(qlogis(coef.det[i,"p0[2]"]) + coef.det[i,"alpha.vis"]*vis.pred[j])
  }
}

for(i in 1:n.iter) {
  for (j in 1:length(vis.pred)) {
    det.pred.s[i,j] <- plogis(qlogis(coef.det[i,"p0[3]"]) + coef.det[i,"alpha.vis"]*vis.pred[j])
  }
}

for(i in 1:n.iter) {
  for (j in 1:length(vis.pred)) {
    det.pred.a[i,j] <- plogis(qlogis(coef.det[i,"p0[4]"]) + coef.det[i,"alpha.vis"]*vis.pred[j])
  }
}

det.pred.h <- as.data.frame(det.pred.h)
colnames(det.pred.h) <- vis.pred
det.pred.h <- stack(det.pred.h)
det.pred.h$ind <- as.numeric(paste(det.pred.h$ind))
#det.pred.h$vis <- (post.pred.vpd1$ind*sd(VPD.daymet.r))+mean(VPD.daymet.r)
det.pred.h$age <- "Hatchling"

det.pred.j <- as.data.frame(det.pred.j)
colnames(det.pred.j) <- vis.pred
det.pred.j <- stack(det.pred.j)
det.pred.j$ind <- as.numeric(paste(det.pred.j$ind))
det.pred.j$age <- "Juvenile"

det.pred.s <- as.data.frame(det.pred.s)
colnames(det.pred.s) <- vis.pred
det.pred.s <- stack(det.pred.s)
det.pred.s$ind <- as.numeric(paste(det.pred.s$ind))
det.pred.s$age <- "Subadult"

det.pred.a <- as.data.frame(det.pred.a)
colnames(det.pred.a) <- vis.pred
det.pred.a <- stack(det.pred.a)
det.pred.a$ind <- as.numeric(paste(det.pred.a$ind))
det.pred.a$age <- "Adult"

det.pred.all <- rbind(det.pred.h,det.pred.j, det.pred.s, det.pred.a)
det.pred.all$ind <- as.factor(det.pred.all$ind)
det.pred.all$vis <- ifelse(det.pred.all$ind == 0, 0,
                           ifelse(det.pred.all$ind == 1, 1,
                                  ifelse(det.pred.all$ind == 2, 2,
                                         ifelse(det.pred.all$ind ==3 , 3,
                                                ifelse(det.pred.all$ind == 4, 4,5)))))
det.pred.all$age <- factor(det.pred.all$age,levels = c("Adult","Subadult",
                                                       "Juvenile","Hatchling"))
det.pred.all$vis <- as.factor(det.pred.all$vis)

det.plot <- ggplot(data = det.pred.all,
                   aes(x = vis, y = values, colour = age,fill = age)) +
  geom_violin()+
  #ggdist::stat_eye()+
  labs(x = "Ground visibility", y = "Detection", 
       color = "Age Class", fill = "Age Class") +
  scale_color_brewer(palette="Paired") +
  scale_fill_brewer(palette="Paired") +
  stat_summary(fun = "mean",
               geom = "point",
               position=position_dodge(0.9))+
  theme_classic(base_size = 15)
det.plot  

### ---- Estimated ground vis plots ----

# ground visibility
mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])

mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])

#Creating graph that compares estimated vis.r for WS32 compared to counts and observed vis for WS32 to counts

pred.vis <- jags.fit.g$sims.list$vis.r
pred.vis1 <- pred.vis[mean(1:36000),c(10:18),]

dimnames(pred.vis1) <- list (SiteID = c('WS32A','WS32B','WS32C','WS32D',
                                        'WS32E','WS32F','WS32G','WS32H','WS32I'),
                             Visit = c(1:27))
pred.vis1 <- as.data.frame(pred.vis1)
pred.vis1$SiteID <- c('WS32A','WS32B','WS32C','WS32D','WS32E','WS32F',
                      'WS32G','WS32H','WS32I')

colnames(pred.vis1) <- c("Visit.1","Visit.2","Visit.3","Visit.4","Visit.5","Visit.6",
                         "Visit.7","Visit.8","Visit.9","Visit.10","Visit.11",
                         "Visit.12","Visit.13","Visit.14","Visit.15","Visit.16",
                         "Visit.17","Visit.18","Visit.19","Visit.20","Visit.21",
                         "Visit.22","Visit.23","Visit.24","Visit.25","Visit.26",
                         "Visit.27","SiteID")
pred.vis2 <- pred.vis1 %>%
                pivot_longer(cols = c("Visit.1","Visit.2","Visit.3","Visit.4",
                                      "Visit.5","Visit.6","Visit.7","Visit.8",
                                      "Visit.9","Visit.10","Visit.11","Visit.12",
                                      "Visit.13","Visit.14","Visit.15","Visit.16",
                                      "Visit.17","Visit.18","Visit.19","Visit.20",
                                      "Visit.21","Visit.22","Visit.23","Visit.24",
                                      "Visit.25","Visit.26","Visit.27"),
                             values_to = "GroundVis")

#separating visit
pred.vis2 <-pred.vis2 %>% separate(name, c('Visit.1', 'Visit'))
pred.vis2$Site <- "WS32"
pred.vis3 <- merge(pred.vis2,Visits.r,by = c("Visit","Site"))

dat.Sample.2r$SiteID <- paste(dat.Sample.2r$Site, dat.Sample.2r$Plot, sep = "")

pred.vis3 <- merge(pred.vis3, dat.Sample.2r,by = c("Site","Visit",
                                                       "SiteID","sampleDate"))
pred.vis3$Visit <- factor(pred.vis3$Visit, 
                          levels = c(1:27))
pred.vis3$GroundVisRound <- round(pred.vis3$GroundVis,0)
pred.vis3$GroundVisRound <- factor(pred.vis3$GroundVisRound,
                                   levels = c(1:5))
pred.vis3$n.all.Pleth <- as.integer(pred.vis3$n.all.Pleth)

ggplot(data = pred.vis3, aes(x = SiteID, fill = GroundVisRound)) + 
  geom_col(aes(y=n.all.Pleth),position = 'dodge')+
  ylim(0,13)+
  labs(x = "Site ID", y = "Maximum observed counts",
       fill = "Mean estimated\nground visibility")+
  theme_classic()

#Creating graph to compare maximum observed counts from the depletion sampling design
vis.count <- na.omit(ws.d.Pleth.count)
vis.count$Year <- as.factor(year(ws.d.Pleth.count$Date))
vis.count <- subset(vis.count, Site == "WS32")
vis.count$SiteID <- paste(vis.count$Site, vis.count$Plot,
                          sep = "")
vis.count <- subset(vis.count, SiteID == c('WS32A','WS32B','WS32C',
                                           'WS32D','WS32E','WS32F',
                                           'WS32G','WS32H','WS32I'))

weather.d.ws$SiteID <- paste(weather.d.ws$Site, weather.d.ws$Plot,
                             sep = "")
vis.count <- merge(vis.count,weather.d.ws, by = c("Date","SiteID","Site","Plot"))
vis.count$GroundVis <- factor(vis.count$GroundVis,
                                   levels = c(1:5))
vis.count1 <- vis.count[!is.na(vis.count$GroundVis),]



ggplot(data = vis.count1, aes(x = SiteID, fill = GroundVis)) + 
  geom_col(aes(y=n.all.Pleth),position = 'dodge')+
#  ylim(0,13)+
  labs(x = "Site ID", y = "Maximum observed counts",
       fill = "Mean estimated\nground visibility")+
  theme_classic()


### ---- Original plots sensitivity analysis ----
jags.fit.18 <- readRDS("C:/Users/grabk/Downloads/OUT_3_part_Integrated_Model_JAGS3_Hemlock_4classes_Originalplots_gPOIS.rds")

#for abundance
MCMCplot(jags.fit.18,
         params = c("beta.mgmt", "beta.vpd.day"),
         ci = c(50,95),
         labels = c("Midstory removal + fire on hatchlings",
                    "Midstory removal + fire on juveniles",
                    "Midstory removal + fire on subadults",
                    "Midstory removal + fire on adults",
                    "Mean daily VPD on hatchlings","Mean daily VPD on juveniles","Mean daily VPD on subadults","Mean daily VPD on adults"),
         guide_lines = TRUE) 

#for capture probability (availability + detection)
MCMCplot(jags.fit.18,
         params = c("omega.rain1","omega.rain5","omega.vpd","omega.temp","alpha.vis"),
         ci = c(50,95),
         
         labels = c("24-hour rainfall","5-day rainfall",
                    "VPD on hatchlings","VPD on juveniles","VPD on subadults","VPD on adults",
                    "Temperature",
                    "Ground visibility"),
         guide_lines = TRUE,
         xlim = c(-1, 0.75))


### Estimated abundance distributions

# Create dataframe for graphing
datN.18 <- data.frame(N=jags.fit.18$sims.list$lam.pred.0[,1]) #create initial dataframe of hatchlings from unburned plots
datN.18 <- rbind(datN.18,data.frame(N=jags.fit.18$sims.list$lam.pred.0[,2])) #add juveniles from unburned plots
datN.18 <- rbind(datN.18,data.frame(N=jags.fit.18$sims.list$lam.pred.0[,3])) #add subadults from unburned plots
datN.18 <- rbind(datN.18,data.frame(N=jags.fit.18$sims.list$lam.pred.0[,4])) #add adults from unburned plots

datN.18$AgeClass <- rep(c("Hatchling","Juvenile","Subadult","Adult"),each=36000) #create and label size classes variable
datN.18$Treatment <- "Reference" #create and label treatment variable



datNtreat.18 <- data.frame(N=jags.fit.18$sims.list$lam.pred.1[,1]) #add hatchlings from unburned plots post-burn
datNtreat.18 <- rbind(datNtreat.18,data.frame(N=jags.fit.18$sims.list$lam.pred.1[,2])) #add juveniles from unburned plots post-burn
datNtreat.18 <- rbind(datNtreat.18,data.frame(N=jags.fit.18$sims.list$lam.pred.1[,3])) #add subadults from unburned plots post-burn
datNtreat.18 <- rbind(datNtreat.18,data.frame(N=jags.fit.18$sims.list$lam.pred.1[,4])) #add adults from unburned plots post-burn

datNtreat.18$AgeClass <- rep(c("Hatchling","Juvenile","Subadult","Adult"),each=36000) #create and label size classes variable
datNtreat.18$Treatment <- "Midstory removal + fire" #create and label treatment variable


dat.all.18 <- rbind(datN.18,datNtreat.18) #merge unburned and burned data sets into single dataframe


dat.all.18$AgeClass <- factor(dat.all.18$AgeClass, levels = c("Hatchling","Juvenile","Subadult","Adult"))
dat.all$Treatment <- factor(dat.all.18$Treatment)


#graph results of posterior distributions
p2 <- ggplot(data = dat.all.18, aes(x = N)) +
  geom_density(aes(fill = Treatment), alpha = 0.5) +
  scale_fill_manual(values = c("blue","red")) +
  facet_grid(~AgeClass) +
  xlim(0,25) +
  theme_classic() +
  labs(fill = "Management") +
  xlab("Abundance (lambda per 25 m^2 plot per year)") 

p2
