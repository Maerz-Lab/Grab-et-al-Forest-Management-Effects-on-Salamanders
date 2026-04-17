# This code is for creating graphics from the output of the model for the manuscript
# Last modified 4/3/2026
#setwd("C:/Users/grabk/Downloads/Manuscript Things")
jags.fit <- readRDS("OUT_3_part_Integrated_Model_JAGS3_Hemlock_4classes_2_1.rds")
#jags.fit <- OUT_3_part_Integrated_Model_JAGS3_Hemlock_4classes_2


library(dplyr)
library(MCMCvis)
library(tidyr)
library(readr)
#install.packages('gridExtra')
library(gridExtra)
#citation('MCMCvis')
#library(tidybayes)
#library(bayesplot)
library(ggplot2)
#library(ggthemes)
library(ggdist)
library(jagsUI)
#citation("MCMCvis")

results <- MCMCsummary(jags.fit)
write.csv(results, "Summary_3_part_Integrated_Model_JAGS3.csv")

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
exp(jags.fit$mean$beta0)
mean(exp(jags.fit$mean$beta0[,1]))
mean(exp(jags.fit$mean$beta0[,2]))

exp(mean(jags.fit$sims.list$beta0[,,1],na.rm = TRUE))
exp(sd(jags.fit$sims.list$beta0[,,1],na.rm = TRUE))

exp(mean(jags.fit$sims.list$beta0[,,2],na.rm = TRUE))
exp(sd(jags.fit$sims.list$beta0[,,2],na.rm = TRUE))

exp(mean(jags.fit$sims.list$beta0[,,3],na.rm = TRUE))
exp(sd(jags.fit$sims.list$beta0[,,3],na.rm = TRUE))

exp(mean(jags.fit$sims.list$beta0[,,4],na.rm = TRUE))
exp(sd(jags.fit$sims.list$beta0[,,4],na.rm = TRUE))

# ground visibility
mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])

mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS31'])
mean(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])
sd(precip.d.ws$GroundVis[precip.d.ws$Site == 'WS32'])

###adult estimated abundance
#without mgmt effect
jags.fit$mean$lam.pred.0[4] 
jags.fit$q2.5$lam.pred.0[4] 
jags.fit$q97.5$lam.pred.0[4] 
#with mgmt effect
jags.fit$mean$lam.pred.1[4] 
jags.fit$q2.5$lam.pred.1[4] 
jags.fit$q97.5$lam.pred.1[4] 

### Percent differences in estimated abundance for each age class
#hatchling
(jags.fit$mean$lam.pred.1[1]-jags.fit$mean$lam.pred.0[1])/jags.fit$mean$lam.pred.0[1]

#juvenile
(jags.fit$mean$lam.pred.1[2]-jags.fit$mean$lam.pred.0[2])/jags.fit$mean$lam.pred.0[2]

#subadult
(jags.fit$mean$lam.pred.1[3]-jags.fit$mean$lam.pred.0[3])/jags.fit$mean$lam.pred.0[3]

#adult
(jags.fit$mean$lam.pred.1[4]-jags.fit$mean$lam.pred.0[4])/jags.fit$mean$lam.pred.0[4]


### ---- Goodness of fit ----
#Robust information
jags.fit$mean$bpv.r
jags.fit$q2.5$bpv.r
jags.fit$q97.5$bpv.r
jags.fit$Rhat$bpv.r
jags.fit$n.eff$bpv.r

jags.fit$mean$c.hat.r
jags.fit$q2.5$c.hat.r
jags.fit$q97.5$c.hat.r
jags.fit$Rhat$c.hat.r
jags.fit$n.eff$c.hat.r

plot(as.matrix(jags.fit$sims.list$fit.actual.r),as.matrix(jags.fit$sims.list$fit.sim.r),xlab = "Discrepancy actual data",ylab ="Discrepancy replicate data" )
abline(a=0,b=1,col="red")

#Depletion information
jags.fit$mean$bpv1.d
jags.fit$q2.5$bpv1.d
jags.fit$q97.5$bpv1.d
jags.fit$Rhat$bpv1.d
jags.fit$n.eff$bpv1.d

jags.fit$mean$c.hat1.d
jags.fit$q2.5$c.hat1.d
jags.fit$q97.5$c.hat1.d
jags.fit$Rhat$c.hat1.d
jags.fit$n.eff$c.hat1.d

plot(as.matrix(jags.fit$sims.list$fit.actual1.d),as.matrix(jags.fit$sims.list$fit.sim1.d),xlab = "Discrepancy actual data",ylab ="Discrepancy replicate data" )
abline(a=0,b=1,col="red")

jags.fit$mean$bpv2.d
jags.fit$q2.5$bpv2.d
jags.fit$q97.5$bpv2.d
jags.fit$Rhat$bpv2.d
jags.fit$n.eff$bpv2.d

jags.fit$mean$c.hat2.d
jags.fit$q2.5$c.hat2.d
jags.fit$q97.5$c.hat2.d
jags.fit$Rhat$c.hat2.d
jags.fit$n.eff$c.hat2.d

plot(as.matrix(jags.fit$sims.list$fit.actual2.d),as.matrix(jags.fit$sims.list$fit.sim2.d),xlab = "Discrepancy actual data",ylab ="Discrepancy replicate data" )
abline(a=0,b=1,col="red")


#Hemlock information
jags.fit$mean$bpv1.hem
jags.fit$q2.5$bpv1.hem
jags.fit$q97.5$bpv1.hem
jags.fit$Rhat$bpv1.hem
jags.fit$n.eff$bpv1.hem

jags.fit$mean$c.hat1.hem
jags.fit$q2.5$c.hat1.hem
jags.fit$q97.5$c.hat1.hem
jags.fit$Rhat$c.hat1.hem
jags.fit$n.eff$c.hat1.hem

jags.fit$mean$bpv2.hem
jags.fit$q2.5$bpv2.hem
jags.fit$q97.5$bpv2.hem
jags.fit$Rhat$bpv2.hem
jags.fit$n.eff$bpv2.hem

jags.fit$mean$c.hat2.hem
jags.fit$q2.5$c.hat2.hem
jags.fit$q97.5$c.hat2.hem
jags.fit$Rhat$c.hat2.hem
jags.fit$n.eff$c.hat2.hem

#beta values for the hemlock model
jags.fit$mean$beta0.d
jags.fit$q2.5$beta0.d
jags.fit$q97.5$beta0.d
jags.fit$Rhat$beta0.d
jags.fit$n.eff$beta0.d

jags.fit$mean$sd.site
jags.fit$q2.5$sd.site
jags.fit$q97.5$sd.site
jags.fit$Rhat$sd.site
jags.fit$n.eff$sd.site

### ---- Getting numbers for results section ----

results <- MCMCsummary(jags.fit)
write.csv(results, "Summary_3_part_Integrated_Model_JAGS3_FINAL.csv")

MCMCsummary(jags.fit, params = c("beta.vpd.day","beta.mgmt", #"beta.elev",
                                 #detection model
                                 "p0", "sd.p","alpha.vis",#"vis.r",
                                 #availability model
                                 "avail0","omega.temp", "omega.vpd", "omega.rain1","omega.rain5"),
            round = 3)

jags.fit$Rhat$sd.p


exp(MCMCsummary(jags.fit, params = c("beta0")))

#results_2.0 <- jags.fit$mean
#jags.fit$q97.5
#jags.fit$mean, jags.fit$sd, jags.fit$q2.5, jags.fit$q97.5, jags.fit$Rhat,jags.fit$n.eff)

#write.csv(results_2.0, "Summary_3_part_Integrated_Model_JAGS3_May8_2024.csv")

exp(jags.fit$q97.5$beta.mgmt)
plogis(jags.fit$mean$p0)

jags.fit$mean$p0
jags.fit$q2.5$p0
jags.fit$q97.5$p0
jags.fit$Rhat$p0
jags.fit$n.eff$p0


## age structure stuff
pre.31 <- jags.fit$mean$AgeStr.31[1,]
post.31 <- colMeans(jags.fit$mean$AgeStr.31[2:6,])
pie(pre.31, labels = c("Hatchling", "Juvenile", "Subadult", "Adult"))
pie(post.31)

jags.fit$mean$AgeStr.32


# ground vis for ws 31 in robust design
mean(jags.fit$sims.list$vis.r[,1:9,1:3]) # value for vis before burn
min(jags.fit$sims.list$vis.r[,1:9,1:3])
max(jags.fit$sims.list$vis.r[,1:9,1:3])

mean(jags.fit$sims.list$vis.r[,1:9,4:27]) # value for vis after burn
min(jags.fit$sims.list$vis.r[,1:9,])
max(jags.fit$sims.list$vis.r[,1:9,])

# ground vis for ws 32 in robust design
mean(jags.fit$sims.list$vis.r[,10:18,]) # value for vis after burn
min(jags.fit$sims.list$vis.r[,10:18,])
max(jags.fit$sims.list$vis.r[,10:18,])

#hemlock stuff
jags.fit$mean$beta0.d


### ---- Graph for age structure ---- 

pre.31 <- jags.fit$mean$AgeStr.31
post.31 <- jags.fit$mean$AgeStr.31[2:6,]
pie(post.31[5,], labels = c("Hatchling", "Juvenile", "Subadult", "Adult"))
pie(post.31)

ws32 <- jags.fit$mean$AgeStr.32
pie(ws32[6,], labels = c("Hatchling", "Juvenile", "Subadult", "Adult"))

jags.fit$q97.5$AgeStr.31

age.coef <-  as.matrix(jags.fit$samples[,c("AgeStr.31[1,1]","AgeStr.31[1,2]","AgeStr.31[1,3]","AgeStr.31[1,4]",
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
#Added dotted lines externally using powerpoint

###---- Convergence and Traceplots ----

 plot(jags.fit$samples[,c("beta0[1,2]","beta0[4,1]","beta0[3,2]")])
 plot(jags.fit$samples[,c("beta0[1,1]","beta0[1,2]","beta0[1,3]")])
 plot(jags.fit$samples[,c("beta0[1,4]","beta0[2,1]","beta0[2,2]")])
 plot(jags.fit$samples[,c("beta0[2,3]","beta0[2,4]","beta0[3,1]")])
 plot(jags.fit$samples[,c("beta0[3,2]","beta0[3,3]","beta0[3,4]")])
 plot(jags.fit$samples[,c("beta0[4,1]","beta0[4,2]","beta0[4,3]")])
 plot(jags.fit$samples[,c("beta0[4,4]","beta0[5,1]","beta0[5,2]")])
 plot(jags.fit$samples[,c("beta0[5,3]","beta0[5,4]","beta0[6,1]")])
 plot(jags.fit$samples[,c("beta0[6,2]","beta0[6,3]","beta0[6,4]")])
 plot(jags.fit$samples[,c("beta0.d[1]","beta0.d[2]")])
 plot(jags.fit$samples[,c("beta0.d[3]","beta0.d[4]")])

 plot(jags.fit$samples[,c('beta.mgmt[1]','beta.mgmt[2]')])
 plot(jags.fit$samples[,c('beta.mgmt[3]','beta.mgmt[4]')])
 plot(jags.fit$samples[,c("beta.vpd.day[1]","beta.vpd.day[2]")])
 plot(jags.fit$samples[,c('beta.vpd.day[3]','beta.vpd.day[4]')])
 plot(jags.fit$samples[,c("alpha.vis","p0[1]","p0[2]")])
 plot(jags.fit$samples[,c("p0[3]","p0[4]")])  
 plot(jags.fit$samples[,c("sd.site","sd.p")])
 plot(jags.fit$samples[,c("mu.vis","sd.vis")])
 plot(jags.fit$samples[,c("omega.temp","omega.rain1","omega.rain5")])
 plot(jags.fit$samples[,c("omega.vpd[1]","omega.vpd[2]")])
 plot(jags.fit$samples[,c("omega.vpd[3]","omega.vpd[4]")])
 plot(jags.fit$samples[,c("avail0[1]","avail0[2]")])
 plot(jags.fit$samples[,c("avail0[3]","avail0[4]")])

 

pdf(file="Traceplots_3_part_Integrated_Model_JAGS3_April3_2026.pdf", height=11, width=8.5)  # for boxier images 
MCMCtrace(jags.fit, iter=600000,params = c("beta.mgmt[1]","beta.mgmt[2]","beta.mgmt[3]","beta.mgmt[4]",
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


## ---- graphing posterior distribution estimates ----

whiskerplot(jags.fit, "beta.mgmt") # using what jagsUI already has
traceplot(jags.fit,parameters = "beta.mgmt")


age.names <- c("Hatchling", "Juvenile", "Subadult", "Adult")
alpha.names <- c("Intercept", "GroundVis")
beta.names <- c("Intercept", "WS","Elevation")

# for beta.mgmgt
MCMCplot(jags.fit,
         params = "beta.mgmt",
         ci = c(50,95),
         labels = age.names) 

#comparing vpd effects
MCMCplot(jags.fit,
         params = c("beta.vpd.day","omega.vpd"))#,
#         labels = c(age.names,age.names)) 

#for abundance
MCMCplot(jags.fit,
         params = c("beta.mgmt", "beta.vpd.day"),
         ci = c(50,95),
         labels = c("Midstory removal + fire on hatchlings",
                    "Midstory removal + fire on juveniles",
                    "Midstory removal + fire on subadults",
                    "Midstory removal + fire on adults",
                    "Mean daily VPD on hatchlings","Mean daily VPD on juveniles","Mean daily VPD on subadults","Mean daily VPD on adults"),
         guide_lines = TRUE) 

#for capture probability (availability + detection)
MCMCplot(jags.fit,
         params = c("omega.rain1","omega.rain5","omega.vpd","omega.temp","alpha.vis"),
         labels = c("24-hour rainfall","5-day rainfall",
                    "VPD on hatchlings","VPD on juveniles","VPD on subadults","VPD on adults",
                    "Temperature",
                    "Ground visibility"),
         guide_lines = TRUE,
         xlim = c(-1, 0.75))


###---- Abundance ----


# Create dataframe for graphing
datN <- data.frame(N=jags.fit$sims.list$lam.pred.0[,1]) #create initial dataframe of hatchlings from unburned plots
datN <- rbind(datN,data.frame(N=jags.fit$sims.list$lam.pred.0[,2])) #add juveniles from unburned plots
datN <- rbind(datN,data.frame(N=jags.fit$sims.list$lam.pred.0[,3])) #add subadults from unburned plots
datN <- rbind(datN,data.frame(N=jags.fit$sims.list$lam.pred.0[,4])) #add adults from unburned plots

datN$AgeClass <- rep(c("Hatchling","Juvenile","Subadult","Adult"),each=36000) #create and label size classes variable
datN$Treatment <- "Reference" #create and label treatment variable



datNtreat <- data.frame(N=jags.fit$sims.list$lam.pred.1[,1]) #add hatchlings from unburned plots post-burn
datNtreat <- rbind(datNtreat,data.frame(N=jags.fit$sims.list$lam.pred.1[,2])) #add juveniles from unburned plots post-burn
datNtreat <- rbind(datNtreat,data.frame(N=jags.fit$sims.list$lam.pred.1[,3])) #add subadults from unburned plots post-burn
datNtreat <- rbind(datNtreat,data.frame(N=jags.fit$sims.list$lam.pred.1[,4])) #add adults from unburned plots post-burn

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
  xlab("Abundance (N)") 

p1

###---- Detection and ground visibility ----
coef.det <- as.matrix(jags.fit$samples[,c("alpha.vis", 
                                          "p0[1]","p0[2]","p0[3]","p0[4]")])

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

det.plot <- ggplot(data = det.pred.all,aes(x = vis, y = values, colour = age,fill = age)) +
  scale_color_brewer(palette="Paired") +
  scale_fill_brewer(palette="Paired") +
  stat_eye(.width = c(0.5,0.95), 
           position = position_dodge(width=0.5)) +
  theme_classic(base_size = 14) +
  ylim(0,0.45)+
  labs(x = "Ground visibility", y = "Detection", color = "Age Class", fill = "Age Class") 
#scale_color_brewer(palette="Paired")

det.plot
