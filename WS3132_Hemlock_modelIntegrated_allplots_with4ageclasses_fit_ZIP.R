## last modified 06/23/2026 by Kirstine Grab 
## This code is for running the model in the cloud cluster
## This code is the zero-inflated poisson run of the model

##### THIS SCRIPT IS FOR ALL WS3132 PLOTS AND INCLUDES AGE CLASS
library(abind)
library(reshape2)
library(tidyr)
library(dplyr)
library(ggplot2)
library(ggpubr)
library(stringr)
library(jagsUI)
library(lubridate)

#print(citation(package = 'stringr'), bibtex=TRUE)

#### ---- Read in plot level data ----

dat.sites <- read.csv("Maerz_Lab_Salamander_Study_Sites.csv")
dat.sites <- subset(dat.sites, Main.Project!="Genetics")

dat.plots <- read.csv("Maerz_Lab_Salamander_Study_Plots_Sep_2023.csv")
names(dat.plots)[names(dat.plots) == "Main.Proje"] <- "Main.Project"

dat.ALLLAB.plots <- merge(dat.plots,dat.sites, by = c("Site","Main.Project"), all.x = TRUE)


dat.Hemlock.plots.main <- subset(dat.ALLLAB.plots, Main.Project=="Hemlock")
dat.Hemlock.plots.main <- subset(dat.Hemlock.plots.main, Site!="WS32"  )
unique(dat.Hemlock.plots.main$Plot)


#subset desired plots
dat.WS32.plots <- subset(dat.ALLLAB.plots, Site=="WS32" & (Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I" | Plot=="Q" |Plot=="R" |Plot=="P" | Plot=="K" |Plot=="L"| Plot=="J"| Plot=="M" |Plot=="N" | Plot=="O"))

dat.WS31.plots <- subset(dat.ALLLAB.plots, Site=="WS31"& (Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I" | Plot=="K" |Plot=="L" |Plot=="M" |Plot=="N" | Plot=="O" | Plot=="P"))

dat.WS31_32.plots <- rbind(dat.WS31.plots,dat.WS32.plots)
dat.WS31_32.plots.r <- subset(dat.WS31_32.plots, Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I")

#Elevation for plots
min(dat.WS31_32.plots$DEM10m[dat.WS31_32.plots$Site=='WS31'])
max(dat.WS31_32.plots$DEM10m[dat.WS31_32.plots$Site=='WS31'])
min(dat.WS31_32.plots$DEM10m[dat.WS31_32.plots$Site=='WS32'])
max(dat.WS31_32.plots$DEM10m[dat.WS31_32.plots$Site=='WS32'])

### ---- Plot-level Weather Data ----

# Bring in Weather data
weather.rob <- read.csv("EnvData2016_2020_PrimaryQAQC_9APR24.csv")
weather.rob <- subset(weather.rob, watershed=="32"|watershed=="31")
weather.rob$watershed[weather.rob$watershed=="31"] <- "WS31"
weather.rob$watershed[weather.rob$watershed=="32"] <- "WS32"
names(weather.rob)[names(weather.rob) == "watershed"] <- "Site"
names(weather.rob)[names(weather.rob) == "date"] <- "Date"
names(weather.rob)[names(weather.rob) == "replicate"] <- "Plot"
weather.rob$sampleDate <- as.Date(weather.rob$Sample.Night.Date, format = "%m/%d/%Y") 
weather.rob$Date <- as.Date(weather.rob$Date, format = "%m/%d/%Y") 
weather.rob$Month <- as.numeric(format(weather.rob$sampleDate, "%m")) #extract sample month as numeric value
weather.rob$Year <- as.numeric(format(weather.rob$sampleDate, "%Y")) #extract year
unique(weather.rob$Site)
unique(weather.rob$Plot)

weather.dep <- read.csv("2021_to_2023_Environmental_Data_Primary QAQC_9APR24.csv")
weather.dep$WS_Site[weather.dep$WS_Site=="31"] <- "WS31"
weather.dep$WS_Site[weather.dep$WS_Site=="32"] <- "WS32"
weather.dep$WS_Site[weather.dep$WS_Site=="WS 31"] <- "WS31"
weather.dep$WS_Site[weather.dep$WS_Site=="WS 32"] <- "WS32"
names(weather.dep)[names(weather.dep) == "WS_Site"] <- "Site"
weather.dep$sampleDate <- as.Date(weather.dep$Sample_Date, format = "%m/%d/%Y") 
weather.dep$Date <- as.Date(weather.dep$Date, format = "%m/%d/%Y")
weather.dep$VisitDate <- as.Date(weather.dep$sampleDate, format = "%m/%d/%Y")
weather.dep$Month <- as.numeric(format(weather.dep$sampleDate, "%m")) #extract sample month as numeric value
weather.dep$Year <- as.numeric(format(weather.dep$sampleDate, "%Y")) #extract year

unique(weather.dep$Site)

weather.WS32.plots <- subset(weather.dep, Site=="WS32" & (Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I" | Plot=="Q" |Plot=="R" |Plot=="P" | Plot=="K" |Plot=="L"| Plot=="J"| Plot=="M" |Plot=="N" | Plot=="O"))

weather.WS31.plots <- subset(weather.dep, Site=="WS31"& (Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I" | Plot=="K" |Plot=="L" |Plot=="M" |Plot=="N" | Plot=="O" | Plot=="P"))

weather.dep.ws <- rbind(weather.WS31.plots,weather.WS32.plots)

table(weather.WS32.plots$Plot)

#weather.dep.ws <- subset(weather.dep.ws, Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I")

### ---- weather for broader regional dataset (hemlock data) ----

weather.dep.hem <- subset(weather.dep, Site!="FOS" & Site!="6" & Site!="WS 6" & Site!="1" & Site!="12" & Site!="18" & Site!="36" & Site!="40" & Site!="7" & Site!="10"& Site!="WS 10" & Site!="WS 1"& Site!="X" & Site != "WS X / CMR"& Site != "WS X" & Site!="DF" & Site!="27" & Site!="21"& Site!="GM"& Site!="WS32" & Site!="WS31"& Site != "WS D" & Site != "WS 7"& Site != "WS 40" & Site != "WS 36" & Site != "WS 27"& Site!="WS 12" & Site!="WS 18"& Site!= "WS 1 " & Site!="WS 6" )

unique(weather.dep.hem$Site)
unique(weather.dep.hem$Plot)


Sample.site.names.string <- str_replace_all(string = weather.dep.hem$Site, c("BEAR" = "Bearneck Cove", 
                                                                             "BLACK" = "Blackwell", 
                                                                             "BPEN" = "Bearpen", 
                                                                             "BUCK" = "Buck Creek", 
                                                                             "BUNK" = "Long Bunk Trail",
                                                                             "CORRELL" = "Long Bunk Trail",
                                                                             "CHIMNEY" = "Chimney Tops", 
                                                                             "COLE" = "Cole Creek", 
                                                                             "CURTIS" = "Curtis Creek", 
                                                                             "DEEP" = "Deep Creek", 
                                                                             "FORGE" = "Forge Creek", 
                                                                             "HELTON" = "Mart Helton", 
                                                                             "HIGH" = "High Shoals", 
                                                                             "HURRICANE" = "Hurricane Creek Sassafras Ridge",
                                                                             "KEPHART" = "Kephart Prong", 
                                                                             "LONG" = "Long Creek", 
                                                                             "LORD" = "Lordamercy Cove", 
                                                                             "MADDRON" = "Maddron", 
                                                                             "MCKEE" = "McKee Branch", 
                                                                             "RAMSEY" = "Ramsey Cascade", 
                                                                             "SNOW" = "Snowbird Trail", 
                                                                             "SUGAR" = "Sugar Cove", 
                                                                             "SWALLOW" = "Swallow Creek", 
                                                                             "WOLF" = "Wolf Creek"))

# Replace old Site names with new full Site names in dat.Sample dataframe
weather.dep.hem$Site <- as.factor(Sample.site.names.string)
unique(weather.dep.hem$Site)

# calculate mean values for weather variables for hemlock data
dat.Sample.means.hem <- weather.dep.hem %>%
  group_by(Site, sampleDate) %>%
  summarise(meanAirTC = mean(measAirTempC), 
            meanVPDkpal = mean(calcVPDkpa_corrected_for_sky_codes))

# add mean values as variable to dat.Sample for hemlock data
weather.d.hem <- left_join(weather.dep.hem, dat.Sample.means.hem, 
                           by = c("Site", "sampleDate"))


### ---- Calculating weather means for FFE study (WS3132) dataset ---- 

# calculate mean values for weather variables for depletion sampling
weather.dep.means.ws <- weather.dep.ws %>%
  group_by(Site, sampleDate) %>%
  summarise(meanAirTC = mean(measAirTempC), 
            meanVPDkpal = mean(calcVPDkpa_corrected_for_sky_codes))

# add mean values as variable to dat.Sample
weather.d.ws <- left_join(weather.dep.ws, weather.dep.means.ws, 
                          by = c("Site", "sampleDate"))

#old sites

# calculate mean values for weather variables
weather.means.r <- weather.rob %>%
  group_by(Site, sampleDate) %>%
  summarise(meanAirTC = mean(temp, na.rm=T), 
            meanVPDkpal = mean(as.numeric(calcVPDkpa_corrected_for_sky_codes), na.rm=T))

# add mean values as variable to dat.Sample
weather.r <- left_join(weather.rob, weather.means.r, 
                       by = c("Site", "sampleDate")) 


check.r <-weather.r %>% group_by(Site,sampleDate) %>%
  summarise(n = n())

check.d.hem <-weather.d.hem %>% group_by(Site,sampleDate) %>%
  summarise(n = n())

check.d.ws <-weather.d.ws %>% group_by(Site,Year,Month) %>%
  summarise(n = n())

# For weather variables, we will be using:
## weather.r for the ws3132 robust data
## weather.d.hem for the depletion hemlock data
## weather.d.ws for the depletion ws3132 data

### ---- Site level data for specific weather and climate data ----

dat.PRECIP.long <- read.csv("NOAA AH Daily Precip Hemlock 31_32_2018_2023 LONG.csv")

dat.PRECIP.long$Date <- as.Date(dat.PRECIP.long$Date, format = "%d-%b-%y") #convert Date to correct date format

#convert precipiation measurement from inches to millimeter
dat.PRECIP.long$DailyPrecip <- dat.PRECIP.long$DailyPrecip*2.54*10

names(dat.PRECIP.long)[names(dat.PRECIP.long) == "Date"] <- "sampleDate"

### DEPLETION DATA

#look up 1 day precip for each Site by sample Date
precip.d.hem <- left_join(weather.d.hem, dat.PRECIP.long, 
                          by = c("Site", "sampleDate"))

names(precip.d.hem)[names(precip.d.hem) == "DailyPrecip"] <- "precip.1d"


## Calculate/create Precip.3d, Precip.5d, and Precip.7d covariates for dat.Sample.d dataframe
for (i in 1:nrow(precip.d.hem)){ #sites
  p.5 <- dat.PRECIP.long$DailyPrecip[dat.PRECIP.long$sampleDate==precip.d.hem$sampleDate[i]-4 & dat.PRECIP.long$Site==precip.d.hem$Site[i]] #value 5 days prior to sampling
  p.4 <- dat.PRECIP.long$DailyPrecip[dat.PRECIP.long$sampleDate==precip.d.hem$sampleDate[i]-3 & dat.PRECIP.long$Site==precip.d.hem$Site[i]] #value 4 days prior to sampling
  p.3 <- dat.PRECIP.long$DailyPrecip[dat.PRECIP.long$sampleDate==precip.d.hem$sampleDate[i]-2 & dat.PRECIP.long$Site==precip.d.hem$Site[i]] #value 3 days prior to sampling
  p.2 <- dat.PRECIP.long$DailyPrecip[dat.PRECIP.long$sampleDate==precip.d.hem$sampleDate[i]-1 & dat.PRECIP.long$Site==precip.d.hem$Site[i]] #value 2 days prior to sampling
  p.1 <- dat.PRECIP.long$DailyPrecip[dat.PRECIP.long$sampleDate==precip.d.hem$sampleDate[i] & dat.PRECIP.long$Site==precip.d.hem$Site[i]] #value day of sampling
  
  precip.d.hem$precip.5d[i] <- sum(p.1,p.2,p.3,p.4,p.5) #sum 5 day precip
  
}


## ws3231 dataset precipitation

# depletion sampling design
rg.12.d.ws <- read.csv("DailyPrecip_2020_2023.csv")
rg.12.d.ws$sampleDate <- mdy(rg.12.d.ws$Date) #convert Date to correct date format

precip.d.ws <- left_join(weather.d.ws, rg.12.d.ws, 
                         by = c("sampleDate"))

names(precip.d.ws)[names(precip.d.ws) == "Precip.Gauge.12"] <- "precip.1d"
## Calculate/create Precip.5d covariate for dat.Sample.d.ws dataframe

for (i in 1:nrow(precip.d.ws)){ #sites
  p.5 <- rg.12.d.ws$Precip.Gauge.12[rg.12.d.ws$sampleDate==precip.d.ws$sampleDate[i]-4] #value 5 days prior to sampling
  p.4 <- rg.12.d.ws$Precip.Gauge.12[rg.12.d.ws$sampleDate==precip.d.ws$sampleDate[i]-3] #value 4 days prior to sampling
  p.3 <- rg.12.d.ws$Precip.Gauge.12[rg.12.d.ws$sampleDate==precip.d.ws$sampleDate[i]-2] #value 3 days prior to sampling
  p.2 <- rg.12.d.ws$Precip.Gauge.12[rg.12.d.ws$sampleDate==precip.d.ws$sampleDate[i]-1] #value 2 days prior to sampling
  p.1 <- rg.12.d.ws$Precip.Gauge.12[rg.12.d.ws$sampleDate==precip.d.ws$sampleDate[i]] #value day of sampling
  
  precip.d.ws$precip.5d[i] <- sum(p.1,p.2,p.3,p.4,p.5) #sum 5 day precip
  
}
names(precip.d.ws)[names(precip.d.ws) == "Date.x"] <- "Date"


### Robust design portion of FFE data

#look up 1 day precip for each Site by sample Date

rg12.18.19 <- read.csv("Weather Data WS3132 FFE.csv") #weather for 2018 and 2019

rg12.20 <- subset(rg.12.d.ws, sampleDate < '2020-12-31')
names(rg12.20)[names(rg12.20) == "Day.of.year"] <- "DOY"
rg12.20 <- rg12.20[-4]

rg12.18.19$sampleDate <- mdy(rg12.18.19$Date) #convert Date to correct date format
names(rg12.18.19)[names(rg12.18.19) == "RG12_PRECIP_MM"] <- "Precip.Gauge.12"
rg12.1819 <- rg12.18.19[c(1:3,76,82)]
rg.12.r <- rbind(rg12.1819,rg12.20)

precip.r <- left_join(weather.r, rg.12.r, 
                      by = c("sampleDate"))

## Calculate/create Precip.5d covariate for precip.r dataframe

for (i in 1:nrow(precip.r)){ #sites
  p.5 <- rg.12.r$Precip.Gauge.12[rg.12.r$sampleDate==precip.r$sampleDate[i]-4] #value 5 days prior to sampling
  p.4 <- rg.12.r$Precip.Gauge.12[rg.12.r$sampleDate==precip.r$sampleDate[i]-3] #value 4 days prior to sampling
  p.3 <- rg.12.r$Precip.Gauge.12[rg.12.r$sampleDate==precip.r$sampleDate[i]-2] #value 3 days prior to sampling
  p.2 <- rg.12.r$Precip.Gauge.12[rg.12.r$sampleDate==precip.r$sampleDate[i]-1] #value 2 days prior to sampling
  p.1 <- rg.12.r$Precip.Gauge.12[rg.12.r$sampleDate==precip.r$sampleDate[i]] #value day of sampling
  
  precip.r$precip.5d[i] <- sum(p.1,p.2,p.3,p.4,p.5) #sum 5 day precip
  
}

names(precip.r)[names(precip.r) == "Precip.Gauge.12"] <- "precip.1d"
names(precip.r)[names(precip.r) == "Date.x"] <- "Date"

## Assign Vis scores to old data
#Assign vis score in depletion data of 25 to NA because 25 is not a possible value
weather.d.ws$GroundVis[weather.d.ws$GroundVis==25] <- NA
Vis_32 <- subset(weather.d.ws, Site=="WS32")
Vis_32 <- subset(Vis_32, Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D"| Plot== "E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I")

Vis.mean <- Vis_32 %>% 
  group_by(Site, Plot) %>%
  summarise(mean.GroundVis = mean(GroundVis, na.rm=T))

gvis.r <- left_join(precip.r, Vis.mean,by = c("Site", "Plot"))
names(gvis.r)[names(gvis.r) == "mean.GroundVis"] <- "GroundVis"


###### 

## some code to check the data
# check.d.2 <-dat.Sample.d %>% group_by(Site,sampleDate) %>%
#   summarise(n = n())

Visits.d.hem <- precip.d.hem %>%
  group_by(Site) %>% 
  distinct(sampleDate) %>%
  mutate(Visit = row_number(sampleDate))

plot.d.hem <- left_join(precip.d.hem,Visits.d.hem,by = c("Site","sampleDate"))
plot.d.hem <- plot.d.hem %>% relocate(Visit, .after = Date)


Visits.d.ws <- precip.d.ws %>%
  group_by(Site,Plot) %>% 
  distinct(VisitDate) %>%
  mutate(Visit = row_number(VisitDate))

plot.d.ws <-left_join(precip.d.ws,Visits.d.ws,by = c("Site","VisitDate","Plot"))
plot.d.ws <- plot.d.ws %>% relocate(Visit, .after = Date)

Visits.r <- gvis.r %>%
  group_by(Site) %>% 
  distinct(sampleDate) %>%
  mutate(Visit = row_number(sampleDate))

plot.r <-left_join(gvis.r,Visits.r,by = c("Site","sampleDate"))
plot.r <- plot.r %>% relocate(Visit, .after = Date)


# reorder dat.Sample dataframe 
plot.d.hem <- plot.d.hem %>% arrange(Site,Plot,Visit)

plot.d.ws <- plot.d.ws %>% arrange(Site,Plot,Visit)

plot.r <- plot.r %>% arrange(Site,Plot,Visit)

#Get unique site/plot combinations
site.plots.hem <- plot.d.hem[c("Site","Plot")] %>% 
  distinct(Site, Plot)

site.plots.d.ws <- plot.d.ws[c("Site","Plot")] %>% 
  distinct(Site, Plot)

site.plots.r <- plot.r[c("Site","Plot")] %>% 
  distinct(Site, Plot)

nPlots.d.hem <- nrow(site.plots.hem)

nPlots.d.ws <- nrow(site.plots.d.ws)

nPlots.r <- nrow(site.plots.r)

#Get number of visits for each site/plot
nVisits.d.hem <- plot.d.hem %>%
  group_by(Site,Plot) %>%
  summarize(nVisits=max(Visit))
nVisits.d.hem <- nVisits.d.hem$nVisits

nVisits.d.ws <- plot.d.ws %>%
  group_by(Site,Plot) %>%
  summarize(nVisits=max(Visit))
nVisits.d.ws <- nVisits.d.ws$nVisits

nVisits.r <- max(plot.r$Visit)

#Make year covariate/grouping variable
Year.r <- rep(1:3, each=9)
Year.d.ws <- c(rep(1,3),rep(2,3),rep(3,7))

#create covariate arrays

## for hemlock data  
Temp.d.hem <- array(dim=c(nPlots.d.hem,max(nVisits.d.hem)))

for(i in 1:nPlots.d.hem){
  for (v in 1:nVisits.d.hem[i]){ 
    Temp.d.hem[i,v] <- plot.d.hem$meanAirTC[plot.d.hem$Plot==site.plots.hem$Plot[i] & plot.d.hem$Site==site.plots.hem$Site[i] & plot.d.hem$Visit==v]
  }
}

# Vapor pressure deficit covariate Array
VPD.d.hem <- array(dim=c(nPlots.d.hem,max(nVisits.d.hem)))

for(i in 1:nPlots.d.hem){
  for (v in 1:nVisits.d.hem[i]){ 
    VPD.d.hem[i,v] <- plot.d.hem$meanVPDkpal[plot.d.hem$Plot==site.plots.hem$Plot[i] & plot.d.hem$Site==site.plots.hem$Site[i] & plot.d.hem$Visit==v]
  }
}

# Precipitation covariate Arrays
Rain1.d.1.hem <- array(dim=c(nPlots.d.hem,max(nVisits.d.hem)))

for(i in 1:nPlots.d.hem){
  for (v in 1:nVisits.d.hem[i]){ 
    Rain1.d.1.hem[i,v] <- plot.d.hem$precip.1d[plot.d.hem$Plot==site.plots.hem$Plot[i] & plot.d.hem$Site==site.plots.hem$Site[i] & plot.d.hem$Visit==v]
  }
}

Rain5.d.hem <- array(dim=c(nPlots.d.hem,max(nVisits.d.hem)))

for(i in 1:nPlots.d.hem){
  for (v in 1:nVisits.d.hem[i]){ 
    Rain5.d.hem[i,v] <- plot.d.hem$precip.5d[plot.d.hem$Plot==site.plots.hem$Plot[i] & plot.d.hem$Site==site.plots.hem$Site[i] & plot.d.hem$Visit==v]
  }
}



# Visibility covariate Array
Vis.d.hem <- array(dim=c(nPlots.d.hem,max(nVisits.d.hem)))

for(i in 1:nPlots.d.hem){
  for (v in 1:nVisits.d.hem[i]){ 
    Vis.d.hem[i,v] <- plot.d.hem$GroundVis[plot.d.hem$Plot==site.plots.hem$Plot[i] & plot.d.hem$Site==site.plots.hem$Site[i] & plot.d.hem$Visit==v]
  }
}

#Elevation covariate
elev.hem <- dat.Hemlock.plots.main[c(2,3,22)]
elev.hem <- elev.hem$DEM10m

######## covariates for FFE project ######
# temperature - do this one like the rain plot.
Temp.d.ws <- array(dim=c(nPlots.d.ws,max(nVisits.d.ws)))

for(i in 1:nPlots.d.ws){
  for (v in 1:nVisits.d.ws[i]){ 
    Temp.d.ws[i,v] <- plot.d.ws$meanAirTC[plot.d.ws$Plot==site.plots.d.ws$Plot[i] & plot.d.ws$Site==site.plots.d.ws$Site[i] & plot.d.ws$Visit==v]
  }
}

# Vapor pressure deficit 
VPD.d.ws <- array(dim=c(nPlots.d.ws,max(nVisits.d.ws)))

for(i in 1:nPlots.d.ws){
  for (v in 1:nVisits.d.ws[i]){ 
    VPD.d.ws[i,v] <- plot.d.ws$meanVPDkpal[plot.d.ws$Plot==site.plots.d.ws$Plot[i] & plot.d.ws$Site==site.plots.d.ws$Site[i] & plot.d.ws$Visit==v]
  }
}

# Precipitation 
Rain1.d.ws <- array(dim=c(nPlots.d.ws,max(nVisits.d.ws)))

for(i in 1:nPlots.d.ws){
  for (v in 1:nVisits.d.ws[i]){ 
    Rain1.d.ws[i,v] <- plot.d.ws$precip.1d[plot.d.ws$Plot==site.plots.d.ws$Plot[i] & plot.d.ws$Site==site.plots.d.ws$Site[i] & plot.d.ws$Visit==v]
  }
}


Rain5.d.ws <- array(dim=c(nPlots.d.ws,max(nVisits.d.ws)))

for(i in 1:nPlots.d.ws){
  for (v in 1:nVisits.d.ws[i]){ 
    Rain5.d.ws[i,v] <- plot.d.ws$precip.5d[plot.d.ws$Plot==site.plots.d.ws$Plot[i] & plot.d.ws$Site==site.plots.d.ws$Site[i] & plot.d.ws$Visit==v]
  }
}


# Visibility 
Vis.d.ws <- array(dim=c(nPlots.d.ws,max(nVisits.d.ws)))

for(i in 1:nPlots.d.ws){
  for (v in 1:nVisits.d.ws[i]){ 
    Vis.d.ws[i,v] <- plot.d.ws$GroundVis[plot.d.ws$Plot==site.plots.d.ws$Plot[i] & plot.d.ws$Site==site.plots.d.ws$Site[i] & plot.d.ws$Visit==v]
  }
}

#Elevation covariate
elev.d.ws <- dat.WS31_32.plots[c(2,3,22)]
elev.d.ws <- elev.d.ws$DEM10m

####### covariates for robust sampling design FFE (WS3132) data set #####

Temp.r <- array(dim=c(nPlots.r,max(nVisits.r)))

for(i in 1:nPlots.r){
  for (v in 1:nVisits.r){ 
    Temp.r[i,v] <- plot.r$meanAirTC[plot.r$Plot==site.plots.r$Plot[i] & plot.r$Site==site.plots.r$Site[i] & plot.r$Visit==v]
  }
}

# Vapor pressure deficit covariate Array
VPD.r <- array(dim=c(nPlots.r,max(nVisits.r)))

for(i in 1:nPlots.r){
  for (v in 1:nVisits.r){ 
    VPD.r[i,v] <- plot.r$meanVPDkpal[plot.r$Plot==site.plots.r$Plot[i] & plot.r$Site==site.plots.r$Site[i] & plot.r$Visit==v]
  }
}

# Precipitation covariate Arrays
Rain1.r <- array(dim=c(nPlots.r,max(nVisits.r)))

for(i in 1:nPlots.r){
  for (v in 1:nVisits.r){ 
    Rain1.r[i,v] <- plot.r$precip.1d[plot.r$Plot==site.plots.r$Plot[i] & plot.r$Site==site.plots.r$Site[i] & plot.r$Visit==v]
  }
}

Rain5.r <- array(dim=c(nPlots.r,max(nVisits.r)))

for(i in 1:nPlots.r){
  for (v in 1:nVisits.r){ 
    Rain5.r[i,v] <- plot.r$precip.5d[plot.r$Plot==site.plots.r$Plot[i] & plot.r$Site==site.plots.r$Site[i] & plot.r$Visit==v]
  }
}

# Visibility covariate Array - we don't have ground visibility for the robust design model
# averaging of the ground visibility for all the sites. 
Vis.r <- array(dim=c(nPlots.r,max(nVisits.r))) # will need to leave out ground vis for WS31

for(i in 1:nPlots.r){
  for (v in 1:nVisits.r){ 
    Vis.r[i,v] <- plot.r$GroundVis[plot.r$Plot==site.plots.r$Plot[i] & plot.r$Site==site.plots.r$Site[i] & plot.r$Visit==v]
  }
}

# Pulling elevation data for model for robus sampling
elev.r <- dat.WS31_32.plots.r[c(2,3,22)]
elev.r <- elev.r$DEM10m

#save covs
# saveRDS(Temp.r,"Temp.r.3.rds")
# saveRDS(VPD.r,"VPD.r.3.rds")
# saveRDS(Rain1.r,"Rain1.r.3.rds")
# saveRDS(Rain5.r,"Rain5.r.3.rds")
# saveRDS(Vis.r,"Vis.r.3.rds")


#Standardize covariates across all 3 data sets
Temp.s.hem <- ((Temp.d.hem - mean(c(as.vector(Temp.d.ws),as.vector(Temp.d.hem),as.vector(Temp.r)),na.rm = TRUE))/sd(c(as.vector(Temp.d.ws),as.vector(Temp.d.hem),as.vector(Temp.r)),na.rm = TRUE))

VPD.s.hem <- ((VPD.d.hem - mean(c(as.vector(VPD.d.ws),as.vector(VPD.d.hem),as.vector(VPD.r)),na.rm = TRUE))/sd(c(as.vector(VPD.d.ws),as.vector(VPD.d.hem),as.vector(VPD.r)),na.rm = TRUE))

Rain1.s.hem <- ((Rain1.d.1.hem - mean(c(as.vector(Rain1.d.ws),as.vector(Rain1.d.1.hem),as.vector(Rain1.r)),na.rm = TRUE))/sd(c(as.vector(Rain1.d.ws),as.vector(Rain1.d.1.hem),as.vector(Rain1.r)),na.rm = TRUE))

Rain5.s.hem <- ((Rain5.d.hem - mean(c(as.vector(Rain5.d.ws),as.vector(Rain5.d.hem),as.vector(Rain5.r)),na.rm = TRUE))/sd(c(as.vector(Rain5.d.ws),as.vector(Rain5.d.hem),as.vector(Rain5.r)),na.rm = TRUE))

Vis.s.hem <- ((Vis.d.hem - mean(c(as.vector(Vis.d.ws),as.vector(Vis.d.hem),as.vector(Vis.r)),na.rm = TRUE))/sd(c(as.vector(Vis.d.ws),as.vector(Vis.d.hem),as.vector(Vis.r)),na.rm = TRUE))

elev.s.hem<- ((elev.hem - mean(c(as.vector(elev.d.ws),as.vector(elev.hem),as.vector(elev.r)),na.rm = TRUE))/sd(c(as.vector(elev.d.ws),as.vector(elev.hem),as.vector(elev.r)),na.rm = TRUE))

Temp.s.ws <- ((Temp.d.ws - mean(c(as.vector(Temp.d.ws),as.vector(Temp.d.hem),as.vector(Temp.r)),na.rm = TRUE))/sd(c(as.vector(Temp.d.ws),as.vector(Temp.d.hem),as.vector(Temp.r)),na.rm = TRUE))

VPD.s.ws <- ((VPD.d.ws - mean(c(as.vector(VPD.d.ws),as.vector(VPD.d.hem),as.vector(VPD.r)),na.rm = TRUE))/sd(c(as.vector(VPD.d.ws),as.vector(VPD.d.hem),as.vector(VPD.r)),na.rm = TRUE))

Rain1.s.ws <- ((Rain1.d.ws - mean(c(as.vector(Rain1.d.ws),as.vector(Rain1.d.1.hem),as.vector(Rain1.r)),na.rm = TRUE))/sd(c(as.vector(Rain1.d.ws),as.vector(Rain1.d.1.hem),as.vector(Rain1.r)),na.rm = TRUE))

Rain5.s.ws <- ((Rain5.d.ws - mean(c(as.vector(Rain5.d.ws),as.vector(Rain5.d.hem),as.vector(Rain5.r)),na.rm = TRUE))/sd(c(as.vector(Rain5.d.ws),as.vector(Rain5.d.hem),as.vector(Rain5.r)),na.rm = TRUE))

Vis.s.ws <- ((Vis.d.ws - mean(c(as.vector(Vis.d.ws),as.vector(Vis.d.hem),as.vector(Vis.r)),na.rm = TRUE))/sd(c(as.vector(Vis.d.ws),as.vector(Vis.d.hem),as.vector(Vis.r)),na.rm = TRUE))

elev.s.ws <- ((elev.d.ws - mean(c(as.vector(elev.d.ws),as.vector(elev.hem),as.vector(elev.r)),na.rm = TRUE))/sd(c(as.vector(elev.d.ws),as.vector(elev.hem),as.vector(elev.r)),na.rm = TRUE))


Temp.s.r <- ((Temp.r - mean(c(as.vector(Temp.d.ws),as.vector(Temp.d.hem),as.vector(Temp.r)),na.rm = TRUE))/sd(c(as.vector(Temp.d.ws),as.vector(Temp.d.hem),as.vector(Temp.r)),na.rm = TRUE))

VPD.s.r <- ((VPD.r - mean(c(as.vector(VPD.d.ws),as.vector(VPD.d.hem),as.vector(VPD.r)),na.rm = TRUE))/sd(c(as.vector(VPD.d.ws),as.vector(VPD.d.hem),as.vector(VPD.r)),na.rm = TRUE))

Rain1.s.r <- ((Rain1.r - mean(c(as.vector(Rain1.d.ws),as.vector(Rain1.d.1.hem),as.vector(Rain1.r)),na.rm = TRUE))/sd(c(as.vector(Rain1.d.ws),as.vector(Rain1.d.1.hem),as.vector(Rain1.r)),na.rm = TRUE))

Rain5.s.r <- ((Rain5.r - mean(c(as.vector(Rain5.d.ws),as.vector(Rain5.d.hem),as.vector(Rain5.r)),na.rm = TRUE))/sd(c(as.vector(Rain5.d.ws),as.vector(Rain5.d.hem),as.vector(Rain5.r)),na.rm = TRUE))

Vis.s.r <- ((Vis.r - mean(c(as.vector(Vis.d.ws),as.vector(Vis.d.hem),as.vector(Vis.r)),na.rm = TRUE))/sd(c(as.vector(Vis.d.ws),as.vector(Vis.d.hem),as.vector(Vis.r)),na.rm = TRUE))

elev.s.r <- ((elev.r - mean(c(as.vector(elev.d.ws),as.vector(elev.hem),as.vector(elev.r)),na.rm = TRUE))/sd(c(as.vector(elev.d.ws),as.vector(elev.hem),as.vector(elev.r)),na.rm = TRUE))

#save standardized covs
# saveRDS(Temp.r,"Temp.r.3.s.rds")
# saveRDS(VPD.r,"VPD.r.H.3.rds")
# saveRDS(Rain1.r,"Rain1.r.3.s.rds")
# saveRDS(Rain5.r,"Rain5.r.3.s.rds")
# saveRDS(Vis.r,"Vis.r.3.s.rds")


### ---- Inputting salamander capture record data ----

#### Summarize terrestrial salamander captures for a sample
# import master terrestrial salamanders database
dat.ALL.Salamanders <- read.csv("2010_to_2023_Capture_Records_PrimaryQAQC_8MAR26.csv")

dat.ALL.Salamanders$Plot <- gsub("31","",dat.ALL.Salamanders$Plot)
dat.ALL.Salamanders$Plot <- gsub("32","",dat.ALL.Salamanders$Plot)

dat.ALL.Salamanders$Date <- as.Date(dat.ALL.Salamanders$Date, format = "%m/%d/%Y") #convert Date to correct date format
dat.ALL.Salamanders$sampleDate <- as.Date(dat.ALL.Salamanders$Sample_Date, format = "%m/%d/%Y") #convert SampleDate to correct date format
dat.ALL.Salamanders$Year <- as.numeric(format(dat.ALL.Salamanders$sampleDate, "%Y")) #extract year



# subset data to Hemlock project salamanders
unique(dat.ALL.Salamanders$Site)
dat.Hemlock.salamanders <- subset(dat.ALL.Salamanders, MainProject=="Hemlock"&Site!="WS32")
unique(dat.Hemlock.salamanders$Site)

check.hem <-dat.Hemlock.salamanders %>% group_by(Site,sampleDate) %>%
  summarise(n = n())

# Replace old Site names with new full Site names in dat.Sample dataframe
salamander.site.names.string <- str_replace_all(string = dat.Hemlock.salamanders$Site, c("BEAR" = "Bearneck Cove", 
                                                                                         "BLACK" = "Blackwell", 
                                                                                         "BPEN" = "Bearpen", 
                                                                                         "BUCK" = "Buck Creek", 
                                                                                         "BUNK" = "Long Bunk Trail",
                                                                                         "CORRELL" = "Long Bunk Trail",
                                                                                         "CHIMNEY" = "Chimney Tops", 
                                                                                         "COLE" = "Cole Creek", 
                                                                                         "CURTIS" = "Curtis Creek", 
                                                                                         "DEEP" = "Deep Creek", 
                                                                                         "FORGE" = "Forge Creek", 
                                                                                         "HELTON" = "Mart Helton", 
                                                                                         "HIGH" = "High Shoals", 
                                                                                         "HURRICANE" = "Hurricane Creek Sassafras Ridge", 
                                                                                         "KEPHART" = "Kephart Prong", 
                                                                                         "LONG" = "Long Creek", 
                                                                                         "LORD" = "Lordamercy Cove", 
                                                                                         "MADDRON" = "Maddron", 
                                                                                         "MCKEE" = "McKee Branch", 
                                                                                         "RAMSEY" = "Ramsey Cascade", 
                                                                                         "SNOW" = "Snowbird Trail", 
                                                                                         "SUGAR" = "Sugar Cove", 
                                                                                         "SWALLOW" = "Swallow Creek", 
                                                                                         "WOLF" = "Wolf Creek"))

dat.Hemlock.salamanders$Site <- as.factor(salamander.site.names.string)

# adjust all Plethodon species names to common term to count
unique(dat.Hemlock.salamanders$Species)
library(stringr)
salamander.names.string <- str_replace_all(string = dat.Hemlock.salamanders$Species, 
                                           c("Pleth" = "Pleth", 
                                             "Psher" = "Pleth", 
                                             "Phybr" = "Pleth", 
                                             "Pteya" = "Pleth", 
                                             "Pserr" = "Pleth",
                                             "Pjord" = "Pleth",
                                             "Pchat" = "Pleth", 
                                             "Pmetc" = "Pleth", 
                                             "Pcine" = "Pleth"))

dat.Hemlock.salamanders$Species <- as.factor(salamander.names.string)


# Expand the plot level data for each of the four passes ## for each plot at each site
expand.d.hem <- plot.d.hem %>%
  group_by(Site, Plot, Date) %>%
  expand(Pass = 1:4)

# Expand the dat.Sample for each of the four passes ## for each of the four age classes
expand.d.hem.age <- expand.d.hem %>%
  group_by(Site, Plot, Date,Pass) %>%
  expand(AgeClass = c("H","J","SA","A"))

## This code combines the plot level data with each pass and each age class
plot.d.hem1 <- left_join(expand.d.hem, plot.d.hem, by = c("Site", "Plot", "Date"))

plot.d.hem.age <- left_join(expand.d.hem.age, plot.d.hem1, by = c("Site", "Plot", "Date", "Pass"))


## count every Plethodon "Pleth" for every Plot by Site and Date
dat.Hemlock.Pleth <- subset(dat.Hemlock.salamanders, Species == "Pleth") # subset dat.Hemlock.salamanders to only "Pleth"


### correcting size class based on SVL
SizeOrder <- c("H","J","SA","A")
nSal <- nrow(dat.Hemlock.Pleth)
dat.Hemlock.Pleth$AgeClass <- dat.Hemlock.Pleth$SizeClass
dat.Hemlock.Pleth$SVL[is.na(dat.Hemlock.Pleth$SVL)] <- 0

for(j in 1:nSal) {
  dat.Hemlock.Pleth$AgeClass[j] <- ifelse(dat.Hemlock.Pleth$SVL[j] >= '1' & dat.Hemlock.Pleth$SVL[j] <= '30', 'H',
                                          ifelse(dat.Hemlock.Pleth$SVL[j] >= '31' & dat.Hemlock.Pleth$SVL[j] <= '45', "J",
                                                 ifelse(dat.Hemlock.Pleth$SVL[j] >= '46'& dat.Hemlock.Pleth$SVL[j] <= '60', "SA",
                                                        ifelse(dat.Hemlock.Pleth$SVL[j] >= '61', "A", dat.Hemlock.Pleth$SizeClass[j]))))
  
}


dat.Hemlock.Pleth$AgeClass <- factor(dat.Hemlock.Pleth$AgeClass, levels = SizeOrder)

str(dat.Hemlock.Pleth)


## getting plethodon count data for the hemlock project
hem.Pleth.count <- dat.Hemlock.Pleth %>%
  group_by(Site, Plot, Date, Pass) %>%
  summarise(n.all.Pleth = n())
hem.Pleth.count$Pass <- as.integer(hem.Pleth.count$Pass)

hem.Pleth.count.age <- dat.Hemlock.Pleth %>%
  group_by(Site, Plot, Date, Pass,AgeClass) %>%
  summarise(n.all.Pleth = n())
hem.Pleth.count.age$Pass <- as.integer(hem.Pleth.count.age$Pass)

#combines the salamander counts with the plot level data
hem.Pleth.count.2d <- left_join(plot.d.hem1 %>% 
                                  dplyr::select(Site, Date, Plot, Pass,Visit), hem.Pleth.count , 
                                by = c("Site", "Plot", "Date", "Pass")) %>%
  replace(is.na(.), 0)

#### NEW
hem.Pleth.count.2d.age <- left_join(plot.d.hem.age %>% 
                                      dplyr::select(Site, Date, Plot, Pass,Visit, AgeClass), hem.Pleth.count.age , 
                                    by = c("Site", "Plot", "Date", "Pass","AgeClass")) %>%
  replace(is.na(.), 0) 

str(hem.Pleth.count.2d.age) 


#To check that all salamanders match with sample level data
hem.Pleth.count.2d$Site2 <- as.character(hem.Pleth.count.2d$Site)

hem.Pleth.count.2d$check <- NA
for (i in 1:nrow(hem.Pleth.count.2d)) {
  
  hem.Pleth.count.2d$check[i] <- paste0(hem.Pleth.count.2d[i,6],hem.Pleth.count.2d[i,2],hem.Pleth.count.2d[i,3])  
}

hem.Pleth.count.2d$check <- NA
for (i in 1:nrow(hem.Pleth.count.2d)) {
  
  hem.Pleth.count.2d$check[i] <- paste0(hem.Pleth.count.2d[i,1],hem.Pleth.count.2d[i,3],hem.Pleth.count.2d[i,2])  
}

hem.Pleth.count.2d$check2 <- hem.Pleth.count.2d$check %in% hem.Pleth.count.2d$check

nPass <- 4 # number of removal passes
nClass <- 4 # number of age classes

y.d.h <- array(dim=c(nPlots.d.hem,nPass,max(nVisits.d.hem), nClass)) 
for(i in 1:nPlots.d.hem){
  for (p in 1:nPass) {
    for (v in 1:nVisits.d.hem[i]){ 
      for(a in 1:nClass) {
        y.d.h[i,p,v,a] <- hem.Pleth.count.2d.age$n.all.Pleth[hem.Pleth.count.2d.age$Plot==site.plots.hem$Plot[i] & hem.Pleth.count.2d.age$Site==site.plots.hem$Site[i] & hem.Pleth.count.2d.age$Pass==p & hem.Pleth.count.2d.age$Visit==v & hem.Pleth.count.2d.age$AgeClass==SizeOrder[a]] # a would require age class to be 1 through 4 (like actual numbers)
      }
    }
  }
}

head(y.d.h)
# checking to make sure y.d has the right numbers
sum(hem.Pleth.count.2d.age$n.all.Pleth[which(hem.Pleth.count.2d.age$AgeClass=='SA')]) # will need to figure out how to sum size class
sum(y.d.h[,,,3],na.rm = TRUE)

# Make site grouping variable to use for site random effect
Site.hem <- as.integer(as.factor(site.plots.hem$Site))

# Sort Hemlock Plots and remove duplicates to match survey level data
dat.Hemlock.plots <- merge(site.plots.hem, dat.Hemlock.plots.main, by=c("Site", "Plot"))

#read in all Maerz Lab terrestrial salamander study sites master file
dat.ALLLAB.sites <- read.csv("Maerz_Lab_Salamander_Study_Sites.csv")
dat.sites <- read.csv("Maerz_Lab_Salamander_Study_Sites.csv")

dat.Hemlock.plots <- left_join(dat.Hemlock.plots, dat.ALLLAB.sites %>% dplyr::select(Site, DaymetMDVPD.Apr.Oct.2011.2020),by = "Site")

VPD.daymet.d.hem <- dat.Hemlock.plots$DaymetMDVPD.Apr.Oct.2011.2020.x

dist.stream.d.hem <- dat.Hemlock.plots$dist.stream.m

####################################

# import master terrestrial salamanders database
dat.ALL.Salamanders <- read.csv("2010_to_2023_Capture_Records_PrimaryQAQC_8MAR26.csv")

dat.ALL.Salamanders$Plot <- gsub("31","",dat.ALL.Salamanders$Plot)
dat.ALL.Salamanders$Plot <- gsub("32","",dat.ALL.Salamanders$Plot)

dat.ALL.Salamanders$Date <- as.Date(dat.ALL.Salamanders$Date, format = "%m/%d/%Y") #convert Date to correct date format
dat.ALL.Salamanders$sampleDate <- as.Date(dat.ALL.Salamanders$Sample_Date, format = "%m/%d/%Y") #convert SampleDate to correct date format
dat.ALL.Salamanders$Year <- as.numeric(format(dat.ALL.Salamanders$sampleDate, "%Y")) #extract year



# subset data to 31/32 depletion salamanders
unique(dat.ALL.Salamanders$Site)
dat.salamanders.d.ws <- subset(dat.ALL.Salamanders, Site=="WS31"|Site=="WS32")

sal.WS32.plots <- subset(dat.salamanders.d.ws, Site=="WS32" & (Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I" | Plot=="J"|Plot=="K" |Plot=="L"|Plot=="M" |Plot=="N" | Plot=="O"|Plot=="P"| Plot=="Q" |Plot=="R"))

sal.WS31.plots <- subset(dat.salamanders.d.ws, Site=="WS31"& (Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I" | Plot=="K" |Plot=="L" |Plot=="M" |Plot=="N" | Plot=="O" | Plot=="P"))

dat.salamanders.d.ws <- rbind(sal.WS31.plots,sal.WS32.plots)

dat.salamanders.d.ws <- subset(dat.salamanders.d.ws, Year>2020)
unique(dat.salamanders.d.ws$Site)
unique(dat.salamanders.d.ws$Plot)
unique(dat.salamanders.d.ws$Year)

check.sal.d.ws <-dat.salamanders.d.ws %>% group_by(Site,sampleDate) %>%
  summarise(n = n())


# adjust all Plethodon species names to common term to count
unique(dat.salamanders.d.ws$Species)
library(stringr)

# "Psher" = "Pleth",
# "Pserr" = "Pleth",
# "Pjord" = "Pleth",
# "Pchat" = "Pleth", 
# "Pmetc" = "Pleth", 
# "Pcine" = "Pleth"

salamander.names.string <- str_replace_all(string = dat.salamanders.d.ws$Species, 
                                           c("Pleth" = "Pleth", 
                                             "Phybr" = "Pleth", 
                                             "Psher" = "Pleth",
                                             "Pteya" = "Pleth"))

dat.salamanders.d.ws$Species <- as.factor(salamander.names.string)


# Expand the dat.Sample for each of the four passes
expand.d.ws <- plot.d.ws %>%
  group_by(Site, Plot, Date) %>%
  expand(Pass = 1:4)

plot.d.ws1 <- left_join(expand.d.ws, plot.d.ws, by = c("Site", "Plot", "Date"))

expand.d.ws.age <- expand.d.ws %>%
  group_by(Site, Plot, Date,Pass) %>%
  expand(AgeClass = c("H","J","SA","A"))

plot.d.ws.age <- left_join(expand.d.ws.age, plot.d.ws1, by = c("Site", "Plot", "Date", "Pass"))




## count every Plethodon "Pleth" for every Plot by Site and Date
dat.salamanders.d.ws.Pleth <- subset(dat.salamanders.d.ws, Species == "Pleth") # subset dat.Hemlock.salamander to only "Pleth"

nSal <- nrow(dat.salamanders.d.ws.Pleth)
dat.salamanders.d.ws.Pleth$AgeClass <- dat.salamanders.d.ws.Pleth$SizeClass
dat.salamanders.d.ws.Pleth$SVL[is.na(dat.salamanders.d.ws.Pleth$SVL)] <- 0

for(j in 1:nSal) {
  dat.salamanders.d.ws.Pleth$AgeClass[j] <- ifelse(dat.salamanders.d.ws.Pleth$SVL[j] >= '1' & dat.salamanders.d.ws.Pleth$SVL[j] <= '30', 'H',
                                                   ifelse(dat.salamanders.d.ws.Pleth$SVL[j] >= '31' & dat.salamanders.d.ws.Pleth$SVL[j] <= '45', "J",
                                                          ifelse(dat.salamanders.d.ws.Pleth$SVL[j] >= '46'& dat.salamanders.d.ws.Pleth$SVL[j] <= '60', "SA",
                                                                 ifelse(dat.salamanders.d.ws.Pleth$SVL[j] >= '61', "A", dat.salamanders.d.ws.Pleth$SizeClass[j]))))
  
}


dat.salamanders.d.ws.Pleth$AgeClass <- factor(dat.salamanders.d.ws.Pleth$AgeClass, levels = SizeOrder)

str(dat.salamanders.d.ws.Pleth)


ws.d.Pleth.count <- dat.salamanders.d.ws.Pleth %>%
  group_by(Site, Plot, Date, Pass) %>%
  summarise(n.all.Pleth = n())
ws.d.Pleth.count$Pass <- as.integer(ws.d.Pleth.count$Pass)

ws.d.Pleth.count.age <- dat.salamanders.d.ws.Pleth %>%
  group_by(Site, Plot, Date, Pass, AgeClass) %>%
  summarise(n.all.Pleth = n())
ws.d.Pleth.count.age$Pass <- as.integer(ws.d.Pleth.count.age$Pass)


# add Pleth counts to dat.Sample.d.ws

ws.Pleth.count.2d <- left_join(plot.d.ws1 %>% 
                                 dplyr::select(Site, Date, Plot, Pass, Visit), ws.d.Pleth.count , 
                               by = c("Site", "Plot", "Date", "Pass")) %>% replace(is.na(.), 0)

ws.Pleth.count.2d.age <- left_join(plot.d.ws.age %>% 
                                     dplyr::select(Site, Date, Plot, Pass,Visit, AgeClass), ws.d.Pleth.count.age, 
                                   by = c("Site", "Plot", "Date", "Pass","AgeClass")) %>%
  replace(is.na(.), 0)


#To check that all salamanders match with sample level data
ws.d.Pleth.count$Site2 <- as.character(ws.d.Pleth.count$Site)

ws.d.Pleth.count$check <- NA
for (i in 1:nrow(ws.d.Pleth.count)) {
  
  ws.d.Pleth.count$check[i] <- paste0(ws.d.Pleth.count[i,6],ws.d.Pleth.count[i,2],ws.d.Pleth.count[i,3])  
}

ws.Pleth.count.2d$check <- NA
for (i in 1:nrow(ws.Pleth.count.2d)) {
  
  ws.Pleth.count.2d$check[i] <- paste0(ws.Pleth.count.2d[i,1],ws.Pleth.count.2d[i,3],ws.Pleth.count.2d[i,2])  
}

ws.d.Pleth.count$check2 <- ws.d.Pleth.count$check %in% ws.Pleth.count.2d$check

nPass <- 4    # number of removal passes
nClass <- length(SizeOrder)   # number of size classes

# create capture data array

y.d.ws <- array(dim=c(nPlots.d.ws,nPass,max(nVisits.d.ws), nClass))
for(i in 1:nPlots.d.ws){
  for (p in 1:nPass) {
    for (v in 1:nVisits.d.ws[i]){ 
      for(a in 1:nClass) {
        y.d.ws[i,p,v,a] <- ws.Pleth.count.2d.age$n.all.Pleth[ws.Pleth.count.2d.age$Plot==site.plots.d.ws$Plot[i] & ws.Pleth.count.2d.age$Site==site.plots.d.ws$Site[i] & ws.Pleth.count.2d.age$Pass==p & ws.Pleth.count.2d.age$Visit==v & ws.Pleth.count.2d.age$AgeClass==SizeOrder[a]]
      }
    }
  }
}

## Checking to see if sums are the same
sum(ws.Pleth.count.2d.age$n.all.Pleth[which(ws.Pleth.count.2d.age$AgeClass=='SA')])
sum(y.d.ws[,,,3],na.rm = TRUE)

## Checking to see if counts are ending up in the right place
head(y.d.ws,2)
# 1 hatching, on visit 2 at pass 1, plot 2 (see below)
site.plots.d.ws$Site[2] #WS31
site.plots.d.ws$Plot[2] #B
#y.d.ws[plot,pass,visit,class]

y.d.ws[1,1,1,4]

y.d.ws[1,2,1,2]

# Make site grouping vaiariable 
Site.d.ws <- as.integer(as.factor(site.plots.d.ws$Site))

dat.WS31_32.plots.d.ws <- dat.WS31_32.plots


####################################

# subset data to WS31/32 OG project salamanders
unique(dat.ALL.Salamanders$Site)
dat.WS31_32.salamanders <- subset(dat.ALL.Salamanders, Site=="WS31"|Site=="WS32")
dat.WS31_32.salamanders <- subset(dat.WS31_32.salamanders, Year < 2021)
unique(dat.WS31_32.salamanders$Site)
unique(dat.WS31_32.salamanders$Plot)
unique(dat.WS31_32.salamanders$sampleDate)


# adjust all Plethodon species names to common term to count
unique(dat.WS31_32.salamanders$Species)
library(stringr)
salamander.names.string.2 <- str_replace_all(string = dat.WS31_32.salamanders$Species, 
                                             c("Pleth" = "Pleth"))

dat.WS31_32.salamanders$Species <- as.factor(salamander.names.string.2)

## count every Plethodon "Pleth" for every Plot by Site and Date
dat.WS31_32.Pleth <- subset(dat.WS31_32.salamanders, Species == "Pleth") # subset to only "Pleth"

#expand.r <- plot.d.r %>%
#  group_by(Site, Plot, Date) %>%
#  expand(Pass = 1:4)

#plot.r1 <- left_join(expand.d.ws, plot.d.ws, by = c("Site", "Plot", "Date"))

expand.r.age <- plot.r %>%
  group_by(Site, Plot, Date) %>%
  expand(AgeClass = c("H","J","SA","A"))

plot.r.age <- left_join(expand.r.age, plot.r, by = c("Site", "Plot", "Date"))

nSal <- nrow(dat.WS31_32.Pleth)
dat.WS31_32.Pleth$AgeClass <- dat.WS31_32.Pleth$SizeClass
dat.WS31_32.Pleth$SVL[is.na(dat.WS31_32.Pleth$SVL)] <- 0

for(j in 1:nSal) {
  dat.WS31_32.Pleth$AgeClass[j] <- ifelse(dat.WS31_32.Pleth$SVL[j] >= '1' & dat.WS31_32.Pleth$SVL[j] <= '30', 'H',
                                          ifelse(dat.WS31_32.Pleth$SVL[j] >= '31' & dat.WS31_32.Pleth$SVL[j] <= '45', "J",
                                                 ifelse(dat.WS31_32.Pleth$SVL[j] >= '46'& dat.WS31_32.Pleth$SVL[j] <= '60', "SA",
                                                        ifelse(dat.WS31_32.Pleth$SVL[j] >= '61', "A", dat.WS31_32.Pleth$SizeClass[j]))))
  
}


dat.WS31_32.Pleth$AgeClass <- factor(dat.WS31_32.Pleth$AgeClass, levels = SizeOrder)

str(dat.WS31_32.Pleth)


### Getting errors with ageclass stuff.

all.Pleth.count.2 <- dat.WS31_32.Pleth %>%
  group_by(Site, Plot, sampleDate) %>%
  summarise(n.all.Pleth = n())



dat.Sample.2r <- left_join(plot.r %>% 
                             dplyr::select(Site, sampleDate, Plot, Visit), all.Pleth.count.2 , 
                           by = c("Site", "Plot", "sampleDate")) %>% replace(is.na(.), 0)


all.Pleth.count.2.age <- dat.WS31_32.Pleth %>%
  group_by(Site, Plot, sampleDate, AgeClass) %>%
  summarise(n.all.Pleth = n())

dat.Sample.2r.age <- left_join(plot.r.age %>% 
                                 dplyr::select(Site, sampleDate, Plot, Visit, AgeClass), all.Pleth.count.2.age, 
                               by = c("Site", "Plot", "sampleDate", "AgeClass")) %>%
  replace(is.na(.), 0)

head(dat.Sample.2r.age)


#To check that all salamanders match with sample level data
all.Pleth.count.2$Site2 <- as.character(all.Pleth.count.2$Site)

all.Pleth.count.2$check <- NA
for (i in 1:nrow(all.Pleth.count.2)) {
  
  all.Pleth.count.2$check[i] <- paste0(all.Pleth.count.2[i,5],all.Pleth.count.2[i,2],all.Pleth.count.2[i,3])  
}

dat.Sample.2r$check <- NA
for (i in 1:nrow(dat.Sample.2r)) {
  
  dat.Sample.2r$check[i] <- paste0(dat.Sample.2r[i,1],dat.Sample.2r[i,3],as.numeric(dat.Sample.2r[i,2]))  
}

all.Pleth.count.2$check2 <- all.Pleth.count.2$check %in% dat.Sample.2r$check


y.r <- array(dim=c(nPlots.r,nVisits.r,nClass))
for(i in 1:nPlots.r){
  for (v in 1:nVisits.r){ 
    for(a in 1:nClass){
      y.r[i,v,a] <- dat.Sample.2r.age$n.all.Pleth[dat.Sample.2r.age$Plot==site.plots.r$Plot[i] & dat.Sample.2r.age$Site==site.plots.r$Site[i] & dat.Sample.2r.age$Visit==v & dat.Sample.2r.age$AgeClass==SizeOrder[a]]
    }
  }
}

# derived value for initials - ROBUST - ##
yrowmax1 <- apply(y.r[,1:9,],c(1,3),max) #year 1 maximum count to give model a starting point
yrowmax2 <- apply(y.r[,10:18,],c(1,3),max) #year 2 max
yrowmax3 <- apply(y.r[,19:27,],c(1,3),max) #year 3 max
y.max <- array(c(yrowmax1[,1],yrowmax2[,1],yrowmax3[,1],yrowmax1[,2],yrowmax2[,2],
                 yrowmax3[,2],yrowmax1[,3],yrowmax2[,3],yrowmax3[,3],yrowmax1[,4],
                 yrowmax2[,4],yrowmax3[,4]),dim = c(nrow(yrowmax1),3,4))

#ymax <- matrix(NA, nrow=length(site.plots.d.ws$Plot),ncol=3 )
#ymax[c(1:9),] <- y.max[c(1:9)]
#ymax[c(16:24),] <- y.max[c(10:18)]

# Make site grouping vaiariable to use for site random effect
Site.r <- as.integer(as.factor(site.plots.r$Site))

# Sort Hemlock Plots and remove duplicates to match survey level data
dat.WS31_32.plots.r <- dat.WS31_32.plots 

# Subset plots for just robust sampling design
dat.WS31_32.plots.r <- subset(dat.WS31_32.plots, Plot=="A" | Plot=="B"| Plot== "C" | Plot=="D" | Plot=="E" | Plot=="F" | Plot=="G" | Plot=="H" | Plot=="I")

## extract plot level covariates - same for both data sets/models

#Climate level VPD
VPD.daymet.r <- dat.WS31_32.plots$Daymet.2011.2020.mdVPD


# sum the 1st, 3rd, and 4th dimensions of y - needed for model for the observed sample size and for setting initial value of N
ncap.d.hem <- apply(y.d.h, c(1,3,4), sum) 
#is.na(ncap.d.hem)
#nmax.hem <- apply(ncap.d.hem, 1, max, na.rm=TRUE)

#y.d.ws[plot,pass,visit,class]

# Use Year.d.ws to get which plots to include in sums for each year
Year.d.ws <- array(dim=c(nPlots.d.ws,max(nVisits.d.ws)))

for(i in 1:nPlots.d.ws){
  for (v in 1:nVisits.d.ws[i]){ 
    Year.d.ws[i,v] <- plot.d.ws$Year.x[plot.d.ws$Plot==site.plots.d.ws$Plot[i] & plot.d.ws$Site==site.plots.d.ws$Site[i] & plot.d.ws$Visit==v]
  }
}
Year.d.ws[] <- Year.d.ws[]-2020

##CHANGED ALL THE NMAX DIMS AND CHANGED ALLLMAX

#y.d.ws[plot,pass,visit,class]

#Setting initial Values for N for the FFE(WS3132) Project
nmax.ws <- matrix(NA, nrow=length(site.plots.d.ws$Plot),ncol=3)

###
y.d.ws.sum <- array(dim=c(nPlots.d.ws,max(nVisits.d.ws, na.rm=T),nClass))

for(i in 1:nPlots.d.ws) { 
  
  for (j in 1:nVisits.d.ws[i]){  # created variable for first and last year for each plot
    
    for(a in 1:nClass){
      
      y.d.ws.sum[i,j,a] <- sum(y.d.ws[i,1:4,j,a])
      
      
    }}}

Year.min.d.ws <- apply(Year.d.ws,1,min,na.rm=TRUE) 
Year.max.d.ws <- apply(Year.d.ws,1,max,na.rm=TRUE) 

ncap.d.ws <- array(dim=c(nPlots.d.ws,max(Year.d.ws, na.rm=T),nClass))

for(i in 1:nPlots.d.ws) { 
  for(y in Year.min.d.ws[i]:Year.max.d.ws[i]) { # created variable for first and last year for each plot
    for(a in 1:nClass){
      ncap.d.ws[i,y,a] <- max(y.d.ws.sum[i,min(which(Year.d.ws[i,]==y)):max(which(Year.d.ws[i,]==y)),a])
      
    }}}


###

#standardize VPD across sites from both projects
VPD.daymet.s.hem <- ((VPD.daymet.d.hem - mean(c(VPD.daymet.d.hem,VPD.daymet.r)))/sd(c(VPD.daymet.d.hem,VPD.daymet.r)))

### should there be a separate dayment VPD stuff for the FFE stuff?
VPD.daymet.s.ws <- VPD.daymet.r<- ((VPD.daymet.r - mean(c(VPD.daymet.d.hem,VPD.daymet.r)))/sd(c(VPD.daymet.d.hem,VPD.daymet.r)))

#management covariate
mgmt.r <- array(dim=c(nPlots.r,max(Year.r)))
mgmt.r[,1] <- 0 
mgmt.r[,2:3] <- c(rep(1,9),rep(0,9))

#mgmt.d.ws <- c(1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0)
mgmt.d.ws <- c(rep(1,15),rep(0,18))
table(mgmt.d.ws) # check to make sure you have the right number of each


## calculating some raw data numbers
nrow(dat.salamanders.d.ws.Pleth) + nrow(dat.WS31_32.Pleth) # total captures across all years
#nrow(dat.salamanders.d.ws.Pleth$Site == 'WS31') + nrow(dat.WS31_32.Pleth[which(dat.WS31_32.Pleth$Site=='WS31')]) # total captures across all years


#Creating initial values for 'z' for the ZIP
z.r.init <- array(1, dim = c(nPlots.r, max(Year.r), nClass))

##Depletion model
#Creating initial values for depletion model due to the fact that not all plots were sampled each year.
z.d.ws.init <- array(NA, dim = c(nPlots.d.ws, max(Year.d.ws,na.rm=T), nClass))

for(i in 1:nPlots.d.ws){
  for(y in Year.min.d.ws[i]:Year.max.d.ws[i]){
    for(a in 1:nClass){
      z.d.ws.init[i, y, a] <- 1
    }
  }
}

##Hemlock model
z.h.init <- array(1, dim = c(nPlots.d.hem, nClass))

####################################
#INTEGRATED MODEL
#########################


write("model{  
  
  ## Prior Distributions
  
  #fixed effect of year and age class- different mean for each year
  for(y in 1:nYear.r){
    for(a in 1:nClass){
      beta0[y,a] ~ dnorm(0, 0.25)
    } # loops through age class
  }    # loops through year

  for(y in (nYear.r+1):(nYear.r + nYear.d.ws)){
    for(a in 1:nClass){
      beta0[y,a] ~ dnorm(0, 0.25)
    } # loops through age class
  }  # loops through year
  
  for(a in 1:nClass){
    beta0.d[a] ~ dnorm(0, 0.25)
  }
  
  for(a in 1:nClass) {
    beta.mgmt[a] ~ dnorm(0, 0.25)   #management effect on N
    beta.vpd.day[a] ~ dnorm(0, 0.25)  #VPD effect on N
  }

  omega.temp ~ dnorm(0, 0.25)  #Temp effect on avail
  omega.rain1 ~ dnorm(0, 0.25) #1 day precip effect on avail
  omega.rain5 ~ dnorm(0, 0.25) #5 day precip effect on avail
  
  for(a in 1:nClass){
    p0[a] ~ dunif(0,1)            #detection probability - intercept
    alpha0[a] <- logit(p0[a])     #detection probability - intercept on logit scale
    avail0[a] ~ dunif(0,1)        #availability probability - intercept
    omega0[a] <- logit(avail0[a]) #availability probability - intercept on logit scale
    omega.vpd[a] ~ dnorm(0, 0.25)   #VPD effect on avail
  }
  
  alpha.vis ~ dnorm(0, 0.25) #visibility effect on p
  
  ### FOR ESTIMATING MISSING VIS COVARIATE VALUES 
  # priors for the mean and sd/precision of vis.r covariate
  mu.vis ~ dunif(0,5)
  sd.vis ~ dunif(0,3)
  tau.vis <- 1 / (sd.vis*sd.vis)
  ############################
  
  sd.p ~ dunif(0, 2)         #expected abundance SD (site specific)
  tau.p <- 1 / (sd.p*sd.p)   #expected abundance precision (hyperparameter 2)
  
  #parameter for ZIP
  for(a in 1:nClass){
    psi[a] ~ dunif(0, 1)   	
  }
  
  ### The following loops are accounting for the different dimensions for each dataset
  for (i in 1:nPlots.r){
    for (j in 1:nVisits.r){
      eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
    } # loops through visits
  }  # loops through plots for FFE robust design
  
  for (i in (nPlots.r+1):(nPlots.r+nPlots.d.ws)){
    for (j in 1:(nVisits.d.ws[i-nPlots.r])){ # added i for indexing each plot 
      eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
    } # loops through visits 
  }  # loops through plots for FFE depletion design
  
  for (i in (nPlots.r+nPlots.d.ws+1):(nPlots.d.hem+nPlots.r+nPlots.d.ws)){
    for (j in 1:nVisits.d.hem[i-nPlots.r-nPlots.d.ws]){     # this used to read nPlots.d.hem updated to nVisits.d.hem[i]
      eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
    } # loops through visits
  }  # loops through plots for hemlock project
  
  #Random effect of abundance for FFE study on 
  for (i in 1:nPlots.r){
  for (j in 1:nVisits.r){
      eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
    } # loops through visits
  }  # loops through plots for FFE robust design
  
  for (i in (nPlots.r+1):(nPlots.r+nPlots.d.ws)){
    for (j in 1:(nVisits.d.ws[i-nPlots.r])){ # added i for indexing each plot 
      eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
    } # loops through visits 
  }  # loops through plots for FFE depletion design
  
  
  
  #Random effect of abundance for Hemlock model for site (broader regional dataset) 
  sd.site ~ dunif(0, 3)             #Expected abundance SD (site specific)
  tau.site <- 1 / (sd.site*sd.site) #Expected abundance precision (hyperparameter 2)
  
  for (j in 1:nSites.hem){
    eps.lam[j] ~ dnorm(0, tau.site) #  Random site effect - site specific effect on abundance
  }
  
  ######## MODEL BEGINS
  
  ## Likelihood - ROBUST + DEPLETION
  ## Ecological Model of True Abundance (N) - ROBUST + DEPLETION
  
  # Model for the robust data
  for(i in 1:nPlots.r) { 
    for(y in 1:nYear.r) { 
      for(a in 1:nClass) {### may need to include another age class
        log(lambda.r[i,y,a]) <- beta0[y,a] + beta.vpd.day[a]*vpd.day.r[i] + beta.mgmt[a]*mgmt.r[i,y]
        z.r[i,y,a] ~ dbern(1-psi[a])
        N.r[i,y,a] ~ dpois(lambda.r[i,y,a]*z.r[i,y,a])         # Latent local abundance
        
      } # loops through age classes
    }   # loops through year
    
    ## Logit-linear - ROBUST  
    ## Model of Availability and Imperfect Detection (y) - ROBUST
    for(j in 1:nVisits.r) { 
      
      vis.r[i,j] ~ dnorm(mu.vis, tau.vis) T(0,5) ### ADDED FOR ESTIMATING MISSING VIS - DRB (estimates missing vis values with mean mu.vis and precision tau.vis truncated between 0 and 5)
      
      for(a in 1:nClass){    
        logit(omega.r[i,j,a]) <- omega0[a] + omega.temp*temp.r[i,j] + omega.vpd[a]*vpd.r[i,j] + omega.rain1*rain1.r[i,j] + omega.rain5*rain5.r[i,j]  
        omega.eff.r[i,j,a] ~ dbin(omega.r[i,j,a], N.r[i,Year.r[j],a])  #removed index [j] for Year.r
        
        
        logit(p.r[i,j,a]) <- alpha0[a] + alpha.vis*vis.r[i,j] + eps.p[i,j] #
        p.eff.r[i,j,a] <- 1-((1-p.r[i,j,a])^4)
        
        y.r[i,j,a] ~ dbin(p.eff.r[i,j,a], omega.eff.r[i,j,a])

      } # loops through age class
    }   # loops through visits
  }     # loop through i plots  
  
  #goodness of fit for robust portion of model
  for(i in 1:nPlots.r) {
    for(j in 1:nVisits.r) {
      for(a in 1:nClass){
        y.pred.r[i,j,a] ~ dbin(p.eff.r[i,j,a], omega.eff.r[i,j,a]) # Create new data set under model
        e.count.r[i,j,a] <- omega.eff.r[i,j,a] * p.eff.r[i,j,a] # Expected datum
        # Chi-square discrepancy for the actual data
        chi2.actual.r[i,j,a] <- pow((y.r[i,j,a]-e.count.r[i,j,a]),2) / (e.count.r[i,j,a]+e)
        # Chi-square discrepancy for the simulated ('perfect') data
        chi2.sim.r[i,j,a] <- pow((y.pred.r[i,j,a]-e.count.r[i,j,a]),2) / (e.count.r[i,j,a]+e)
        # Add small value e to denominator to avoid division by zero
      }
    }
  }
  
  fit.actual.r <- sum(chi2.actual.r[1:nPlots.r,1:nVisits.r,1:nClass]) # Fit statistic for actual data set
  fit.sim.r <- sum(chi2.sim.r[1:nPlots.r,1:nVisits.r,1:nClass]) # Fit statistic for a fitting model
  c.hat.r <- fit.actual.r / fit.sim.r # c-hat estimate - measures overdispersion
  bpv.r <- step(fit.sim.r-fit.actual.r) # Bayesian p-value
  
  #############################################################
  
    ### Sub model 2 - New data set - depletion sampling design ###
  
  ## Abundance
  for(i in 1:nPlots.d.ws) { 
    for(y in (Year.min.d.ws[i]):(Year.max.d.ws[i])) { # created variable for first and last year for each plot
      for(a in 1:nClass){
        log(lambda.d.ws[i,y,a]) <- beta0[(y+nYear.r),a] + beta.vpd.day[a]*vpd.day.d.ws[i] + beta.mgmt[a]*mgmt.d.ws[i]
        z.d.ws[i,y,a] ~ dbern(1-psi[a])
        N.d.ws[i,y,a] ~ dpois(lambda.d.ws[i,y,a]*z.d.ws[i,y,a])         
        
      } # loops through age class
    } # loops through year
    
    ## Availability 
    for(j in 1:nVisits.d.ws[i]) {
      for(a in 1:nClass) {
        logit(omega.d.ws[i,j,a]) <- omega0[a] + omega.temp*temp.d.ws[i,j] + omega.vpd[a]*vpd.d.ws[i,j] + omega.rain1*rain1.d.ws[i,j] + omega.rain5*rain5.d.ws[i,j] 
        
        omega.eff.d.ws[i,j,a] ~ dbin(omega.d.ws[i,j,a], N.d.ws[i, Year.d.ws[i,j],a]) 
        
        ##  Detection
        
        logit(p.d.ws[i,j,a]) <- alpha0[a] + alpha.vis*vis.d.ws[i,j] + eps.p[(i+nPlots.r),j]
        
        pi.ws[i,1,j,a] <- p.d.ws[i,j,a]                         ## Pr(first captured in first pass)
        pi.ws[i,2,j,a] <- p.d.ws[i,j,a]*(1-p.d.ws[i,j,a])       ## Pr(first captured in second pass)
        pi.ws[i,3,j,a] <- p.d.ws[i,j,a]*((1-p.d.ws[i,j,a])^2)   ## Pr(first captured in third pass)
        pi.ws[i,4,j,a] <- p.d.ws[i,j,a]*((1-p.d.ws[i,j,a])^3)   ## Pr(first captured in fourth pass)
        pi0.ws[i,j,a] <- (1-p.d.ws[i,j,a])^4                    ## Pr(not captured)
        
        pcap.ws[i,j,a] <- 1 - pi0.ws[i,j,a]
        
        for(p in 1:4){
          pic.ws[i,p,j,a] <- pi.ws[i,p,j,a] / pcap.ws[i,j,a]
        } # loops through passes
        
        n.ws[i,j,a] ~ dbin(1-pi0.ws[i,j,a], omega.eff.d.ws[i,j,a])    ## nCaptured at plot i on visit j
        y.d.ws[i,1:4,j,a] ~ dmulti(pic.ws[i,1:4,j,a], n.ws[i,j,a])    
        
        #goodness of fit - 2 is for abundance, 1 is for detection
        
        #for observation model
        y.pred.d.ws[i,1:4,j,a] ~ dmulti(pic.ws[i,1:4,j,a], n.ws[i,j,a])
        e1.d[i,1:4,j,a] <- pic.ws[i,1:4,j,a] * n.ws[i,j,a]
        chi2.actual1.d[i,1:4,j,a] <- pow((y.d.ws[i,1:4,j,a]-e1.d[i,1:4,j,a]),2) / (e1.d[i,1:4,j,a]+e)
        chi2.sim1.d[i,1:4,j,a] <- pow((y.pred.d.ws[i,1:4,j,a]-e1.d[i,1:4,j,a]),2)/(e1.d[i,1:4,j,a]+e)
 
        #for the abundance model
        n.pred.d[i,j,a] ~ dbin(1-pi0.ws[i,j,a], omega.eff.d.ws[i,j,a])
        e2.d[i,j,a] <- (1-pi0.ws[i,j,a]) * lambda.d.ws[i,Year.d.ws[i,j],a]
        resid2.d[i,j,a] <- pow(pow(n.ws[i,j,a], 0.5) - pow(e2.d[i,j,a], 0.5), 2)
        chi2.actual2.d[i,j,a] <- pow((n.ws[i,j,a]-e2.d[i,j,a]),2) / (e2.d[i,j,a]+e)
        resid2.pred.d[i,j,a] <- pow(pow(n.pred.d[i,j,a], 0.5) - pow(e2.d[i,j,a], 0.5), 2)
        chi2.sim2.d[i,j,a] <- pow((n.pred.d[i,j,a]-e2.d[i,j,a]),2) / (e2.d[i,j,a]+e)

      } # loop through a age class
    }  # loop through j visits
  }     # loop through i plots  
  
  for(i in 1:nPlots.d.ws){
    temp.fit.actual1.d[i] <-  sum(chi2.actual1.d[i,1:4,1:nVisits.d.ws[i],1:nClass])
    temp.fit.sim1.d[i] <-  sum(chi2.sim1.d[i,1:4,1:nVisits.d.ws[i],1:nClass])
    temp.fit.actual2.d[i] <-  sum(chi2.actual2.d[i,1:nVisits.d.ws[i],1:nClass])
    temp.fit.sim2.d[i] <-  sum(chi2.sim2.d[i,1:nVisits.d.ws[i],1:nClass])
  }
  
  #goodness of fit - 2 is for abundance, 1 is for detection
  fit.actual1.d <- sum(temp.fit.actual1.d[1:nPlots.d.ws]) # Fit statistic for actual data set
  fit.sim1.d <- sum(temp.fit.sim1.d[1:nPlots.d.ws]) # Fit statistic for a fitting model
  fit.actual2.d <- sum(temp.fit.actual2.d[1:nPlots.d.ws]) # Fit statistic for actual data set
  fit.sim2.d <- sum(temp.fit.sim2.d[1:nPlots.d.ws]) # Fit statistic for a fitting model  
  
  #Bayesian p-values and c-hat values for depletion portion of model
  c.hat1.d <- fit.actual1.d / fit.sim1.d # c-hat estimate
  bpv1.d <- step(fit.sim1.d-fit.actual1.d) # Bayesian p-value
  c.hat2.d <- fit.actual2.d / fit.sim2.d # c-hat estimate
  bpv2.d <- step(fit.sim2.d-fit.actual2.d) # Bayesian p-value
  
  ##### begin hemlock portion of the model
  # Loop over plots
  for(i in 1:nPlots.d.hem){
      for(a in 1:nClass){
      # log-linear model for abundance:
      log(lambda.hem[i,a]) <- beta0.d[a] + beta.vpd.day[a]*vpd.day.d.hem[i] + eps.lam[Site.hem[i]]
      z.hem[i,a] ~ dbern(1-psi[a])
      N.hem[i,a] ~ dpois(lambda.hem[i,a]*z.hem[i,a])     
      
    }  # loops through age class            
    
    for (j in 1:nVisits.d.hem[i]){
      for(a in 1:nClass) {
        # logit-linear model for availability:
        logit(omega.hem[i,j,a]) <- omega0[a] + omega.temp*temp.d.hem[i,j] + omega.vpd[a]*vpd.d.hem[i,j] + omega.rain1*rain1.d.hem[i,j] + omega.rain5*rain5.d.hem[i,j] 
        
        omega.eff.hem[i,j,a] ~ dbin(omega.hem[i,j,a], N.hem[i,a]) 
        
        # logit-linear model for detection:
        logit(p.hem[i,j,a]) <- alpha0[a] + alpha.vis*vis.d.hem[i,j] + eps.p[(nPlots.r+nPlots.d.ws+i),j]
        
        # Conditional multinomial cell probabilities
        pi[i,1,j,a] <- p.hem[i,j,a]
        pi[i,2,j,a] <- p.hem[i,j,a]*(1-p.hem[i,j,a])
        pi[i,3,j,a] <- p.hem[i,j,a]*((1-p.hem[i,j,a])^2)
        pi[i,4,j,a] <- p.hem[i,j,a]*((1-p.hem[i,j,a])^3)
        pi0[i,j,a] <- (1-p.hem[i,j,a])^4              ### prob of not detecting
        pcap[i,j,a] <- 1 - pi0[i,j,a]
        
        for(p in 1:4){
          pic[i,p,j,a] <- pi[i,p,j,a] / pcap[i,j,a]
        }# loops through passes
        
        n.hem[i,j,a] ~ dbin(pcap[i,j,a], omega.eff.hem[i,j,a])       # model for the observed sample size
        y.d.h[i,1:4,j,a] ~ dmulti(pic[i,1:4,j,a], n.hem[i,j,a])      # uses the conditional cell probabilities
        
        #goodness of fit - 1 is for abundance, 2 is for detection
        n.pred.hem[i,j,a] ~ dbin(pcap[i,j,a], omega.eff.hem[i,j,a])
        y.pred.hem[i, 1:4,j,a] ~ dmulti(pic[i,1:4,j,a], n.hem[i,j,a])
        
        e1.hem[i,1:4,j,a] <- pic[i,1:4,j,a] * n.hem[i,j,a]
        chi2.actual1.hem[i,1:4,j,a] <- pow((y.d.h[i,1:4,j,a]-e1.hem[i,1:4,j,a]),2) / (e1.hem[i,1:4,j,a]+e)
        chi2.sim1.hem[i,1:4,j,a] <- pow((y.pred.hem[i,1:4,j,a]-e1.hem[i,1:4,j,a]),2) / (e1.hem[i,1:4,j,a]+e)
        
        e2.hem[i,j,a] <- pcap[i,j,a] * lambda.hem[i,a]
        resid2.hem[i,j,a] <- pow(pow(n.hem[i,j,a], 0.5) - pow(e2.hem[i,j,a], 0.5), 2)
        chi2.actual2.hem[i,j,a] <- pow((n.hem[i,j,a]-e2.hem[i,j,a]),2) / (e2.hem[i,j,a]+e)
        resid2.pred.hem[i,j,a] <- pow(pow(n.pred.hem[i,j,a], 0.5) - pow(e2.hem[i,j,a], 0.5), 2)
        chi2.sim2.hem[i,j,a] <- pow((n.pred.hem[i,j,a]-e2.hem[i,j,a]),2) / (e2.hem[i,j,a]+e)
        
      } # loops through age class
    }
  } 
  
  for(i in 1:nPlots.d.hem){
    temp.fit.actual1.hem[i] <-  sum(chi2.actual1.hem[i,1:4,1:nVisits.d.hem[i],1:nClass])
    temp.fit.sim1.hem[i] <-  sum(chi2.sim1.hem[i,1:4,1:nVisits.d.hem[i],1:nClass])
    temp.fit.actual2.hem[i] <-  sum(chi2.actual2.hem[i,1:nVisits.d.hem[i],1:nClass])
    temp.fit.sim2.hem[i] <-  sum(chi2.sim2.hem[i,1:nVisits.d.hem[i],1:nClass])
  }
  
  fit.actual1.hem <- sum(temp.fit.actual1.hem[1:nPlots.d.hem]) # Fit statistic for actual data set
  fit.sim1.hem <- sum(temp.fit.sim1.hem[1:nPlots.d.hem]) # Fit statistic for a fitting model
  fit.actual2.hem <- sum(temp.fit.actual2.hem[1:nPlots.d.hem]) # Fit statistic for actual data set
  fit.sim2.hem <- sum(temp.fit.sim2.hem[1:nPlots.d.hem]) # Fit statistic for a fitting model
  
  
  ## C-hat and Bayesian p-values for hemlock data
  c.hat1.hem <- fit.actual1.hem / fit.sim1.hem # c-hat estimate
  bpv1.hem <- step(fit.sim1.hem-fit.actual1.hem) # Bayesian p-value
  c.hat2.hem <- fit.actual2.hem / fit.sim2.hem # c-hat estimate
  bpv2.hem <- step(fit.sim2.hem-fit.actual2.hem) # Bayesian p-value
  
  
  #Getting total abundance estimates for sites and age classes each year for FFE project
  for (y in 1:nYear.r){ 
    for(a in 1:nClass){
      Ntotal.age.32[y,a] <- sum(N.r[10:18,y,a])
      Ntotal.age.31[y,a] <- sum(N.r[1:9,y,a]) # year 1 is pre-management
    } # loops through age class
  }  # loops through year

  # Getting total abundance for each year and age class 
  for (y in (1+nYear.r):(nYear.r + nYear.d.ws)) {
    for(a in 1:nClass){
      Ntotal.age.32[y,a] <- ifelse(y == 4, sum(N.d.ws[16:30,1,a]), ifelse(y == 5, sum(N.d.ws[16:30,2,a]), sum(N.d.ws[c(16:27,31:33),3,a])))
      Ntotal.age.31[y,a] <- ifelse(y == 4, sum(N.d.ws[1:9,1,a]), ifelse(y == 5, sum(N.d.ws[1:10,2,a]), sum(N.d.ws[1:15,3,a])))
    } # loops through age class
  }  # loops through year


  # Age structure metrics
  for (y in 1:(nYear.r + nYear.d.ws)) {
    for(a in 1:nClass){
      AgeStr.31[y,a] <- Ntotal.age.31[y,a]/sum(Ntotal.age.31[y,1:4])
      AgeStr.32[y,a] <- Ntotal.age.32[y,a]/sum(Ntotal.age.32[y,1:4])
    } # loops through age class
  }  # loops through year

  
  for(a in 1:nClass){ ## getting average annual lambda across all six years
    log(lam.pred.0[a]) <- mean(beta0[1:6,a]+ beta.mgmt[a]*0) #average VPD and elevation without mgmt
    log(lam.pred.1[a]) <- mean(beta0[1:6,a]+ beta.mgmt[a]*1) #average VPD and elevation with mgmt
  } # loops through age class
  
  Ntotal <- sum(N.hem[1:nPlots.d.hem,1:4])
  
}" ,"INTMOD_ZIP.jag")

jags.dat <- list(nSites.hem=max(Site.hem), nSites.r=max(Site.r), nSites.d.ws=max(Site.d.ws), 
                 nYear.r=max(Year.r), nYear.d.ws=max(Year.d.ws,na.rm=T), 
                 Year.r=Year.r, Year.d.ws=Year.d.ws, 
                 nPlots.r=nPlots.r, nPlots.d.hem=nPlots.d.hem, nPlots.d.ws=nPlots.d.ws,
                 nVisits.r = nVisits.r, nVisits.d.hem = nVisits.d.hem, nVisits.d.ws = nVisits.d.ws,
                 nClass = nClass,
                 Site.r=Site.r, Site.hem=Site.hem, Site.d.ws=Site.d.ws, 
                 vpd.day.r=VPD.daymet.r, temp.r=Temp.s.r, vpd.r=VPD.s.r, rain1.r=Rain1.s.r, 
                 rain5.r=Rain5.s.r,vis.r=Vis.r,
                 vpd.day.d.hem=VPD.daymet.s.hem, temp.d.hem=Temp.s.hem, vpd.d.hem=VPD.s.hem, 
                 rain1.d.hem=Rain1.s.hem, rain5.d.hem=Rain5.s.hem, vis.d.hem=Vis.d.hem,
                 vpd.day.d.ws=VPD.daymet.s.ws,  temp.d.ws=Temp.d.ws, vpd.d.ws=VPD.d.ws, 
                 rain1.d.ws=Rain1.s.ws, rain5.d.ws=Rain5.s.ws, vis.d.ws=Vis.d.ws,
                 elev.r = elev.s.r, elev.d.ws = elev.s.ws, elev.hem = elev.s.hem,
                 y.d.ws = y.d.ws, y.d.h = y.d.h, y.r = y.r,
                 n.hem = ncap.d.hem, n.ws = y.d.ws.sum,
                 mgmt.r=mgmt.r, mgmt.d.ws=mgmt.d.ws,e=0.001,
                 Year.min.d.ws = Year.min.d.ws, Year.max.d.ws = Year.max.d.ws)  

#creating dataset for model evaluation
#jags.dat1 <- jags.dat
#jags.dat1$y.d.ws[c(10:15,25:33),,,] <- NA
#jags.dat1$n.ws[c(10:15,25:33),,] <- NA

#head(y.d.ws.sum)

#Initial values 
jags.inits <- function() {list(N.hem = apply(ncap.d.hem, c(1,3), max, na.rm=TRUE)*2, 
                               N.r = y.max*2, 
                               N.d.ws = ncap.d.ws*2,
                               beta0 = matrix(runif(24,0,10),ncol = 4,nrow = 6), 
                               beta0.d = runif(4,0,10),
                               sd.site = 0.5, sd.p = 0.5, p0 = rep(0.9,4),
                               avail0 = rep(.5,4), omega.temp= 0, omega.vpd= rep(0,4),
                               omega.rain1= 0, omega.rain5= 0,
                               alpha.vis= 0, mu.vis = 3, sd.vis = 0.5,
                               beta.mgmt= rep(0,4), beta.vpd.day = rep(0,4),
                               z.r = z.r.init,
                               z.d.ws = z.d.ws.init,
                               z.hem = z.h.init)}



# Parameters monitored 
jags.pars <- c("Ntotal.age.32","Ntotal.age.31","AgeStr.31", "AgeStr.32",        #age structure calculations 
               "lam.pred.1", "lam.pred.0", #"lambda.r","lambda.d.ws","lambda.hem", #abundance estimates
               #detection model
               "p0", "sd.p","alpha.vis","vis.r",
               #availability model
               "avail0","omega.temp", "omega.vpd", "omega.rain1","omega.rain5", 
               #abundance model
               "beta0.d","sd.site",
               "beta0","beta.vpd.day","beta.mgmt",
               #fit stats for robust model
               "c.hat.r", "bpv.r","fit.actual.r", "fit.sim.r",
               #fit stats for hemlock model
               "c.hat1.hem","bpv1.hem","fit.actual1.hem", "fit.sim1.hem",
               "c.hat2.hem","bpv2.hem","fit.actual2.hem", "fit.sim2.hem",
               #fit stats for depletion model
               "fit.actual1.d","fit.sim1.d","c.hat1.d","bpv1.d",
               "fit.actual2.d","fit.sim2.d","c.hat2.d","bpv2.d",
               "psi") 


jags.fit <- jagsUI(data = jags.dat,inits = jags.inits, parameters.to.save = jags.pars,
                   model.file = "INTMOD_ZIP.jag",
                   n.chains = 3, n.adapt = 1000, n.burnin = 500000, n.iter = 800000, n.thin = 25,
                   parallel = TRUE) 

print(jags.fit, 3)

#n.chains = 3, n.adapt = 1000, n.burnin = 500000, n.iter = 800000, n.thin = 25,

#traceplot(jags.fit,parameters = "lambda0")

#library(MCMCvis)
#results <- MCMCsummary(jags.fit)
#results
#write.csv(results, "Summary_3_part_Integrated_Model_JAGS3.csv")

#Save workspace to working directory
#save.image("./WS_depletion_Hemlock_4classes_F2_ZIP.RData")

saveRDS(jags.fit,"OUT_3_part_Integrated_Model_JAGS3_Hemlock_4classes_2_ZIP.rds")

##Prior predictive check
dat.ppc <- jags.dat
dat.ppc$y.r[] <- NA
dat.ppc$y.d.ws[] <- NA
dat.ppc$y.d.h[] <- NA
dat.ppc$n.hem[] <- NA
dat.ppc$n.ws[] <- NA

jags.pars.ppc <- c("p0","lambda0","lambda0.hem", "avail0",
                   "alpha0","alpha.vis","vis.r",
                   "mu.vis","sd.vis",
                   "omega0","omega.temp", "omega.vpd", "omega.rain1","omega.rain5",
                   "beta0","beta0.d","beta.vpd.day","beta.mgmt",# "beta.elev",
                   "sd.site","sd.p","psi") 

jags.ppc <- jagsUI(data = dat.ppc,inits = jags.inits, parameters.to.save = jags.pars.ppc,
                   model.file = "INTMOD_ZIP.jag",
                   n.chains = 3, n.adapt = 1000, n.burnin = 2000, n.iter = 10000,
                   parallel = TRUE) 

plot(jags.ppc$samples[,c('beta.mgmt[1]','beta.mgmt[2]')])
plot(jags.ppc$samples[,c('beta.mgmt[3]','beta.mgmt[4]')])
plot(jags.ppc$samples[,c("beta.vpd.day[1]","beta.vpd.day[2]")])
plot(jags.ppc$samples[,c('beta.vpd.day[3]','beta.vpd.day[4]')])
plot(jags.ppc$samples[,c("alpha.vis","p0[1]","p0[2]")])
plot(jags.ppc$samples[,c("p0[3]","p0[4]")])
plot(jags.ppc$samples[,c("sd.site","sd.p")])
plot(jags.ppc$samples[,c("mu.vis","sd.vis")])
plot(jags.ppc$samples[,c("omega.temp","omega.rain1","omega.rain5")])
plot(jags.ppc$samples[,c("omega.vpd[1]","omega.vpd[2]")])
plot(jags.ppc$samples[,c("omega.vpd[3]","omega.vpd[4]")])
plot(jags.ppc$samples[,c("beta0[1,1]","beta0[1,2]","beta0[1,3]")])
plot(jags.ppc$samples[,c("beta0[1,4]","beta0[2,1]","beta0[2,2]")])
plot(jags.ppc$samples[,c("beta0[2,3]","beta0[2,4]","beta0[3,1]")])
plot(jags.ppc$samples[,c("beta0[3,2]","beta0[3,3]","beta0[3,4]")])
plot(jags.ppc$samples[,c("beta0[4,1]","beta0[4,2]","beta0[4,3]")])
plot(jags.ppc$samples[,c("beta0[4,4]","beta0[5,1]","beta0[5,2]")])
plot(jags.ppc$samples[,c("beta0[5,3]","beta0[5,4]","beta0[6,1]")])
plot(jags.ppc$samples[,c("beta0[6,2]","beta0[6,3]","beta0[6,4]")])
plot(jags.ppc$samples[,c("beta0.d[1]","beta0.d[2]")])
plot(jags.ppc$samples[,c("beta0.d[3]","beta0.d[4]")])
plot(jags.ppc$samples[,c('psi[1]','psi[2]')])
plot(jags.ppc$samples[,c('psi[3]','psi[4]')])

