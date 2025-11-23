## Estimated Effects of Climate and Imidacloprid Use on the Abundances of Woodland Salamanders 

## Three-level hierarchical depletion models of 2021/2022 Hemlock management impacts on: 
## 1) terrestrial, direct developing species in the genus Plethodon, 
## 2) stream-associated direct developing species (Desmognathus aeneus and D. wrighti), 
## 3) stream-breeding species with an aquatic larval phase

## Funded by the USFS and the Dennis and Sarah Carey Professorship 
## PIs John Maerz and Elizabeth McCarty 
## Coded by DR Bradke, JC Maerz, and JA Martin with input from S Bauer and K Grab

library(tidyr)
library(dplyr)
library(stringr)
library(jagsUI)


#Read in sample level data
dat.Sample <- read.csv("Hemlock_sample_level_data.csv") 

#Get unique site/plot combinations
site.plots <- dat.Sample[c("Site","Plot")] %>% 
  distinct(Site, Plot)

#Get number of site/plot combinations
nPlots <- nrow(site.plots)

#Get number of visits for each site/plot
nVisits <- dat.Sample %>%
  group_by(Site,Plot) %>%
  summarize(nVisits=max(Visit))
nVisits <- nVisits$nVisits

### Extract sample level covariates into arrays ###

#Temperature covariate array
Temp.r <- array(dim=c(nPlots,max(nVisits)))

for(i in 1:nPlots){
  for (v in 1:nVisits[i]){ 
    Temp.r[i,v] <- dat.Sample$meanAirTC[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Visit==v]
  }
}

Temp <- ((Temp.r - mean(Temp.r,na.rm = TRUE))/sd(Temp.r,na.rm = TRUE))

#Vapor pressure deficit covariate array
VPD.r <- array(dim=c(nPlots,max(nVisits)))

for(i in 1:nPlots){
  for (v in 1:nVisits[i]){ 
    VPD.r[i,v] <- dat.Sample$meanVPDkpal[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Visit==v]
  }
}

VPD <- ((VPD.r - mean(VPD.r,na.rm = TRUE))/sd(VPD.r,na.rm = TRUE))

#Precipitation covariate arrays
Rain1.r <- array(dim=c(nPlots,max(nVisits)))

for(i in 1:nPlots){
  for (v in 1:nVisits[i]){ 
    Rain1.r[i,v] <- dat.Sample$precip.1d[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Visit==v]
  }
}

Rain1 <- ((Rain1.r - mean(Rain1.r,na.rm = TRUE))/sd(Rain1.r,na.rm = TRUE))

Rain5.r <- array(dim=c(nPlots,max(nVisits)))

for(i in 1:nPlots){
  for (v in 1:nVisits[i]){ 
    Rain5.r[i,v] <- dat.Sample$precip.5d[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Visit==v]
  }
}

Rain5 <- ((Rain5.r - mean(Rain5.r,na.rm = TRUE))/sd(Rain5.r,na.rm = TRUE))

#Visibility covariate array
Vis.r <- array(dim=c(nPlots,max(nVisits)))

for(i in 1:nPlots){
  for (v in 1:nVisits[i]){ 
    Vis.r[i,v] <- dat.Sample$GroundVis[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Visit==v]
  }
}

Vis <- ((Vis.r - mean(Vis.r,na.rm = TRUE))/sd(Vis.r,na.rm = TRUE))

### Summarize salamander capture data ###

#Read in salamander data 
dat.Hemlock.salamanders <- read.csv("Salamander_records.csv")

#Adjust all Plethodon species names to common term to count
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

#Expand dat.Sample for each of the four depletion passes
expand.dat.Sample <- dat.Sample %>%
  group_by(Site, Plot, Date) %>%
  expand(Pass = 1:4)

dat.Sample <- left_join(expand.dat.Sample, dat.Sample, by = c("Site", "Plot", "Date"))

#Separate into 3 data sets by species groups
dat.Hemlock.Daene.Dwrig <-  subset(dat.Hemlock.salamanders, Species=="Daene"|Species=="Dwrig") 

dat.Hemlock.Pleth <- subset(dat.Hemlock.salamanders, Species == "Pleth")

dat.Hemlock.stream <-  subset(dat.Hemlock.salamanders, Species!="Daene" & Species!="Dwrig" & Species!="Pleth" & Species!="Nviri") 

#Count species for every plot by site, date, and pass
all.Daene.Dwrig.count <- dat.Hemlock.Daene.Dwrig %>%
  group_by(Site, Plot, Date, Pass) %>%
  summarise(n.all.Daene.Dwrig = n())
all.Daene.Dwrig.count$Pass <- as.integer(all.Daene.Dwrig.count$Pass)

all.Pleth.count <- dat.Hemlock.Pleth %>%
  group_by(Site, Plot, Date, Pass) %>%
  summarise(n.all.Pleth = n())
all.Pleth.count$Pass <- as.integer(all.Pleth.count$Pass)

all.stream.count <- dat.Hemlock.stream %>%
  group_by(Site, Plot, Date, Pass) %>%
  summarise(n.all.stream = n())
all.stream.count$Pass <- as.integer(all.stream.count$Pass)

#Add counts to dat.Sample
dat.Sample <- left_join(dat.Sample %>% 
                          dplyr::select(Site, Date, Plot, Pass,Visit), all.Daene.Dwrig.count, by = c("Site", "Plot", "Date", "Pass")) %>%
  replace(is.na(.), 0)

dat.Sample <- left_join(dat.Sample %>% 
                          dplyr::select(Site, Date, Plot, Pass,Visit,n.all.Daene.Dwrig), all.Pleth.count, by = c("Site", "Plot", "Date", "Pass")) %>%
  replace(is.na(.), 0)

dat.Sample <- left_join(dat.Sample %>% 
                          dplyr::select(Site, Date, Plot, Pass,Visit,n.all.Daene.Dwrig, n.all.Pleth), all.stream.count, by = c("Site", "Plot", "Date", "Pass")) %>%
  replace(is.na(.), 0)

#Number of removal passes
nPass <- 4

#Create arrays of capture data
y.Daene.Dwrig <- array(dim=c(nPlots,nPass,max(nVisits)))
for(i in 1:nPlots){
  for (p in 1:nPass) {
    for (v in 1:nVisits[i]){ 
      y.Daene.Dwrig[i,p,v] <- dat.Sample$n.all.Daene.Dwrig[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Pass==p & dat.Sample$Visit==v]
    }
  }
}

y.Pleth <- array(dim=c(nPlots,nPass,max(nVisits)))
for(i in 1:nPlots){
  for (p in 1:nPass) {
    for (v in 1:nVisits[i]){ 
      y.Pleth[i,p,v] <- dat.Sample$n.all.Pleth[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Pass==p & dat.Sample$Visit==v]
    }
  }
}

y.stream <- array(dim=c(nPlots,nPass,max(nVisits)))
for(i in 1:nPlots){
  for (p in 1:nPass) {
    for (v in 1:nVisits[i]){ 
      y.stream[i,p,v] <- dat.Sample$n.all.stream[dat.Sample$Plot==site.plots$Plot[i] & dat.Sample$Site==site.plots$Site[i] & dat.Sample$Pass==p & dat.Sample$Visit==v]
    }
  }
}

#Read in plot level data
dat.Hemlock.plots <- read.csv("Hemlock_plot_level_data.csv")

#Make site grouping variable to use for site random effect
Site <- rep(1:24,each=15)

#Extract plot level covariates
VPD.daymet <- dat.Hemlock.plots$DaymetMDVPD.Apr.Oct.2011.2020
VPD.daymet <- ((VPD.daymet - mean(VPD.daymet))/sd(VPD.daymet))

dist.stream <- dat.Hemlock.plots$dist.stream.m
dist.stream <- ((dist.stream - mean(dist.stream))/sd(dist.stream))

Chem3.2 <- dat.Hemlock.plots$sum.a.i.3.2
Chem3.2 <- ((Chem3.2 - mean(Chem3.2))/sd(Chem3.2))

Chem15 <- dat.Hemlock.plots$sum.a.i.15
Chem15 <- ((Chem15 - mean(Chem15))/sd(Chem15))


#Sum the 1st and 3rd dimensions of y - needed for model for the observed sample size and for setting initial value of N
ncap.Daene.Dwrig <- apply(y.Daene.Dwrig, c(1,3), sum)
ncap.Pleth<- apply(y.Pleth, c(1,3), sum)
ncap.stream <- apply(y.stream, c(1,3), sum)


###  Model Code for Plethodon species ###

cat("
model {

# Prior distributions
p0 ~ dunif(0,1) #detection probability - intercept
alpha0 <- logit(p0) #detection probability - intercept on logit scale
sd.p ~ dunif(0, 2) #detection probability SD for random effect
tau.p <- 1 / (sd.p*sd.p) #detection probability precision for random effect

for (i in 1:nPlots){
for (j in 1:nVisits[i]){
eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
}
}

alpha.vis ~ dnorm(0, 0.37) #visibility effect on p

avail0 ~ dunif(0,1) #availability probability - intercept
omega0 <- logit(avail0) #availability probability - intercept on logit scale
omega.temp ~ dnorm(0, 0.37) #temp effect on avail
omega.vpd ~ dnorm(0, 0.37) #VPD effect on avail
omega.rain1 ~ dnorm(0, 0.37) #1 day precip effect on avail
omega.rain5 ~ dnorm(0, 0.37) #5 day precip effect on avail

lambda0 ~ dunif(0,50) #expected abundance - intercept
beta0 <- log(lambda0) #expected abundance - intercept on log scale 
sd.site ~ dunif(0, 2) #expected abundance SD for random effect
tau.site <- 1 / (sd.site*sd.site) #expected abundance precision for random effect

for (j in 1:nSites){
eps.lam[j] ~ dnorm(0, tau.site) #random site effect
}

beta.chem3.2 ~ dnorm(0, 0.01) #chemical effect on lambda
beta.chem15 ~ dnorm(0, 0.01) #chemical effect on lambda
beta.vpd.day ~ dnorm(0, 0.01) #VPD effect on lambda


# Models
for(i in 1:nPlots){ #loop over plots

  # log-linear model for abundance:
   log(lambda[i])<- beta0 + beta.chem3.2*chem3.2[i] + beta.chem15*chem15[i] + beta.vpd.day*vpd.day[i] + eps.lam[site[i]]
   
   N[i] ~ dpois(lambda[i])             
   
  for (j in 1:nVisits[i]){
  
  # logit-linear model for availability:
   logit(omega[i,j]) <- omega0 + omega.temp*temp[i,j] + omega.vpd*vpd[i,j] + omega.rain1*rain1[i,j] + omega.rain5*rain5[i,j] 
   
   avail[i,j] ~ dbin(omega[i,j], N[i])    
   
  # logit-linear model for detection:
   logit(p[i,j]) <- alpha0 + alpha.vis*vis[i,j] + eps.p[i,j]
   
   # Conditional multinomial cell probabilities
   pi[i,1,j] <- p[i,j]
   pi[i,2,j] <- p[i,j]*(1-p[i,j])
   pi[i,3,j] <- p[i,j]*(1-p[i,j])*(1-p[i,j])
   pi[i,4,j] <- p[i,j]*(1-p[i,j])*(1-p[i,j])*(1-p[i,j])
   pi0[i,j] <- 1 - (pi[i,1,j] + pi[i,2,j] + pi[i,3,j] + pi[i,4,j]) #prob of not detecting
   pcap[i,j] <- 1 - pi0[i,j]
   for(p in 1:4){
      pic[i,p,j] <- pi[i,p,j] / pcap[i,j]
   }
         
   n[i,j] ~ dbin(pcap[i,j]*omega[i,j], N[i]) #model for the observed sample size
   y[i,1:4,j] ~ dmulti(pic[i,1:4,j], n[i,j]) #uses the conditional cell probabilities
   
   
   # Fit assessments: Chi-square test statistic and posterior predictive check
   n.pred[i,j] ~ dbin(pcap[i,j]*omega[i,j], N[i])
   y.pred[i, 1:4,j] ~ dmulti(pic[i,1:4,j], n[i,j]) 


    e1[i,1:4,j] <- pic[i,1:4,j] * n[i,j]
    chi2.actual1[i,1:4,j] <- pow((y[i,1:4,j]-e1[i,1:4,j]),2) / (e1[i,1:4,j]+e)
    chi2.sim1[i,1:4,j] <- pow((y.pred[i,1:4,j]-e1[i,1:4,j]),2) / (e1[i,1:4,j]+e)

    e2[i,j] <- pcap[i,j] * lambda[i]
    resid2[i,j] <- pow(pow(n[i,j], 0.5) - pow(e2[i,j], 0.5), 2)
    chi2.actual2[i,j] <- pow((n[i,j]-e2[i,j]),2) / (e2[i,j]+e)

    resid2.pred[i,j] <- pow(pow(n.pred[i,j], 0.5) - pow(e2[i,j], 0.5), 2)
    chi2.sim2[i,j] <- pow((n.pred[i,j]-e2[i,j]),2) / (e2[i,j]+e)

  }
}

Ntotal <- sum(N[])

for(i in 1:nPlots){
    temp.fit.actual1[i] <-  sum(chi2.actual1[i,1:4,1:nVisits[i]])
  }
  
  for(i in 1:nPlots){
    temp.fit.sim1[i] <-  sum(chi2.sim1[i,1:4,1:nVisits[i]])
  }

  fit.actual1 <- sum(temp.fit.actual1[1:nPlots]) #fit statisticfor actual data set observation model 
  fit.sim1 <- sum(temp.fit.sim1[1:nPlots]) #fit statisticfor a fitting model observation model

  for(i in 1:nPlots){
    temp.fit.actual2[i] <-  sum(chi2.actual2[i,1:nVisits[i]])
  }
  
  for(i in 1:nPlots){
    temp.fit.sim2[i] <-  sum(chi2.sim2[i,1:nVisits[i]])
  }

  fit.actual2 <- sum(temp.fit.actual2[1:nPlots]) #fit statisticfor actual data set abundance model
  fit.sim2 <- sum(temp.fit.sim2[1:nPlots]) #fit statisticfor a fitting model abundance model

  c.hat1 <- fit.actual1 / fit.sim1 #c-hat estimate observation model
  bpv1 <- step(fit.sim1-fit.actual1) #Bayesian p-value observation model

  c.hat2 <- fit.actual2 / fit.sim2 #c-hat estimate abundance model
  bpv2 <- step(fit.sim2-fit.actual2) #Bayesian p-value abundance model

}
",fill=TRUE, file="Pleth_model.txt")


#Bundle data 
data <- list(y = y.Pleth, nVisits = nVisits, nPlots=nPlots, nSites=max(Site),site=Site, vis=Vis, temp=Temp, vpd=VPD, rain1=Rain1,  rain5=Rain5, chem3.2=Chem3.2, chem15=Chem15, vpd.day=VPD.daymet, n = ncap.Pleth,e=0.001)  

#Initial values 
inits <- function(){
  list (p0 = runif(1), avail0 = runif(1), lambda0 = runif(1,0,10), sd.site = runif(1), sd.p = runif(1), 
        alpha.vis = runif(1), omega.temp = runif(1), omega.wind = runif(1),  omega.vpd = runif(1), omega.rain1 = runif(1),omega.rain5 = runif(1), beta.chem3.2 = runif(1), beta.chem15 = runif(1), beta.vpd.day = runif(1), N = apply(ncap.Pleth, 1, max, na.rm=TRUE)+2)
}

#Parameters monitored 
parameters <- c("Ntotal","p0", "lambda0", "avail0", "sd.site","beta.chem3.2","beta.chem15","beta.vpd.day","sd.p","alpha.vis", "omega.temp", "omega.vpd", "omega.rain1","omega.rain5","c.hat1","bpv1","c.hat2","bpv2","fit.actual1","fit.sim1","fit.actual2","fit.sim2","N")

#MCMC settings
nc <- 3   ;   ni <- 500000   ;   nb <- 100000   ;   nt <- 1

#Run model
out.Pleth <- jagsUI(data, inits, parameters, "Pleth_model.txt", n.thin = nt,
                    n.chains = nc, n.burnin = nb, n.iter = ni, parallel = TRUE)

#View model results
print(out.Pleth, 3)



###  Model Code for stream breeding species ###

cat("
model {

# Prior distributions
p0 ~ dunif(0,1) #detection probability - intercept
alpha0 <- logit(p0) #detection probability - intercept on logit scale
sd.p ~ dunif(0, 2) #detection probability SD for random effect
tau.p <- 1 / (sd.p*sd.p) #detection probability precision for random effect

for (i in 1:nPlots){
for (j in 1:nVisits[i]){
eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
}
}

alpha.vis ~ dnorm(0, 0.37) #visibility effect on p

avail0 ~ dunif(0,1) #availability probability - intercept
omega0 <- logit(avail0) #availability probability - intercept on logit scale
omega.temp ~ dnorm(0, 0.37) #temp effect on avail
omega.vpd ~ dnorm(0, 0.37) #VPD effect on avail
omega.rain1 ~ dnorm(0, 0.37) #1 day precip effect on avail
omega.rain5 ~ dnorm(0, 0.37) #5 day precip effect on avail

lambda0 ~ dunif(0,50) #expected abundance - intercept
beta0 <- log(lambda0) #expected abundance - intercept on log scale 
sd.site ~ dunif(0, 2) #expected abundance SD for random effect
tau.site <- 1 / (sd.site*sd.site) #expected abundance precision for random effect

for (j in 1:nSites){
eps.lam[j] ~ dnorm(0, tau.site) #random site effect
}

beta.chem3.2 ~ dnorm(0, 0.01) #chemical effect on lambda
beta.chem15 ~ dnorm(0, 0.01) #chemical effect on lambda
beta.vpd.day ~ dnorm(0, 0.01) #VPD effect on lambda
beta.dist.stream ~ dnorm(0, 0.01) #distance to stream effect on lambda


# Models
for(i in 1:nPlots){ 

  # log-linear model for abundance:
   log(lambda[i])<- beta0 + beta.chem3.2*chem3.2[i] + beta.chem15*chem15[i] + beta.vpd.day*vpd.day[i] + beta.dist.stream*dist.stream[i] + eps.lam[site[i]]
   
   N[i] ~ dpois(lambda[i])             
   
  for (j in 1:nVisits[i]){
  
  # logit-linear model for availability:
   logit(omega[i,j]) <- omega0 + omega.temp*temp[i,j] + omega.vpd*vpd[i,j] + omega.rain1*rain1[i,j] + omega.rain5*rain5[i,j] 
   
   avail[i,j] ~ dbin(omega[i,j], N[i])    
   
  # logit-linear model for detection:
   logit(p[i,j]) <- alpha0 + alpha.vis*vis[i,j] + eps.p[i,j]
   
   # Conditional multinomial cell probabilities
   pi[i,1,j] <- p[i,j]
   pi[i,2,j] <- p[i,j]*(1-p[i,j])
   pi[i,3,j] <- p[i,j]*(1-p[i,j])*(1-p[i,j])
   pi[i,4,j] <- p[i,j]*(1-p[i,j])*(1-p[i,j])*(1-p[i,j])
   pi0[i,j] <- 1 - (pi[i,1,j] + pi[i,2,j] + pi[i,3,j] + pi[i,4,j]) #prob of not detecting
   pcap[i,j] <- 1 - pi0[i,j]
   for(p in 1:4){
      pic[i,p,j] <- pi[i,p,j] / pcap[i,j]
   }
         
   n[i,j] ~ dbin(pcap[i,j]*omega[i,j], N[i]) #model for the observed sample size
   y[i,1:4,j] ~ dmulti(pic[i,1:4,j], n[i,j]) #uses the conditional cell probabilities
 
   
   # Fit assessments: Chi-square test statistic and posterior predictive check
   n.pred[i,j] ~ dbin(pcap[i,j]*omega[i,j], N[i])
   y.pred[i, 1:4,j] ~ dmulti(pic[i,1:4,j], n[i,j]) 

    e1[i,1:4,j] <- pic[i,1:4,j] * n[i,j]
    chi2.actual1[i,1:4,j] <- pow((y[i,1:4,j]-e1[i,1:4,j]),2) / (e1[i,1:4,j]+e)
    chi2.sim1[i,1:4,j] <- pow((y.pred[i,1:4,j]-e1[i,1:4,j]),2) / (e1[i,1:4,j]+e)

    e2[i,j] <- pcap[i,j] * lambda[i]
    resid2[i,j] <- pow(pow(n[i,j], 0.5) - pow(e2[i,j], 0.5), 2)
    chi2.actual2[i,j] <- pow((n[i,j]-e2[i,j]),2) / (e2[i,j]+e)

    resid2.pred[i,j] <- pow(pow(n.pred[i,j], 0.5) - pow(e2[i,j], 0.5), 2)
    chi2.sim2[i,j] <- pow((n.pred[i,j]-e2[i,j]),2) / (e2[i,j]+e)

  }
}

Ntotal <- sum(N[])

for(i in 1:nPlots){
    temp.fit.actual1[i] <-  sum(chi2.actual1[i,1:4,1:nVisits[i]])
  }
  
  for(i in 1:nPlots){
    temp.fit.sim1[i] <-  sum(chi2.sim1[i,1:4,1:nVisits[i]])
  }

  fit.actual1 <- sum(temp.fit.actual1[1:nPlots]) #fit statisticfor actual data set observation model
  fit.sim1 <- sum(temp.fit.sim1[1:nPlots]) #fit statisticfor a fitting model observation model

  for(i in 1:nPlots){
    temp.fit.actual2[i] <-  sum(chi2.actual2[i,1:nVisits[i]])
  }
 
  for(i in 1:nPlots){
    temp.fit.sim2[i] <-  sum(chi2.sim2[i,1:nVisits[i]])
  }

  fit.actual2 <- sum(temp.fit.actual2[1:nPlots]) #fit statisticfor actual data set abundance model
  fit.sim2 <- sum(temp.fit.sim2[1:nPlots]) #fit statisticfor a fitting model abundance model

  c.hat1 <- fit.actual1 / fit.sim1 #c-hat estimate observation model
  bpv1 <- step(fit.sim1-fit.actual1) #Bayesian p-value observation model

  c.hat2 <- fit.actual2 / fit.sim2 #c-hat estimate abundance model
  bpv2 <- step(fit.sim2-fit.actual2) #Bayesian p-value abundance model

}
",fill=TRUE, file="stream_model.txt")


#Bundle data
data <- list(y = y.stream, nVisits = nVisits, nPlots=nPlots, nSites=max(Site),site=Site, vis=Vis, temp=Temp, vpd=VPD, rain1=Rain1,  rain5=Rain5, chem3.2=Chem3.2, chem15=Chem15, vpd.day=VPD.daymet, dist.stream=dist.stream, n = ncap.stream,e=0.001)  
str(data)                  # Good practice to always inspect your BUGS data

#Initial values 
inits <- function(){
  list (p0 = runif(1), avail0 = runif(1), lambda0 = runif(1,0,10), sd.site = runif(1), sd.p = runif(1), 
        alpha.vis = runif(1), omega.temp = runif(1), omega.wind = runif(1),  omega.vpd = runif(1), omega.rain1 = runif(1),omega.rain5 = runif(1), beta.chem3.2 = runif(1), beta.chem15 = runif(1), beta.vpd.day = runif(1), beta.dist.stream = runif(1), N = apply(ncap.stream, 1, max, na.rm=TRUE)+2)
}

#Parameters monitored
parameters <- c("Ntotal","p0", "lambda0", "avail0", "sd.site","beta.chem3.2","beta.chem15","beta.vpd.day","beta.dist.stream","sd.p","alpha.vis", "omega.temp", "omega.vpd", "omega.rain1","omega.rain5","c.hat1","bpv1","c.hat2","bpv2","fit.actual1","fit.sim1","fit.actual2","fit.sim2","N")

#MCMC settings
nc <- 3   ;   ni <- 500000   ;   nb <- 100000   ;   nt <- 1

#Run model
out.stream <- jagsUI(data, inits, parameters, "stream_model.txt", n.thin = nt,
                     n.chains = nc, n.burnin = nb, n.iter = ni, parallel = TRUE)

#View model results
print(out.stream, 3)



###  Model Code for D. aeneus/D. Wrighti ###

cat("
model {

# Prior distributions
p0 ~ dunif(0,1) #detection probability - intercept
alpha0 <- logit(p0) #detection probability - intercept on logit scale
sd.p ~ dunif(0, 2) #detection probability SD for random effect
tau.p <- 1 / (sd.p*sd.p) #detection probability precision for random effect

for (i in 1:nPlots){
for (j in 1:nVisits[i]){
eps.p[i,j] ~ dnorm(0, tau.p) #detection probability random site-visit effect
}
}

alpha.vis ~ dnorm(0, 0.37) #visibility effect on p

avail0 ~ dunif(0,1) #availability probability - intercept
omega0 <- logit(avail0) #availability probability - intercept on logit scale
omega.temp ~ dnorm(0, 0.37) #temp effect on avail
omega.vpd ~ dnorm(0, 0.37) #VPD effect on avail
omega.rain1 ~ dnorm(0, 0.37) #1 day precip effect on avail
omega.rain5 ~ dnorm(0, 0.37) #5 day precip effect on avail

lambda0 ~ dunif(0,50) #expected abundance - intercept
beta0 <- log(lambda0) #expected abundance - intercept on log scale 
sd.site ~ dunif(0, 2) #expected abundance SD for random effect
tau.site <- 1 / (sd.site*sd.site) #expected abundance precision for random effect

for (j in 1:nSites){
eps.lam[j] ~ dnorm(0, tau.site) #random site effect
}

beta.chem3.2 ~ dnorm(0, 0.01) #chemical effect on lambda
beta.chem15 ~ dnorm(0, 0.01) #chemical effect on lambda
beta.vpd.day ~ dnorm(0, 0.01) #VPD effect on lambda
beta.dist.stream ~ dnorm(0, 0.01) #distance to stream effect on lambda


# Models
for(i in 1:nPlots){ 

  # log-linear model for abundance:
   log(lambda[i])<- beta0 + beta.chem3.2*chem3.2[i] + beta.chem15*chem15[i] + beta.vpd.day*vpd.day[i] + beta.dist.stream*dist.stream[i] + eps.lam[site[i]]
   
   N[i] ~ dpois(lambda[i])             
   
  for (j in 1:nVisits[i]){
  
  # logit-linear model for availability:
   logit(omega[i,j]) <- omega0 + omega.temp*temp[i,j] + omega.vpd*vpd[i,j] + omega.rain1*rain1[i,j] + omega.rain5*rain5[i,j] 
   
   avail[i,j] ~ dbin(omega[i,j], N[i])    
   
  # logit-linear model for detection:
   logit(p[i,j]) <- alpha0 + alpha.vis*vis[i,j] + eps.p[i,j]
   
   # Conditional multinomial cell probabilities
   pi[i,1,j] <- p[i,j]
   pi[i,2,j] <- p[i,j]*(1-p[i,j])
   pi[i,3,j] <- p[i,j]*(1-p[i,j])*(1-p[i,j])
   pi[i,4,j] <- p[i,j]*(1-p[i,j])*(1-p[i,j])*(1-p[i,j])
   pi0[i,j] <- 1 - (pi[i,1,j] + pi[i,2,j] + pi[i,3,j] + pi[i,4,j]) #prob of not detecting
   pcap[i,j] <- 1 - pi0[i,j]
   for(p in 1:4){
      pic[i,p,j] <- pi[i,p,j] / pcap[i,j]
   }
         
   n[i,j] ~ dbin(pcap[i,j]*omega[i,j], N[i]) #model for the observed sample size
   y[i,1:4,j] ~ dmulti(pic[i,1:4,j], n[i,j]) #uses the conditional cell probabilities
   
    # Fit assessments: Chi-square test statistic and posterior predictive check
    n.pred[i,j] ~ dbin(pcap[i,j]*omega[i,j], N[i])
    y.pred[i, 1:4,j] ~ dmulti(pic[i,1:4,j], n[i,j]) 

    e1[i,1:4,j] <- pic[i,1:4,j] * n[i,j]
    chi2.actual1[i,1:4,j] <- pow((y[i,1:4,j]-e1[i,1:4,j]),2) / (e1[i,1:4,j]+e)
    chi2.sim1[i,1:4,j] <- pow((y.pred[i,1:4,j]-e1[i,1:4,j]),2) / (e1[i,1:4,j]+e)

    e2[i,j] <- pcap[i,j] * lambda[i]
    resid2[i,j] <- pow(pow(n[i,j], 0.5) - pow(e2[i,j], 0.5), 2)
    chi2.actual2[i,j] <- pow((n[i,j]-e2[i,j]),2) / (e2[i,j]+e)

    resid2.pred[i,j] <- pow(pow(n.pred[i,j], 0.5) - pow(e2[i,j], 0.5), 2)
    chi2.sim2[i,j] <- pow((n.pred[i,j]-e2[i,j]),2) / (e2[i,j]+e)

  }
}

Ntotal <- sum(N[])

for(i in 1:nPlots){
    temp.fit.actual1[i] <-  sum(chi2.actual1[i,1:4,1:nVisits[i]])
    }

  for(i in 1:nPlots){
    temp.fit.sim1[i] <-  sum(chi2.sim1[i,1:4,1:nVisits[i]])
    }

  fit.actual1 <- sum(temp.fit.actual1[1:nPlots]) #fit statisticfor actual data set observation model
  fit.sim1 <- sum(temp.fit.sim1[1:nPlots]) #fit statisticfor a fitting model observation model

  for(i in 1:nPlots){
    temp.fit.actual2[i] <-  sum(chi2.actual2[i,1:nVisits[i]])
    }
 
  for(i in 1:nPlots){
    temp.fit.sim2[i] <-  sum(chi2.sim2[i,1:nVisits[i]])
    }

  fit.actual2 <- sum(temp.fit.actual2[1:nPlots]) #fit statisticfor actual data set abundance model
  fit.sim2 <- sum(temp.fit.sim2[1:nPlots]) #fit statisticfor a fitting model abundance model

  c.hat1 <- fit.actual1 / fit.sim1 #c-hat estimate observation model
  bpv1 <- step(fit.sim1-fit.actual1) #Bayesian p-value observation model

  c.hat2 <- fit.actual2 / fit.sim2 #c-hat estimate abundance model
  bpv2 <- step(fit.sim2-fit.actual2) #Bayesian p-value abundance model

}
",fill=TRUE, file="Daene_Dwrig_model.txt")


#Bundle data
data <- list(y = y.Daene.Dwrig, nVisits = nVisits, nPlots=nPlots, nSites=max(Site),site=Site, vis=Vis, temp=Temp, vpd=VPD, rain1=Rain1, rain5=Rain5, chem3.2=Chem3.2, chem15=Chem15, vpd.day=VPD.daymet, dist.stream=dist.stream, n = ncap.Daene.Dwrig,e=0.001)  


#Initial values 
inits <- function(){
  list (p0 = runif(1), avail0 = runif(1), lambda0 = runif(1,0,10), sd.site = runif(1), sd.p = runif(1), 
        alpha.vis = runif(1), omega.temp = runif(1), omega.wind = runif(1),  omega.vpd = runif(1), omega.rain1 = runif(1),omega.rain5 = runif(1), beta.chem3.2 = runif(1), beta.chem15 = runif(1), beta.vpd.day = runif(1), beta.dist.stream = runif(1), N = apply(ncap.Daene.Dwrig, 1, max, na.rm=TRUE)+2)
}

#Parameters monitored
parameters <- c("Ntotal","p0", "lambda0", "avail0", "sd.site","beta.chem3.2","beta.chem15","beta.vpd.day","beta.dist.stream","sd.p","alpha.vis", "omega.temp", "omega.vpd", "omega.rain1","omega.rain5","c.hat1","bpv1","c.hat2","bpv2","fit.actual1","fit.sim1","fit.actual2","fit.sim2","N")

#MCMC settings
nc <- 3   ;   ni <- 500000   ;   nb <- 100000   ;   nt <- 1

#Run model
out.Daene.Dwrig <- jagsUI(data, inits, parameters, "Daene_Dwrig_model.txt", n.thin = nt,
                          n.chains = nc, n.burnin = nb, n.iter = ni, parallel = TRUE)

#View model results
print(out.Daene.Dwrig, 3)
