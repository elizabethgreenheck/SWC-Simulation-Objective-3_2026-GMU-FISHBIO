## ----setup, include=FALSE---------------------------------------------------------------------------------------------

if (!requireNamespace("formatR", quietly = TRUE)) {
  install.packages("formatR", repos = "https://cloud.r-project.org")
}
library(formatR)

.line_env <- new.env()
.line_env$line_num <- 1 

local({
  hook_source <- knitr::knit_hooks$get('source')
  knitr::knit_hooks$set(source = function(x, options) {
    # Reset line number for specific chunks
    if (!is.null(options$label) && options$label == "model_main") {
      .line_env$line_num <- 1
    }
    x_lines <- xfun::split_lines(x)
    n_lines <- length(x_lines)
    num_width <- max(nchar(as.character(.line_env$line_num + n_lines - 1)))
    x_lines <- sprintf("%*d %s ", num_width, (.line_env$line_num):(.line_env$line_num + n_lines - 1), x_lines)
    .line_env$line_num <- .line_env$line_num + n_lines
    hook_source(paste(x_lines, collapse = "\n"), options)
  })
})

knitr::opts_knit$set(global.line = TRUE)

knitr::opts_chunk$set(
  echo = TRUE,
  tidy.opts = list(width.cutoff = 60),
  tidy = TRUE,
  size = "footnotesize",
  class.source = "line-numbers"
)



## ----echo=FALSE, include=FALSE----------------------------------------------------------------------------------------
.line_env$line_num <- 1

## ----echo=TRUE, include=TRUE,results="hide",message=FALSE,warning=FALSE-----------------------------------------------
# Clear workspace
rm(list = ls())

# Required packages:
packs <- c("R2OpenBUGS","jagsUI","tidyverse","purrr","MCMCvis")

# Install packages
install.packages(packs, repos = "https://cloud.r-project.org")

# Load packages 
lapply(packs, library, character.only = TRUE)

# Setting a working directory

#setwd("yourworkingdirectory")


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# # Number of model states
# n.states <- 5
# # Number of model observations
# n.obs    <- 5
# # Number of released individuals (rows); vector or single value
# ind.sims <- c(50,100,150,500,1000)
# # Main stem detection probability
# p.MS     <- 0.9
# # Restoration detection probability (first occupancy)
# p.R      <- 0.9
# # Main stem detection probability (second occupancy)
# p.R.2    <- 0.9


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# # Total weeks monitored (columns), plus 2 transitions
# n.weeks       <- 1 + 6 + 1
# # Weeks it takes fish to enter restoration
# n.w.enter.R   <- 1
# # Weeks in the main stem before restoration (from entry)
# n.w.ms        <- 3
# # Last week fish may remain in restoration
# n.w.r         <- 4 + 1
# # Vector of weeks in the main stem, first occupancy
# n.weeks.MS    <- (n.w.enter.R+1):(n.w.ms+1)
# # Vector of weeks in restoration
# n.weeks.R     <- (n.w.enter.R+1):n.w.r
# # Vector of weeks in the main stem, second occupancy
# n.weeks.R.2   <- (max(n.weeks.R)+1):(n.weeks-1)
# # Week fish transition back to the main stem
# n.w.enter.R.2 <- (max(n.weeks.R)+1)


## ----echo=TRUE, include=TRUE, eval=FALSE,tidy=FALSE-------------------------------------------------------------------
# # M.MS is main-stem mortality, M.R is restoration mortality, T.R is transition to restoration
# # M.R.2 (second main-stem occupancy) held fixed at 0.05
# discrete_scenarios <- list(
#   S2 = c(M.MS = 0.25, M.R = 0.25, M.R.2 = 0.05, T.R = 0.25),
#   S5 = c(M.MS = 0.25, M.R = 0.25, M.R.2 = 0.05, T.R = 0.50),
#   S8 = c(M.MS = 0.25, M.R = 0.25, M.R.2 = 0.05, T.R = 0.75),
#   S1 = c(M.MS = 0.25, M.R = 0.15, M.R.2 = 0.05, T.R = 0.25),
#   S4 = c(M.MS = 0.25, M.R = 0.15, M.R.2 = 0.05, T.R = 0.50),
#   S7 = c(M.MS = 0.25, M.R = 0.15, M.R.2 = 0.05, T.R = 0.75),
#   S3 = c(M.MS = 0.25, M.R = 0.35, M.R.2 = 0.05, T.R = 0.25),
#   S6 = c(M.MS = 0.25, M.R = 0.35, M.R.2 = 0.05, T.R = 0.50),
#   S9 = c(M.MS = 0.25, M.R = 0.35, M.R.2 = 0.05, T.R = 0.75)
# )
# 
# # Converting discrete rates to instantaneous.
# # No proportional hazards in this model, so a simple equation applies
# # (see Model C for proportional hazards).
# instantaneous_scenarios <- lapply(discrete_scenarios, function(x) -log(1 - x))
# instantaneous_scenarios <- as.data.frame(instantaneous_scenarios)


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# Reps <- 100


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# CH <- list()
# CH.TRUE <- list()
# results <- list()


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# for(j in 1:Reps){
#   for(i in 1:length(ind.sims)){
#     for(s in 1:length(instantaneous_scenarios)){
# 
#       nind    <- ind.sims[i]
# 
#       # [1]-[4] are pulled by the order in discrete_scenarios
#       M.MS_I  <- as.numeric(instantaneous_scenarios[[s]][1])
#       M.R_I   <- as.numeric(instantaneous_scenarios[[s]][2])
#       M.R.2_I <- as.numeric(instantaneous_scenarios[[s]][3])
#       T.R_I   <- as.numeric(instantaneous_scenarios[[s]][4])
# 
#       sc_name <- names(instantaneous_scenarios)[s]
# 
#       # Week-specific rates. A vector is first set to (near)
#       # zero, then the periods in which the parameter can act
#       # are overwritten by uniformly distributing the
#       # instantaneous rate across those available weeks.
#       M.MS <- rep(1e-12, n.weeks)
#       M.MS[n.weeks.MS] <- M.MS_I / length(n.weeks.MS)
# 
#       M.R <- rep(1e-12, n.weeks)
#       M.R[n.weeks.R] <- M.R_I / length(n.weeks.R)
# 
#       M.R.2 <- rep(1e-12, n.weeks)
#       M.R.2[n.weeks.R.2] <- M.R.2_I / length(n.weeks.R)
# 
#       T.R <- rep(0, n.weeks)
#       T.R[n.w.enter.R] <- T.R_I / length(n.w.enter.R)
# 
#       # Forces (near) every restoration fish back to the
#       # Main stem instead of emigrating directly from restoration
#       T.MS <- rep(0, n.weeks)
#       T.MS[n.w.enter.R.2] <- 300 / length(n.w.enter.R)
# 
#       # Force everything to emigrate at period end
#       E.MS <- rep(0, n.weeks)
#       E.MS[max(n.weeks.MS)+1] <- 300
#       E.R <- rep(0, n.weeks)
#       E.R[max(n.weeks.R.2)+1] <- 300
# 
#       # Total hazard from MS (1st occ.): mortality + T.R + E.MS
#       Z.MS <- M.MS + T.R + E.MS
#       # Total hazard from R: mortality + return-to-MS
#       Z.R  <- M.R + T.MS
#       # Total hazard from MS (2nd occ.): mortality + emigration
#       Z.R.2  <- M.R.2 + E.R
#       Z.MS.mort   <- M.MS
#       Z.R.mort    <- M.R
#       Z.R.2.mort  <- M.R.2
# 
#       # Survival
#       S.MS        <- exp(-Z.MS)
#       S.R         <- exp(-Z.R)
#       S.R.2       <- exp(-Z.R.2)
#       S.MS.mort   <- exp(-Z.MS.mort)
#       S.R.mort    <- exp(-Z.R.mort)
#       S.R.2.mort  <- exp(-Z.R.2.mort)
# 
#       # Uniform detection probability across all weeks
#       p.MS.vec   <- rep(p.MS, n.weeks+1)
#       p.R.vec    <- rep(p.R,  n.weeks+1)
#       p.R.2.vec  <- rep(p.R.2,  n.weeks+1)
# 
#       # PSI.STATE: state-process (5 states)
#       PSI.STATE <- array(NA, dim=c(n.states, n.states, n.weeks))
#       for(t in 1:n.weeks){
#         PSI.STATE[,,t] <- matrix(c(
#           S.MS[t], T.R[t]*(1-S.MS[t])/Z.MS[t], 0,
#           E.MS[t]*(1-S.MS[t])/Z.MS[t], M.MS[t]*(1-S.MS[t])/Z.MS[t],
#           0, S.R[t], T.MS[t]*(1-S.R[t])/Z.R[t], 0,
#           M.R[t]*(1-S.R[t])/Z.R[t],
#           0, 0, S.R.2[t], E.R[t]*(1-S.R.2[t])/Z.R.2[t],
#           M.R.2[t]*(1-S.R.2[t])/Z.R.2[t],
#           0, 0, 0, 1, 0,
#           0, 0, 0, 0, 1
#         ), nrow = n.states, byrow = TRUE)
#       }
# 
#       # PSI.OBS: observation process (5 observations)
#       PSI.OBS <- array(NA, dim=c(n.states, n.obs, n.weeks+1))
#       for(t in 1:(n.weeks+1)){
#         PSI.OBS[,,t] <- matrix(c(
#           p.MS.vec[t], 0, 0, 0, 1-p.MS.vec[t],
#           0, p.R.vec[t], 0, 0, 1-p.R.vec[t],
#           0, 0, p.R.2.vec[t], 0, 1-p.R.2.vec[t],
#           0, 0, 0, 1, 0,
#           0, 0, 0, 0, 1
#         ), nrow = n.states, byrow = TRUE)
#       }
# 
#       # simul.ms creates CH.TRUE from PSI.STATE,
#       # and CH from PSI.OBS
#       simul.ms <- function(PSI.STATE, PSI.OBS, nind){
#         n.t.obs <- dim(PSI.STATE)[3] + 1
#         CH <- CH.TRUE <- matrix(NA, ncol = n.t.obs, nrow = nind)
#         CH[,1] <- CH.TRUE[,1] <- 1
#         for(i in 1:nind){
#           for(t in 2:n.t.obs){
#             state <- which(rmultinom(1, 1, PSI.STATE[CH.TRUE[i,t-1],,t-1]) == 1)
#             CH.TRUE[i,t] <- state
#             event <- which(rmultinom(1, 1, PSI.OBS[CH.TRUE[i,t],,t]) == 1)
#             CH[i,t] <- event
#           }
#         }
#         return(list(CH = CH, CH.TRUE = CH.TRUE))
#       }
# 
#       ms <- simul.ms(PSI.STATE, PSI.OBS, nind)
# 
#       # --- Named key so you always know what's in each CH ---
#       key <- paste0("rep", j, "_n", nind, "_", sc_name)
# 
#       CH[[key]]      <- ms$CH
#       CH.TRUE[[key]] <- ms$CH.TRUE
# 
#     } # s
#   } # i
# } # j


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# mod = function() {
#   # Priors
# 
#   # We estimate parameters at the week-specific level (t),
#   # using uninformative priors on the natural log scale
#   # rather than the response scale, for the same reasons
#   # given in Model A (Appendix S1).
#   for (t in 1:(Weeks)){
#     ln.M.MS[t] ~ dunif(-30,1)
#     M.MS[t] <- exp(ln.M.MS[t])
#     ln.M.R[t] ~ dunif(-30,1)
#     M.R[t] <- exp(ln.M.R[t])
#     ln.M.R.2[t] ~ dunif(-30,1)
#     M.R.2[t] <- exp(ln.M.R.2[t])
#     ln.T.R[t] ~ dunif(-30,1)
#     T.R[t] <- exp(ln.T.R[t])
#     ln.T.MS[t] ~ dunif(-30,1)
#     T.MS[t] <- exp(ln.T.MS[t])
#     ln.E.MS[t] ~ dunif(-30,1)
#     E.MS[t] <- exp(ln.E.MS[t])
#     ln.E.R[t] ~ dunif(-30,1)
#     E.R[t] <- exp(ln.E.R[t])
# 
#     # Loss from the main stem, 1st occupancy
#     Z.MS[t]      <- M.MS[t] + T.R[t] + E.MS[t]
#     Z.MS.true[t] <- M.MS[t]
#     # Loss from restoration
#     Z.R[t]       <- M.R[t] + T.MS[t]
#     Z.R.true[t]  <- M.R[t]
#     # Loss from the main stem, 2nd occupancy
#     Z.R.2[t]      <- M.R.2[t] + E.R[t]
#     Z.R.2.true[t] <- M.R.2[t]
# 
#     S.MS[t]      <- exp(-Z.MS[t])
#     S.MS.true[t] <- exp(-Z.MS.true[t])
#     S.R[t]       <- exp(-Z.R[t])
#     S.R.true[t]  <- exp(-Z.R.true[t])
#     S.R.2[t]       <- exp(-Z.R.2[t])
#     S.R.2.true[t]  <- exp(-Z.R.2.true[t])
#   } # t
# 
#   # Derived sums of instantaneous mortality. No proportional
#   # rates to worry about - mortality is not split into
#   # proportional parts in this model.
#   Z.MS.mort  <- sum(Z.MS.true[min.w.ms:max.d.ms])
#   Z.R.mort   <- sum(Z.R.true[min.w.r:max.d.r])
#   Z.R.2.mort <- sum(Z.R.2.true[min.w.r.2:max.d.r.2])
# 
#   S.MS.mort_D   <- exp(-Z.MS.mort)
#   S.R.mort_D    <- exp(-Z.R.mort)
#   S.R.2.mort_D  <- exp(-Z.R.2.mort)
# 
#   # total discrete mortality, each state
#   M.MS_D   <- 1 - exp(-Z.MS.mort)
#   M.R_D    <- 1 - exp(-Z.R.mort)
#   M.R.2_D  <- 1 - exp(-Z.R.2.mort)
# 
#   # Discrete transition & emigration rates
#   T.R_D  <- 1 - exp(-sum(T.R[max.d.t]))
#   T.MS_D <- 1 - exp(-sum(T.MS[max.d.t.ms]))
#   E.MS_D <- 1 - exp(-sum(E.MS[max.d.ms]))
#   E.R_D  <- 1 - exp(-sum(E.R[max.d.r.2]))
# 
#   # Cumulative loss for mortality
#   for(t in min.w.ms:max.d.ms){
#     M.MS.cum[t] <- sum(M.MS[min.w.ms:t])
#     M.MS.cum_D[t] <- 1 - exp(-M.MS.cum[t])
#   }
#   for(t in min.w.r:max.d.r){
#     M.R.cum[t] <- sum(M.R[min.w.r:t])
#     M.R.cum_D[t] <- 1 - exp(-M.R.cum[t])
#   }
#   for(t in min.w.r.2:max.d.r.2){
#     M.R.2.cum[t] <- sum(M.R.2[min.w.r.2:t])
#     M.R.2.cum_D[t] <- 1 - exp(-M.R.2.cum[t])
#   }
# 
#   # Detection probability
#   # 100% of fish detected on week 1
#   p.MS[1]  <- 1
#   p.R[1]   <- 1
#   p.R.2[1] <- 1
#   for (t in 2:(Weeks+1)){
#     p.MS[t]  ~ dunif(0, 1)
#     p.R[t]   ~ dunif(0, 1)
#     p.R.2[t] ~ dunif(0, 1)
#   } # t
# 
#   # Define state-transition (ps) and observation (po) matrices.
#   for (i in 1:nFish){
#     # Define probabilities of State (t+1) given State (t).
#     # First index is state, last index is observed.
# 
#     # 1 = alive in main stem (1st occupancy)
#     # 2 = alive in restoration
#     # 3 = alive in main stem (2nd occupancy)
#     # 4 = emigration
#     # 5 = dead (all mortality sources)
# 
#     for (t in first[i]:(last[i]-1)){
#       ps[1,i,t,1] <- S.MS[t] # main-stem fish remains alive
#       ps[1,i,t,2] <- T.R[t]*(1-S.MS[t])/Z.MS[t]
#       # main-stem fish enters restoration
#       ps[1,i,t,3] <- 0
#       ps[1,i,t,4] <- E.MS[t]*(1-S.MS[t])/Z.MS[t]
#       # main-stem fish emigrates out of system
#       ps[1,i,t,5] <- M.MS[t]*(1-S.MS[t])/Z.MS[t]
#       # main-stem fish dies of unknown causes
# 
#       ps[2,i,t,1] <- 0 # restoration fish remains alive
#       ps[2,i,t,2] <- S.R[t]
#       ps[2,i,t,3] <- T.MS[t]*(1-S.R[t])/Z.R[t]
#       # restoration fish returns to the main stem
#       ps[2,i,t,4] <- 0
#       ps[2,i,t,5] <- M.R[t]*(1-S.R[t])/Z.R[t]
#       # restoration fish dies of unknown causes
# 
#       ps[3,i,t,1] <- 0
#       ps[3,i,t,2] <- 0
#       ps[3,i,t,3] <- S.R.2[t]
#       # main-stem fish (2nd occ.) remains alive
#       ps[3,i,t,4] <- E.R[t]*(1-S.R[t])/Z.R[t]
#       # main-stem fish (2nd occ.) emigrates
#       ps[3,i,t,5] <- M.R.2[t]*(1-S.R[t])/Z.R[t]
#       # main-stem fish (2nd occ.) dies of unknown causes
# 
#       ps[4,i,t,1] <- 0
#       ps[4,i,t,2] <- 0
#       ps[4,i,t,3] <- 0
#       ps[4,i,t,4] <- 1
#       # emigrated fish remains emigrated
#       ps[4,i,t,5] <- 0
# 
#       ps[5,i,t,1] <- 0
#       ps[5,i,t,2] <- 0
#       ps[5,i,t,3] <- 0
#       ps[5,i,t,4] <- 0
#       ps[5,i,t,5] <- 1
#       # dead fish remains dead
#     } # t
#     for (t in first[i]:(last[i])){
#       # Define probabilities of Observed (t) given State (t).
#       # First index is state, last index is observed.
#       po[1,i,t,1] <- p.MS[t]
#       # main-stem fish (1st occ.) is detected alive
#       po[1,i,t,2] <- 0
#       po[1,i,t,3] <- 0
#       po[1,i,t,4] <- 0
#       po[1,i,t,5] <- 1-p.MS[t]
#       # main-stem fish (1st occ.) is not detected
# 
#       po[2,i,t,1] <- 0
#       po[2,i,t,2] <- p.R[t]
#       # restoration fish is detected alive
#       po[2,i,t,3] <- 0
#       po[2,i,t,4] <- 0
#       po[2,i,t,5] <- 1-p.R[t]
#       # restoration fish is not detected
# 
#       po[3,i,t,1] <- 0
#       po[3,i,t,2] <- 0
#       po[3,i,t,3] <- p.R.2[t]
#       # main-stem fish (2nd occ.) is detected alive
#       po[3,i,t,4] <- 0
#       po[3,i,t,5] <- 1-p.R.2[t]
# 
#       # main-stem fish (2nd occ.) is not detected
#       po[4,i,t,1] <- 0
#       po[4,i,t,2] <- 0
#       po[4,i,t,3] <- 0
#       po[4,i,t,4] <- 1
#       # emigrated fish remains emigrated
#       po[4,i,t,5] <- 0
# 
#       po[5,i,t,1] <- 0
#       po[5,i,t,2] <- 0
#       po[5,i,t,3] <- 0
#       po[5,i,t,4] <- 0
#       po[5,i,t,5] <- 1
#       # dead fish remains dead
#     } # t
#   } # i
# 
#   # Likelihood process
#   for (i in 1:nFish){
#     # Individuals are alive at first occasion in study
#     z[i,first[i]] <- 1
#     for (t in (first[i]+1):last[i]){
#       # State process: draw State (t) given State (t-1)
#       z[i,t] ~ dcat(ps[z[i,t-1], i, t-1,])
#     } # t
#     for (t in first[i]:last[i]){
#       # Observation process: draw Observed (t) given State (t)
#       y[i,t] ~ dcat(po[z[i,t], i, t,])
#     } # t
#   } # i
# } # final bracket


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# # Write model to a text file
# model.file = "model.b.txt"
# R2OpenBUGS::write.model(mod, model.file)
# 
# # Vector to record the start & end time of each model run.
# starttime <- vector("list",length(CH.TRUE))
# endtime <- vector("list",length(CH.TRUE))
# 
# # Vector to store model outputs
# jagssummary <- vector("list",length(CH.TRUE))
# # Vector to store per-combo runtimes as a data frame
# runtime_list <- vector("list",length(CH.TRUE))
# # Vector to store per-combo true-state fish counts
# nfish_list <- vector("list",length(CH.TRUE))


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# for(idx in 1:length(CH.TRUE)){
#   ch <- CH[idx]
#   ch <- ch[[1]]
#   ch.true <- CH.TRUE[idx]
#   ch.true <- ch.true[[1]]
#   key <- names(CH.TRUE[idx])
#   y=ch
#   nFish=dim(ch)[1]
#   Weeks=dim(ch)[2]-1
#   first <- numeric()
#   for (i in 1:dim(y)[1]) {
#     first[i] <-min(which(y[i,]!= 0))} # i
#   last <-numeric()
#   for (i in 1:dim(y)[1]) {
#     last[i] <-max(which(y[i,]!= 0))} # i
#   f <- first
#   l <- last
# 
#   min.w.t    <- min(n.w.enter.R)
#   max.d.t    <- max(n.w.enter.R)
#   min.w.t.ms <- min(n.w.enter.R.2)
#   max.d.t.ms <- max(n.w.enter.R.2)
#   min.w.ms   <- min(n.weeks.MS)
#   max.d.ms   <- max(n.weeks.MS)
#   min.w.r    <- min(n.weeks.R)
#   max.d.r    <- max(n.weeks.R)
#   min.w.r.2  <- min(n.weeks.R.2)
#   max.d.r.2  <- max(n.weeks.R.2)
# 
#   # Initial-value function; aids model speed by setting
#   # rules for how the unobserved state should be "back-filled".
#   ms.init.z <- function(y, f) {
#     y.iv <- y
#     y.iv[y.iv==5] <- NA
# 
#     for(i in 1:nrow(y.iv)){
#       # Not detected dead or dispersed; init as alive
#       if(max(y.iv[i,],na.rm=TRUE)==1){
#         y.iv[i,(f[i]+1):l[i]] <- 1}
# 
#       if(max(y.iv[i,],na.rm=TRUE)==2){
#         m <- min(which(y.iv[i,]==2))
#         if(m>(f[i]+1)){
#           y.iv[i, (f[i]+1):(m-1)] <- 1
#           y.iv[i, m:l[i]] <- 2
#         }else{y.iv[i, m:l[i]] <- 2}
#       }
# 
#       if(max(y.iv[i,],na.rm=TRUE)==3 &
#          (any(y.iv[i,] ==2, na.rm=TRUE)==FALSE)){
#         m <- min(which(y.iv[i,]==3))
#         if(m>(f[i]+1)){
#           y.iv[i, (f[i]+1):(m-1)] <- 1
#           y.iv[i, m:l[i]] <- 3
#         }else{y.iv[i, m:l[i]] <- 3}
#       }
# 
#       # Emigration w/o a restoration sighting;
#       # init as 1 then 4 (skipping states 2, 3)
#       if(max(y.iv[i,],na.rm=TRUE)==4 &
#          (any(y.iv[i,] ==2, na.rm=TRUE)==FALSE)){
#         m <- min(which(y.iv[i,]==4))
#         if(m>(f[i]+1)){
#           y.iv[i, (f[i]+1):(m-1)] <- 1
#           y.iv[i, m:l[i]] <- 4
#         }else{y.iv[i, m:l[i]] <- 4}
#       }
# 
#       if(max(y.iv[i,],na.rm=TRUE)==3 &
#          any(y.iv[i,] == 2, na.rm=TRUE)){
#         m1 <- min(which(y.iv[i,]==2))
#         m2 <- max(which(y.iv[i,]==2))
#         m3 <- min(which(y.iv[i,]==3))
#         y.iv[i, (f[i]+1):(m1-1)] <- 1
#         y.iv[i, m1:m2] <- 2
#         y.iv[i,m2:m3] <- 2
#         y.iv[i, m3:l[i]] <- 3
#       }
# 
#       # Restoration fish can no longer transition directly
#       # to "emigrated" (ps[2,4] = 0). They must pass back
#       # through the main stem (state 3) first, so fill the
#       # gap between the last restoration sighting and the
#       # first emigration sighting with state 3 instead.
#       if(max(y.iv[i,],na.rm=TRUE)==4 &
#          any(y.iv[i,] == 2, na.rm=TRUE)){
#         m1 <- min(which(y.iv[i,]==2))
#         m2 <- max(which(y.iv[i,]==2))
#         m3 <- min(which(y.iv[i,]==4))
#         y.iv[i, (f[i]+1):(m1-1)] <- 1
#         y.iv[i, m1:m2] <- 2
#         y.iv[i, (m2+1):m3] <- 3
#         y.iv[i, m3:l[i]] <- 4
#       }
#     }
# 
#     for (i in 1:dim(y.iv)[1]){y.iv[i,1:f[i]] <- NA}
#     return(y.iv)
#   }
# 
#   jags.inits <- function() {
#     list(
#       ln.M.MS  = runif(Weeks, -30, 1),
#       ln.M.R   = runif(Weeks, -30, 1),
#       ln.M.R.2 = runif(Weeks, -30, 1),
#       ln.T.R   = runif(Weeks, -30, 1),
#       ln.T.MS  = runif(Weeks, -30, 1),
#       ln.E.MS  = runif(Weeks, -30, 1),
#       ln.E.R   = runif(Weeks, -30, 1),
#       z = ms.init.z(y, f)
#     )
#   }
# 
#   # Parameters to monitor during model run.
#   params <- c(
#     # Time-specific instantaneous rates
#     "M.MS", "M.R", "M.R.2", "T.R", "T.MS", "E.MS", "E.R",
#     # Time-specific total mortality
#     "Z.MS", "Z.MS.true", "Z.R", "Z.R.true", "Z.R.2", "Z.R.2.true",
#     # Time-specific survival
#     "S.MS", "S.MS.true", "S.R", "S.R.true", "S.R.2", "S.R.2.true",
#     # Total mortality
#     "Z.MS.mort", "Z.R.mort", "Z.R.2.mort",
#     # Total survival (discrete)
#     "S.MS.mort_D", "S.R.mort_D", "S.R.2.mort_D",
#     # Period cause-specific discrete estimates
#     "M.MS_D", "M.R_D", "M.R.2_D", "T.R_D", "T.MS_D", "E.MS_D", "E.R_D",
#     # Cumulative mortality
#     "M.MS.cum", "M.R.cum", "M.R.2.cum",
#     "M.MS.cum_D", "M.R.cum_D", "M.R.2.cum_D",
#     # Detection probability
#     "p.MS", "p.R", "p.R.2"
#   )
# 
#   jags.data<-list(y=y,nFish=nFish,first=first,last=last,Weeks=Weeks,
#                   min.w.t=min.w.t, min.w.ms=min.w.ms, min.w.r=min.w.r,
#                   max.d.t=max.d.t, max.d.ms=max.d.ms, max.d.r=max.d.r,
#                   min.w.t.ms=min.w.t.ms, max.d.t.ms=max.d.t.ms,
#                   min.w.r.2=min.w.r.2, max.d.r.2=max.d.r.2)
#   # Run model in JAGS.
#   starttime[[idx]] <- Sys.time() # record start time
#   jagsfit <- jagsUI::autojags(data=jags.data, inits=jags.inits,
#         parameters.to.save=params, model.file,n.chains=3,
#         n.adapt=NULL, iter.increment=5000, n.burnin=10000,
#         n.thin=1,save.all.iter=FALSE, modules=c('glm'),
#         parallel=TRUE,DIC=FALSE, store.data=FALSE, codaOnly=FALSE,
#         bugs.format=FALSE, Rhat.limit=1.05, max.iter=500000, verbose=TRUE)
#   endtime[[idx]] <- Sys.time() # record end time
# 
#   # For quantiles & parameter extracts
#   quantiles   <- c(0.025,0.25,0.5,0.75,0.975)
# 
#   sum_out <- MCMCsummary(
#     jagsfit,
#     params = params,
#     ISB    = TRUE,
#     exact  = TRUE,
#     probs  = quantiles,
#     round  = 8
#   ) %>%
#     rownames_to_column("model") %>%
#     mutate(
#       parameter = str_extract(model, "^[^\\[]+"),
#       week    = as.integer(str_extract(model, "(?<=\\[)\\d+(?=\\])"))
#     ) %>%
#     mutate(periodtype = case_when(is.na(week) ~ "summed total",
#                                   week >= 1 ~ "daily total")) %>%
#     mutate(model = key)
# 
#   jagssummary[[idx]] <- sum_out
# 
#   # Runtimes
#   runtime_list[[idx]] <- tibble(
#     starttime = as.POSIXct(starttime[[idx]]),
#     endtime   = as.POSIXct(endtime[[idx]]),
#     model     = key
#   ) %>% mutate(runtime_seconds = as.POSIXct(endtime) - as.POSIXct(starttime))
# 
#   # True-state fish counts
#   df <- as.data.frame(ch.true)
#   nfish_list[[idx]] <- df %>%
#     mutate(fishid = rownames(df)) %>%
#     pivot_longer(cols = -fishid) %>%
#     group_by(fishid) %>%
#     arrange(fishid, name) %>%
#     mutate(nextstate = lead(value, n = 1)) %>%
#     mutate(parameter = case_when(
#       value == 1 & nextstate == 1 ~ "S.MS",
#       value == 1 & nextstate == 2 ~ "T.R",
#       value == 1 & nextstate == 4 ~ "E.MS",
#       value == 1 & nextstate == 5 ~ "M.MS",
#       value == 2 & nextstate == 2 ~ "S.R",
#       value == 2 & nextstate == 3 ~ "T.MS",
#       value == 2 & nextstate == 5 ~ "M.R",
#       value == 3 & nextstate == 3 ~ "S.R.2",
#       value == 3 & nextstate == 4 ~ "E.R",
#       value == 3 & nextstate == 5 ~ "M.R.2"
#     )) %>%
#     fill(parameter) %>%
#     ungroup() %>%
#     group_by(parameter, name) %>%
#     mutate(n = n_distinct(fishid),
#            week = as.numeric(str_replace_all(name, "V", ""))) %>%
#     distinct(week, parameter, n) %>%
#     mutate(model = key)
# 
# } # idx


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# save.image('appendix.b.RData')


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# jagssummary_ <- bind_rows(jagssummary)
# runtimes     <- bind_rows(runtime_list)
# nfish        <- bind_rows(nfish_list)
# 
# jagssummary_ <- jagssummary_ %>%
#   mutate(sep = model) %>%
#   separate(sep, c("Rep", "nind", "scenario"), sep = "_") %>%
#   mutate(ID = case_when(
#     grepl("_D", parameter) ~ "Discrete",
#     grepl("p.", parameter) ~ "Discrete",
#     TRUE ~ "Instantaneous"
#   ))
# jagssummary_$parameter <- str_replace_all(jagssummary_$parameter, "_D", "")
# 
# # True (simulated) discrete values, by scenario
# true_vals_D <- purrr::imap_dfr(discrete_scenarios, ~{
#   tibble(scenario = .y, parameter = names(.x), true_value = as.numeric(.x))
# }) %>% mutate(week = NA, ID = "Discrete")
# # True instantaneous values
# # (no proportional hazards in this model)
# true_vals_I <- true_vals_D %>%
#   mutate(true_value = -log(1 - true_value), ID = "Instantaneous")
# true_vals <- full_join(true_vals_D, true_vals_I)
# 
# # Spread each scenario's total true value evenly across the
# # weeks that parameter is active, to compare against the
# # model's week-specific ("daily total") estimates.
# daily_scenarios <- true_vals %>%
#   select(-week) %>%
#   rename(total_value = true_value) %>%
#   mutate(weeks = case_when(
#       parameter == "M.MS" ~ list(n.weeks.MS),
#       parameter == "M.R"  ~ list(n.weeks.R),
#       parameter == "M.R.2"  ~ list(n.weeks.R.2),
#       parameter == "T.R"  ~ list(n.w.enter.R)
#     )
#   ) %>%
#   unnest(weeks) %>%
#   group_by(scenario, parameter) %>%
#   mutate(true_value = total_value / n()) %>%
#   ungroup() %>%
#   select(scenario, week = weeks, parameter, true_value, ID)
# 
# # Cumulative true values, to compare against
# # M.MS.cum / M.R.cum / M.R.2.cum
# daily_scenarios_cum <- daily_scenarios %>%
#   filter(parameter %in% c("M.MS", "M.R", "M.R.2")) %>%
#   group_by(scenario, parameter) %>%
#   arrange(scenario, parameter, week) %>%
#   mutate(true_value = cumsum(true_value),
#          parameter = case_when(parameter == "M.MS" ~ "M.MS.cum",
#                                 parameter == "M.R" ~ "M.R.cum",
#                                 parameter == "M.R.2" ~ "M.R.2.cum"))
# 
# # M.MS/M.R/M.R.2/T.R are estimated by JAGS as a "daily
# # total" for every week 1:n.weeks, but the block above only
# # defines a true_value over each parameter's restricted
# # "active" window. Outside that window the true value is 0
# # (the process isn't occurring then), so fill those weeks in
# # explicitly rather than leaving them unmatched (and hence
# # NA) in the join below.
# daily_scenarios_full <- daily_scenarios %>%
#   complete(nesting(scenario, ID), parameter,
#            week = 1:n.weeks, fill = list(true_value = 0))
# 
# true_vals_all <- rbind(true_vals, daily_scenarios_full, daily_scenarios_cum)
# 
# jagssummary_ <- jagssummary_ %>%
#   left_join(true_vals_all)
# 
# # Detection probability true values: 1 on week 1 (release),
# # then the fixed p.MS/p.R/p.R.2 value for all other weeks.
# is.pMS.wk1  <- jagssummary_$parameter == "p.MS" &
#   jagssummary_$week == 1
# is.pR.wk1   <- jagssummary_$parameter == "p.R" &
#   jagssummary_$week == 1
# is.pR2.wk1  <- jagssummary_$parameter == "p.R.2" &
#   jagssummary_$week == 1
# is.pMS.wkN  <- jagssummary_$parameter == "p.MS" &
#   jagssummary_$week != 1
# is.pR.wkN   <- jagssummary_$parameter == "p.R" &
#   jagssummary_$week != 1
# is.pR2.wkN  <- jagssummary_$parameter == "p.R.2" &
#   jagssummary_$week != 1
# 
# jagssummary_$true_value[is.pMS.wk1] <- 1
# jagssummary_$true_value[is.pR.wk1]  <- 1
# jagssummary_$true_value[is.pR2.wk1] <- 1
# jagssummary_$true_value[is.pMS.wkN] <- p.MS
# jagssummary_$true_value[is.pR.wkN]  <- p.R
# jagssummary_$true_value[is.pR2.wkN] <- p.R.2
# 
# # Write out the three flat files
# jagssummary_ %>% write_csv("jagssummary_appendixb.csv")
# runtimes     %>% write_csv("runtimes_appendixb.csv")
# nfish        %>% write_csv("nfish_appendixb.csv")

