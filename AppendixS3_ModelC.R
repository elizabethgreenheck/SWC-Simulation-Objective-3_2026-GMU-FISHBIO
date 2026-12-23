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
# # Restoration detection probability
# p.R      <- 0.9


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# # Total weeks monitored (columns), plus 2 transitions
# n.weeks     <- 1 + 1 + 4
# # Weeks it takes fish to enter restoration
# n.w.enter.R <- 1
# # Weeks that fish are in the main stem (from entry time)
# n.w.ms      <- 2
# # Vector of weeks in the main stem
# # (entry through n.w.ms)
# n.weeks.MS  <- (n.w.enter.R+1):(n.w.ms+1)
# # Vector of weeks in the restoration area
# # (entry through study end)
# n.weeks.R   <- (n.w.enter.R+1):(n.weeks-1)


## ----echo=TRUE, include=TRUE, eval=FALSE,tidy=FALSE-------------------------------------------------------------------
# # M.MS is main-stem unk mortality, M.R is restoration unk mortality,
# # P.MS is main-stem predation mortality, P.R is restoration predation mortality
# # T.R is transition to restoration
# discrete_scenarios <- list(
#   S2 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.10, P.R = 0.15, T.R = 0.25),
#   S5 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.10, P.R = 0.15, T.R = 0.50),
#   S8 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.10, P.R = 0.15, T.R = 0.75),
#   S1 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.05, P.R = 0.10, T.R = 0.25),
#   S4 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.05, P.R = 0.10, T.R = 0.50),
#   S7 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.05, P.R = 0.10, T.R = 0.75),
#   S3 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.15, P.R = 0.20, T.R = 0.25),
#   S6 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.15, P.R = 0.20, T.R = 0.50),
#   S9 = c(M.MS = 0.10, P.MS = 0.15, M.R = 0.15, P.R = 0.20, T.R = 0.75)
# )


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# Reps <- 100


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# CH <- list()
# CH.TRUE <- list()
# results <- list()


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# for(j in 1:Reps){
#   for(i in 1:length(ind.sims)){
#     for(s in 1:length(discrete_scenarios)){
# 
#       nind    <- ind.sims[i]
# 
#       # [1]-[5] are pulled by the order in discrete_scenarios
#       M.MS_D <- as.numeric(discrete_scenarios[[s]][1])
#       P.MS_D <- as.numeric(discrete_scenarios[[s]][2])
#       M.R_D  <- as.numeric(discrete_scenarios[[s]][3])
#       P.R_D  <- as.numeric(discrete_scenarios[[s]][4])
#       T_D    <- as.numeric(discrete_scenarios[[s]][5])
# 
#       sc_name <- names(discrete_scenarios)[s]
# 
#       # Proportional-hazards conversion: M and P share the
#       # same total-mortality hazard within each reach, so
#       # first find the combined discrete probability, convert
#       # THAT to a single instantaneous hazard, then split the
#       # instantaneous hazard back out in proportion to each
#       # cause's share of the discrete probability.
#       A.MS <- P.MS_D + M.MS_D
#       A.R  <- P.R_D + M.R_D
# 
#       Z.MS <- -log(1 - A.MS)
#       Z.R  <- -log(1 - A.R)
# 
#       M.MS_I <- M.MS_D * Z.MS / A.MS
#       P.MS_I <- P.MS_D * Z.MS / A.MS
# 
#       M.R_I <- M.R_D * Z.R / A.R
#       P.R_I <- P.R_D * Z.R / A.R
# 
#       # T is not a competing mortality cause, so the simple
#       # discrete-to-instantaneous equation applies (as in Model A)
#       T_I <- -log(1 - T_D)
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
#       P.MS <- rep(1e-12, n.weeks)
#       P.MS[n.weeks.MS] <- P.MS_I / length(n.weeks.MS)
# 
#       P.R <- rep(1e-12, n.weeks)
#       P.R[n.weeks.R] <- P.R_I / length(n.weeks.R)
# 
#       T.R <- rep(0, n.weeks)
#       T.R[n.w.enter.R] <- T_I / length(n.w.enter.R)
# 
#       # Force everything to emigrate at period end
#       E.MS <- rep(0, n.weeks)
#       E.MS[max(n.weeks.MS)+1] <- 300
#       E.R <- rep(0, n.weeks)
#       E.R[max(n.weeks.R)+1] <- 300
# 
#       # Total hazard from MS: both mortality causes +
#       # transition + emigration
#       Z.MS <- M.MS + P.MS + T.R + E.MS
#       # Total hazard from R
#       Z.R  <- M.R + P.R + E.R
# 
#       # Mortality-only hazard (both causes combined)
#       Z.MS.mort <- M.MS + P.MS
#       Z.R.mort  <- M.R + P.R
#       S.MS <- exp(-Z.MS)
#       S.R  <- exp(-Z.R)
#       S.MS.mort <- exp(-Z.MS.mort)
#       S.R.mort  <- exp(-Z.R.mort)
# 
#       # Uniform detection probability across all weeks
#       p.MS.vec <- rep(p.MS, n.weeks+1)
#       p.R.vec  <- rep(p.R,  n.weeks+1)
# 
#       # PSI.STATE: state-process (5 states, mortality split
#       # into predation [4] and other-mortality [5])
#       PSI.STATE <- array(NA, dim=c(n.states, n.states, n.weeks))
#       for(t in 1:n.weeks){
#         PSI.STATE[,,t] <- matrix(c(
#           S.MS[t], T.R[t]*(1-S.MS[t])/Z.MS[t], E.MS[t]*(1-S.MS[t])/Z.MS[t],
#           P.MS[t]*(1-S.MS[t])/Z.MS[t], M.MS[t]*(1-S.MS[t])/Z.MS[t],
#           0,S.R[t],E.R[t]*(1-S.R[t])/Z.R[t],P.R[t]*(1-S.R[t])/Z.R[t],
#           M.R[t]*(1-S.R[t])/Z.R[t],
#           0, 0, 1, 0, 0,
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
#           0, 0, 1, 0, 0,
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
# 
#     ln.P.MS[t] ~ dunif(-30,1)
#     P.MS[t] <- exp(ln.P.MS[t])
#     ln.P.R[t] ~ dunif(-30,1)
#     P.R[t] <- exp(ln.P.R[t])
# 
#     ln.T.R[t] ~ dunif(-30,1)
#     T.R[t] <- exp(ln.T.R[t])
# 
#     ln.E.MS[t] ~ dunif(-30,1)
#     E.MS[t] <- exp(ln.E.MS[t])
#     ln.E.R[t] ~ dunif(-30,1)
#     E.R[t] <- exp(ln.E.R[t])
# 
#     # Loss from the main stem (both mortality causes)
#     Z.MS[t]      <- M.MS[t] + P.MS[t] + T.R[t] + E.MS[t]
#     Z.MS.true[t] <- M.MS[t] + P.MS[t]
#     # Loss from the restoration area
#     Z.R[t]       <- M.R[t] + P.R[t] + E.R[t]
#     Z.R.true[t]  <- M.R[t] + P.R[t]
# 
#     S.MS[t]      <- exp(-Z.MS[t])
#     S.MS.true[t] <- exp(-Z.MS.true[t])
#     S.R[t]       <- exp(-Z.R[t])
#     S.R.true[t]  <- exp(-Z.R.true[t])
#   } # t
# 
#   # Derived sums of instantaneous mortality (both causes)
#   Z.MS.mort <- sum(Z.MS.true[min.w.ms:max.d.ms])
#   Z.R.mort  <- sum(Z.R.true[min.w.r:max.d.r])
# 
#   S.MS.mort_D <- exp(-Z.MS.mort)
#   S.R.mort_D  <- exp(-Z.R.mort)
# 
#   # Discrete total mortality, by reach
#   A.MS.mort <- 1 - exp(-Z.MS.mort)
#   A.R.mort  <- 1 - exp(-Z.R.mort)
# 
#   # Cause-specific discrete mortality: total discrete
#   # mortality is partitioned between M and P in proportion
#   # to their share of the summed instantaneous hazard - the
#   # same proportional-hazards logic used during simulation.
#   M.MS_D <- (sum(M.MS[min.w.ms:max.d.ms]) * A.MS.mort) / Z.MS.mort
#   M.R_D  <- (sum(M.R[min.w.r:max.d.r]) * A.R.mort) / Z.R.mort
# 
#   P.MS_D <- (sum(P.MS[min.w.ms:max.d.ms]) * A.MS.mort) / Z.MS.mort
#   P.R_D  <- (sum(P.R[min.w.r:max.d.r]) * A.R.mort) / Z.R.mort
# 
#   # Discrete T.R, E.MS, and E.R - not competing mortality
#   # causes, so no proportional-loss accounting needed.
#   T.R_D  <- 1 - exp(-sum(T.R[max.d.t]))
#   E.MS_D <- 1 - exp(-sum(E.MS[max.d.ms]))
#   E.R_D  <- 1 - exp(-sum(E.R[max.d.r]))
# 
#   # Cumulative loss for mortality, split by cause
#   for(t in min.w.ms:max.d.ms){
#     Z.MS.mort.cum[t] <- sum(Z.MS.true[min.w.ms:t])
#     A.MS.mort.cum[t] <- 1 - exp(-Z.MS.mort.cum[t])
# 
#     M.MS.cum[t]   <- sum(M.MS[min.w.ms:t])
#     M.MS.cum_D[t] <- (sum(M.MS[min.w.ms:t]) * A.MS.mort.cum[t]) / Z.MS.mort.cum[t]
# 
#     P.MS.cum[t]   <- sum(P.MS[min.w.ms:t])
#     P.MS.cum_D[t] <- (sum(P.MS[min.w.ms:t]) * A.MS.mort.cum[t]) / Z.MS.mort.cum[t]
#   }
#   for(t in min.w.r:max.d.r){
#     Z.R.mort.cum[t] <- sum(Z.R.true[min.w.r:t])
#     A.R.mort.cum[t] <- 1 - exp(-Z.R.mort.cum[t])
# 
#     M.R.cum[t]   <- sum(M.R[min.w.r:t])
#     M.R.cum_D[t] <- (sum(M.R[min.w.r:t]) * A.R.mort.cum[t]) / Z.R.mort.cum[t]
# 
#     P.R.cum[t]   <- sum(P.R[min.w.r:t])
#     P.R.cum_D[t] <- (sum(P.R[min.w.r:t]) * A.R.mort.cum[t]) / Z.R.mort.cum[t]
#   }
# 
#   # Detection probability
#   # 100% of fish detected on week 1
#   p.MS[1] <- 1
#   p.R[1]  <- 1
#   for (t in 2:(Weeks+1)){
#     p.MS[t] ~ dunif(0, 1)
#     p.R[t]  ~ dunif(0, 1)
#   } # t
# 
#   # Define state-transition (ps) and observation (po) matrices.
#   for (i in 1:nFish){
#     # Define probabilities of State (t+1) given State (t).
#     # First index is state, last index is observed.
# 
#     # 1 = alive in main stem
#     # 2 = alive in restoration
#     # 3 = emigration
#     # 4 = dead (predation)
#     # 5 = dead (all unknown mortality)
# 
#     for (t in first[i]:(last[i]-1)){
#       # main-stem fish remains alive
#       ps[1,i,t,1] <- S.MS[t]
#       # main-stem fish enters the restoration area
#       ps[1,i,t,2] <- T.R[t]*(1-S.MS[t])/Z.MS[t]
#       # main-stem fish emigrates out of system
#       ps[1,i,t,3] <- E.MS[t]*(1-S.MS[t])/Z.MS[t]
#       # main-stem fish dies from predation
#       ps[1,i,t,4] <- P.MS[t]*(1-S.MS[t])/Z.MS[t]
#       # main-stem fish dies from other causes
#       ps[1,i,t,5] <- M.MS[t]*(1-S.MS[t])/Z.MS[t]
#       ps[2,i,t,1] <- 0
#       # Restoration fish remains alive
#       ps[2,i,t,2] <- S.R[t]
#       # Restoration fish emigrates out of system
#       ps[2,i,t,3] <- E.R[t]*(1-S.R[t])/Z.R[t]
#       # Restoration fish dies from predation
#       ps[2,i,t,4] <- P.R[t]*(1-S.R[t])/Z.R[t]
#       # Restoration fish dies from other causes
#       ps[2,i,t,5] <- M.R[t]*(1-S.R[t])/Z.R[t]
#       ps[3,i,t,1] <- 0
#       ps[3,i,t,2] <- 0
#       # Once emigrated, fish remains emigrated
#       ps[3,i,t,3] <- 1
#       ps[3,i,t,4] <- 0
#       ps[3,i,t,5] <- 0
#       ps[4,i,t,1] <- 0
#       ps[4,i,t,2] <- 0
#       ps[4,i,t,3] <- 0
#       # Once dead of predation, remains dead
#       ps[4,i,t,4] <- 1
#       ps[4,i,t,5] <- 0
#       ps[5,i,t,1] <- 0
#       ps[5,i,t,2] <- 0
#       ps[5,i,t,3] <- 0
#       ps[5,i,t,4] <- 0
#       # Once dead of other causes, remains dead
#       ps[5,i,t,5] <- 1
#     } # t
#     for (t in first[i]:(last[i])){
#       # Define probabilities of Observed (t) given State (t).
#       # First index is state, last index is observed.
#       # main-stem fish is detected alive
#       po[1,i,t,1] <- p.MS[t]
#       po[1,i,t,2] <- 0
#       po[1,i,t,3] <- 0
#       po[1,i,t,4] <- 0
#       # main-stem fish is not detected
#       po[1,i,t,5] <- 1-p.MS[t]
#       po[2,i,t,1] <- 0
#       # Restoration fish is detected alive
#       po[2,i,t,2] <- p.R[t]
#       po[2,i,t,3] <- 0
#       po[2,i,t,4] <- 0
#       # Restoration fish is not detected
#       po[2,i,t,5] <- 1-p.R[t]
#       po[3,i,t,1] <- 0
#       po[3,i,t,2] <- 0
#       # Once emigrated, remains emigrated
#       po[3,i,t,3] <- 1
#       po[3,i,t,4] <- 0
#       po[3,i,t,5] <- 0
#       po[4,i,t,1] <- 0
#       po[4,i,t,2] <- 0
#       po[4,i,t,3] <- 0
#       # Once dead of predation, remains dead
#       po[4,i,t,4] <- 1
#       po[4,i,t,5] <- 0
#       po[5,i,t,1] <- 0
#       po[5,i,t,2] <- 0
#       po[5,i,t,3] <- 0
#       po[5,i,t,4] <- 0
#       # Once dead of other causes, remains dead
#       po[5,i,t,5] <- 1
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
# model.file = "model.c.txt"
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
#   min.w.t  <- min(n.w.enter.R)
#   max.d.t  <- max(n.w.enter.R)
#   min.w.ms <- min(n.weeks.MS)
#   max.d.ms <- max(n.weeks.MS)
#   min.w.r  <- min(n.weeks.R)
#   max.d.r  <- max(n.weeks.R)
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
#       # Emigration w/o going to restoration; init as 1 then 3
#       if(max(y.iv[i,],na.rm=TRUE)==3 &
#          (any(y.iv[i,] ==2, na.rm=TRUE)==FALSE)){
#         m <- min(which(y.iv[i,]==3))
#         if(m>(f[i]+1)){
#           y.iv[i, (f[i]+1):(m-1)] <- 1
#           y.iv[i, m:l[i]] <- 3
#         }else{y.iv[i, m:l[i]] <- 3}
#       }
# 
#       # Predation-death w/o going to restoration;
#       # init as 1 then 4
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
#       if(max(y.iv[i,],na.rm=TRUE)==4 &
#          any(y.iv[i,] == 2, na.rm=TRUE)){
#         m1 <- min(which(y.iv[i,]==2))
#         m2 <- max(which(y.iv[i,]==2))
#         m3 <- min(which(y.iv[i,]==4))
#         y.iv[i, (f[i]+1):(m1-1)] <- 1
#         y.iv[i, m1:m2] <- 2
#         y.iv[i,m2:m3] <- 2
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
#       ln.M.MS = runif(Weeks, -30, 1),
#       ln.M.R  = runif(Weeks, -30, 1),
#       ln.P.MS = runif(Weeks, -30, 1),
#       ln.P.R  = runif(Weeks, -30, 1),
#       ln.T.R  = runif(Weeks, -30, 1),
#       ln.E.MS = runif(Weeks, -30, 1),
#       ln.E.R  = runif(Weeks, -30, 1),
#       z = ms.init.z(y, f)
#     )
#   }
# 
#   # Parameters to monitor during model run.
#   params <- c(
#     # Time-specific instantaneous rates
#     "M.MS", "M.R", "P.MS", "P.R", "T.R", "E.MS", "E.R",
#     # Time-specific total mortality
#     "Z.MS", "Z.MS.true", "Z.R", "Z.R.true",
#     # Time-specific survival
#     "S.MS", "S.MS.true", "S.R", "S.R.true",
#     # Total mortality
#     "Z.MS.mort", "Z.R.mort",
#     # Total survival (discrete)
#     "S.MS.mort_D", "S.R.mort_D",
#     # Period cause-specific discrete estimates
#     "M.MS_D", "M.R_D", "P.MS_D", "P.R_D", "T.R_D", "E.MS_D", "E.R_D",
#     # Cumulative mortality
#     "M.MS.cum", "M.R.cum", "M.MS.cum_D", "M.R.cum_D",
#     "P.MS.cum", "P.R.cum", "P.MS.cum_D", "P.R.cum_D",
#     # Detection probability
#     "p.MS", "p.R"
#   )
# 
#   jags.data<-list(y=y,nFish=nFish,first=first,last=last,Weeks=Weeks,
#                   min.w.t=min.w.t, min.w.ms=min.w.ms, min.w.r=min.w.r,
#                   max.d.t=max.d.t, max.d.ms=max.d.ms, max.d.r=max.d.r)
#   # Run model in JAGS.
#   starttime[[idx]] <- Sys.time() # record start time
#   jagsfit <- jagsUI::autojags(data=jags.data, inits=jags.inits,
#                               parameters.to.save=params, model.file,n.chains=3,
#                               n.adapt=NULL, iter.increment=5000, n.burnin=10000,
#                               n.thin=1,save.all.iter=FALSE, modules=c('glm'),
#                               parallel=TRUE,DIC=FALSE, store.data=FALSE, codaOnly=FALSE,
#                               bugs.format=FALSE, Rhat.limit=1.05, max.iter=500000, verbose=TRUE)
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
#   # Per-combo runtime, matching runtimes_appendixc.csv
#   runtime_list[[idx]] <- tibble(
#     starttime = as.POSIXct(starttime[[idx]]),
#     endtime   = as.POSIXct(endtime[[idx]]),
#     model     = key
#   ) %>% mutate(runtime = as.POSIXct(endtime) - as.POSIXct(starttime))
# 
#   # True-state fish counts, matching nfish_appendixc.csv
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
#       value == 1 & nextstate == 3 ~ "E.MS",
#       value == 1 & nextstate == 4 ~ "P.MS",
#       value == 1 & nextstate == 5 ~ "M.MS",
#       value == 2 & nextstate == 2 ~ "S.R",
#       value == 2 & nextstate == 3 ~ "E.R",
#       value == 2 & nextstate == 4 ~ "P.R",
#       value == 2 & nextstate == 5 ~ "M.R"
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
# save.image('appendix.c.RData')


## ----echo=TRUE, include=TRUE, eval=FALSE------------------------------------------------------------------------------
# jagssummary_ <- bind_rows(jagssummary)
# runtimes     <- bind_rows(runtime_list)
# nfish        <- bind_rows(nfish_list)
# 
# jagssummary_ <- jagssummary_ %>%
#   mutate(sep = model) %>%
#   separate(sep, c("Rep", "nind", "scenario"), sep = "_") %>%
#   mutate(ID = case_when(grepl("_D", parameter) ~ "Discrete",
#                          grepl("p.", parameter) ~ "Discrete",
#                          TRUE ~ "Instantaneous"))
# jagssummary_$parameter <- str_replace_all(jagssummary_$parameter, "_D", "")
# 
# # True (simulated) discrete values, by scenario
# true_vals_D <- purrr::imap_dfr(discrete_scenarios, ~{
#   tibble(
#     scenario = .y,
#     parameter = names(.x),
#     true_value = as.numeric(.x)
#   )
# }) %>%
#   mutate(week = NA,
#          ID = "Discrete")
# 
# # Instantaneous true values need the same proportional-
# # hazards split used when simulating each combo above.
# true_vals_I <- true_vals_D %>%
#   pivot_wider(names_from = parameter, values_from = true_value) %>%
#   mutate(ID = "Instantaneous") %>%
#   mutate(A.MS = P.MS + M.MS,
#          A.R = P.R + M.R) %>%
#   mutate(Z.MS = -log(1 - A.MS),
#          Z.R = -log(1 - A.R)) %>%
#   mutate(M.MS = M.MS * Z.MS / A.MS,
#          P.MS = P.MS * Z.MS / A.MS,
#          M.R = M.R * Z.R / A.R,
#          P.R = P.R * Z.R / A.R,
#          T.R = -log(1 - T.R)
#   ) %>%
#   select(!c(Z.MS, Z.R, A.MS, A.R)) %>%
#   pivot_longer(values_to = "true_value", names_to = "parameter",
#                cols = !c(scenario, week, ID))
# 
# true_vals <- full_join(true_vals_D, true_vals_I)
# 
# # Spread each scenario's total true value evenly across the
# # weeks that parameter is active, to compare against the
# # model's week-specific ("daily total") estimates.
# daily_scenarios <- true_vals %>%
#   select(-week) %>%
#   rename(total_value = true_value) %>%
#   mutate(weeks = case_when(
#     grepl("M.MS", parameter) ~ list(n.weeks.MS),
#     grepl("M.R", parameter) ~ list(n.weeks.R),
#     grepl("P.MS", parameter) ~ list(n.weeks.MS),
#     grepl("P.R", parameter) ~ list(n.weeks.R),
#     grepl("T.R", parameter) ~ list(n.w.enter.R)
#   )) %>%
#   unnest(weeks) %>%
#   group_by(scenario, parameter) %>%
#   mutate(true_value = total_value / n()) %>%
#   ungroup() %>%
#   select(scenario, week = weeks, parameter, true_value, ID)
# 
# # Cumulative true values, to compare against
# # M.MS.cum / M.R.cum / P.MS.cum / P.R.cum
# daily_scenarios_cum <- daily_scenarios %>%
#   filter(parameter != "T.R") %>%
#   group_by(scenario, parameter, ID) %>%
#   arrange(scenario, parameter, week, ID) %>%
#   mutate(true_value = cumsum(true_value),
#          parameter = case_when(parameter == "M.MS" ~ "M.MS.cum",
#                                 parameter == "M.R" ~ "M.R.cum",
#                                 parameter == "P.MS" ~ "P.MS.cum",
#                                 parameter == "P.R" ~ "P.R.cum"))
# 
# true_vals_all <- rbind(true_vals, daily_scenarios, daily_scenarios_cum) %>% unique()
# 
# jagssummary_ <- jagssummary_ %>%
#   left_join(true_vals_all) %>%
#   mutate(true_value = case_when(
#     parameter %in% c("M.MS", "M.R", "P.MS", "P.R", "T.R") & is.na(true_value) ~ 0,
#     TRUE ~ true_value
#   ))
# 
# # Detection probability true values: 1 on week 1 (release),
# # then the fixed p.MS/p.R value for all remaining weeks.
# is.pMS.wk1 <- jagssummary_$parameter == "p.MS" &
#   jagssummary_$week == 1
# is.pR.wk1  <- jagssummary_$parameter == "p.R" &
#   jagssummary_$week == 1
# is.pMS.wkN <- jagssummary_$parameter == "p.MS" &
#   jagssummary_$week != 1
# is.pR.wkN  <- jagssummary_$parameter == "p.R" &
#   jagssummary_$week != 1
# 
# jagssummary_$true_value[is.pMS.wk1] <- 1
# jagssummary_$true_value[is.pR.wk1]  <- 1
# jagssummary_$true_value[is.pMS.wkN] <- p.MS
# jagssummary_$true_value[is.pR.wkN]  <- p.R
# 
# # Write out the three flat files.
# jagssummary_ %>% write_csv("jagssummary_appendixc.csv")
# runtimes     %>% write_csv("runtimes_appendixc.csv")
# nfish        %>% write_csv("nfish_appendixc.csv")

