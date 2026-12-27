# January 7, 2026
# started by D. Loughnan with the aim to model the USDA data using the main egret model
# but USDA data just has stratification and germination temps
# library(cmdstanr)
#library(stringr)
library(ape)
library(phytools)
library(pez)
library(rstan)
options(mc.cores = parallel::detectCores())
library(dplyr) # oops
# this preliminary version uses dplyr, will soon take the time to move to a full base R version

rm(list=ls()) 
options(stringsAsFactors = FALSE)

if(length(grep("deirdre", getwd()) > 0)) {
  setwd("~/Documents/github/egret/analyses")
} else if(length(grep("lizzie", getwd()) > 0)) {
  setwd("/Users/lizzie/Documents/git/projects/egret/analyses")
} else if(length(grep("sapph", getwd()) > 0)) {
  setwd("/Users/sapph/Documents/ubc things/work/egret/analyses")
} else if(length(grep("danielbuonaiuto", getwd()) > 0)) {
  setwd("/Users/danielbuonaiuto/Documents/git/egret/analyses")
} else if(length(grep("Xiaomao", getwd()) > 0)) {
  setwd("C:/PhD/Project/egret/analyses")
} else if(length(grep("xiaomao", getwd()) > 0)) {
  setwd("/home/xiaomao/egret/analyses")  
} else if(length(grep("britanywuuu", getwd()) > 0)) {
  setwd("/Documents/ubc/year5/TemporalEcologyLab/egret/analyses")
} else if(length(grep("Ken", getwd())) > 0){
  setwd("/Users/Ken Michiko Samson/Documents/Temporal Ecology Lab/egret/analyses")
} else if(length(grep("christophe_rouleau-desrochers", getwd())) > 0){
  setwd("/Users/christophe_rouleau-desrochers/Documents/github/egret/analyses")
} else if(length(grep("victor", getwd())) > 0){
  setwd('~/projects/egret/analyses')
} 
#source("analyseBudSeed/prepEgretUsda.R")

d <- read.csv("output/egretUSDA.csv", header = TRUE)
# removing the rows with incomplete data:
d <- d[complete.cases(d),] 

# 372 spp
set.seed(123)
phylo <- ape::read.tree("output/usdaEgretFull.tre")
#plot(phylo, show.node.label = TRUE, cex = 0.3)  # shows nodes on the plot
#nodelabels(cex = 0.5)  # adds node numbers above nodes

# Get the node to seperate gym and angio
#For usda only
#tipsGym <- getDescendants(phylo, node = 705)
#For egret+usda
tipsGym <- getDescendants(phylo, node = 1288)
tipsGym <- tipsGym[tipsGym <= Ntip(phylo)]

# Get only angio
angioPhy <- drop.tip(phylo, phylo$tip.label[tipsGym])
#plot(angioPhy, show.node.label = TRUE, cex = 0.3)

# Get only gymno
gymPhy <- keep.tip(phylo, phylo$tip.label[tipsGym])
#plot(gymPhy, show.node.label = TRUE, cex = 0.3)
angio <- d[d$latbi %in% angioPhy$tip.label, ]
gym <- d[d$latbi %in% gymPhy$tip.label, ]

#d <- d[!d$latbi %in% missing,]
scaled <- TRUE
natural <- FALSE
# For angio

da <- angio
phylo <- angioPhy
subby <- unique(da$latbi)

namesphy <- phylo$tip.label
phylo <- phytools::force.ultrametric(phylo, method="extend")
phylo$node.label <- seq(1,length(phylo$node.label),1)
ape::is.ultrametric(phylo)
# plot(phylo, cex=0.7)

phylo <- ape::keep.tip(phylo, subby) # exclude gymnosperms
# plot(phylo, cex=0.7)
cphy <- ape::vcv.phylo(phylo,corr=TRUE)
rm(subby)

cphy <- vcv.phylo(phylo,corr=TRUE)

# numsp
# Prepare data for Stan - chilling hours between -20 and 10

da$numspp = as.integer(factor(da$latbi, levels = colnames(cphy)))

if(scaled){
da$chillDurationS <- scale(da$chillDuration)
da$tempDayS <- scale(da$germTempGen)
}
if(natural){
da$chillDurationM <- da$chillDuration/30
da$tempDayS <- da$germTempGen/10
}
if(scaled){
  mdl.dataAngio <- list(N_degen = sum(da$responseValue %in% c(0,1)),
                        N_prop = sum(da$responseValue>0 & da$responseValue<1),
                        
                        Nsp =  length(unique(da$latbi)),
                        sp_degen = array(da$numspp[da$responseValue %in% c(0,1)],
                                         dim = sum(da$responseValue%in% c(0,1))),
                        sp_prop = array(da$numspp[da$responseValue>0 & da$responseValue<1],
                                        dim = sum(da$responseValue>0 & da$responseValue<1)),
                        
                        y_degen = array(da$responseValue[da$responseValue %in% c(0,1)],
                                        dim = sum(da$responseValue%in% c(0,1))),
                        y_prop = array(da$responseValue[da$responseValue>0 & da$responseValue<1],
                                       dim = sum(da$responseValue>0 & da$responseValue<1)),
                        
                        c_degen = array(da$chillDurationS[da$responseValue %in% c(0,1)],
                                        dim = sum(da$responseValue%in% c(0,1))),
                        c_prop = array(da$chillDurationS[da$responseValue>0 & da$responseValue<1],
                                       dim = sum(da$responseValue>0 & da$responseValue<1)),
                        
                        f_degen = array(da$tempDayS[da$responseValue %in% c(0,1)],
                                        dim = sum(da$responseValue%in% c(0,1))),
                        f_prop = array(da$tempDayS[da$responseValue>0 & da$responseValue<1],
                                       dim = sum(da$responseValue>0 & da$responseValue<1)),
                        Vphy = cphy)
}
if(natural){
mdl.dataAngio <- list(N_degen = sum(da$responseValue %in% c(0,1)),
                 N_prop = sum(da$responseValue>0 & da$responseValue<1),
                 
                 Nsp =  length(unique(da$latbi)),
                 sp_degen = array(da$numspp[da$responseValue %in% c(0,1)],
                                  dim = sum(da$responseValue%in% c(0,1))),
                 sp_prop = array(da$numspp[da$responseValue>0 & da$responseValue<1],
                                 dim = sum(da$responseValue>0 & da$responseValue<1)),
                 
                 y_degen = array(da$responseValue[da$responseValue %in% c(0,1)],
                                 dim = sum(da$responseValue%in% c(0,1))),
                 y_prop = array(da$responseValue[da$responseValue>0 & da$responseValue<1],
                                dim = sum(da$responseValue>0 & da$responseValue<1)),
                 
                 c_degen = array(da$chillDurationM[da$responseValue %in% c(0,1)],
                                 dim = sum(da$responseValue%in% c(0,1))),
                 c_prop = array(da$chillDurationM[da$responseValue>0 & da$responseValue<1],
                                dim = sum(da$responseValue>0 & da$responseValue<1)),
                 
                 f_degen = array(da$tempDayS[da$responseValue %in% c(0,1)],
                                 dim = sum(da$responseValue%in% c(0,1))),
                 f_prop = array(da$tempDayS[da$responseValue>0 & da$responseValue<1],
                                dim = sum(da$responseValue>0 & da$responseValue<1)),
                 Vphy = cphy)
}
###Prior predictive check for running the model with natural units ----
priorCheck <- FALSE
if(priorCheck){
a_z <- rnorm(1e6, -2, 0.25)

mu <- boot::inv.logit(a_z)
k <- 10

germperc <- rbeta(1e6, mu*k, (1-mu)*k)

hist(germperc, breaks = 50, main = '', 
     col = '#ef350090', border = 'white')
round(quantile(germperc, c(0.05, 0.25, 0.5, 0.75, 0.95)), 2)

# now, let's add species effect!
n <- 1e6

# absotulte because sd can't be negative
sigma_a <- abs(rnorm(n, 0, 0.5))
sp_offset <- rnorm(n, 0, sigma_a)

mu <- boot::inv.logit(a_z + sp_offset)
k <- 10

alpha_shape <- mu*k
beta_shape <- (1-mu) *k

germperc <- rbeta(n, alpha_shape, beta_shape)

hist(germperc, breaks = 50, main = '', 
     col = '#ef350090', border = 'white')

round(quantile(germperc, c(0.05, 0.25, 0.5, 0.75, 0.95)), 2)

# now add in chilling
chill <- 4
bc_z <- rnorm(n, 0.5, 0.1)
sigma_bc <- abs(rnorm(n, 0, 0.1))
bc <- bc_z + rnorm(n, 0, sigma_bc)

mu <- boot::inv.logit(a_z + sp_offset + bc * chill)

germperc <- rbeta(n, mu * k, (1 - mu) * k)
hist(germperc, breaks = 50, main = '', 
     col = '#ef350090', border = 'white')
round(quantile(germperc, c(0.05, 0.25, 0.5, 0.75, 0.95)), 2)

forcing <- 20
bf_z <- rnorm(n, 0.01, 0.01)
sigma_bf <- abs(rnorm(n, 0, 0.01))
bf <- bf_z + rnorm(n, 0, sigma_bf)

mu <- boot::inv.logit(a_z + sp_offset + bc * chill + bf * forcing)

alpha_shape <- mu*k
beta_shape <- (1-mu) *k

germperc <- rbeta(n, alpha_shape, beta_shape)

hist(germperc, breaks = 50, main = '', 
     col = '#ef350090', border = 'white')
round(quantile(germperc, c(0.05, 0.25, 0.5, 0.75, 0.95)), 2)

## Prior vs posterior ----
fit <- readRDS("analyseBudSeed/output/fit_full_angio_natural.rds")
pal <- c("#E54E21", "#6C8645")
post <- rstan::extract(fit)

# prior draw
n <- 1e6
prior_a_z <- rnorm(n, -2, 0.25)
prior_sigma_a <- abs(rnorm(n, 0, 0.5))
prior_bc_z <- rnorm(n, 0, 0.5)
prior_sigma_bc <- abs(rnorm(n, 0, 0.5))
prior_bf_z <- rnorm(n, 0, 0.05)
prior_sigma_bf <- abs(rnorm(n, 0, 0.05))

par(mfrow = c(3, 2))

# a_z
plot(density(prior_a_z), 
     col = pal[1], lwd = 2, 
     main = "priorVSposterior_a_z", 
     xlab = "a_z", ylim = c(0, 4))
lines(density(post$a_z), col = pal[2], lwd = 2)
legend("topright", legend = c("Prior", "Posterior"), col = pal, lwd = 2)

# sigma_a
plot(density(prior_sigma_a), 
     col = pal[1], lwd = 2, 
     main = "priorVSposterior_sigma_a", 
     xlab = "sigma_a", ylim = c(0, 4))
lines(density(post$sigma_a), col = pal[2], lwd = 2)
legend("topright", legend = c("Prior", "Posterior"), col = pal, lwd = 2)

# bc_z
plot(density(prior_bc_z), 
     col = pal[1], lwd = 2, 
     main = "priorVSposterior_bc_z", 
     xlab = "bc_z")
lines(density(post$bc_z), col = pal[2], lwd = 2)
legend("topright", legend = c("Prior", "Posterior"), col = pal, lwd = 2)

# sigma_bc
plot(density(prior_sigma_bc), 
     col = pal[1], lwd = 2, 
     main = "priorVSposterior_sigma_bc", 
     xlab = "sigma_bc")
lines(density(post$sigma_bc), col = pal[2], lwd = 2)
legend("topright", legend = c("Prior", "Posterior"), col = pal, lwd = 2)

# bf_z
plot(density(prior_bf_z), 
     col = pal[1], lwd = 2, 
     main = "priorVSposterior_bf_z", 
     xlab = "bf_z")
lines(density(post$bf_z), col = pal[2], lwd = 2)
legend("topright", legend = c("Prior", "Posterior"), col = pal, lwd = 2)

# sigma_bf
plot(density(prior_sigma_bf), 
     col = pal[1], lwd = 2, 
     main = "priorVSposterior_sigma_bf", 
     xlab = "sigma_bf")
lines(density(post$sigma_bf), col = pal[2], lwd = 2)
legend("topright", legend = c("Prior", "Posterior"), col = pal, lwd = 2)

}

runmodel <- FALSE
if(runmodel){
  if(natural){
# Compile and run model
smordbeta <-stan_model("stan/orderedbetalikelihood_2slopes.stan")

fit <- sampling(smordbeta, mdl.dataAngio, 
                iter = 4000, warmup = 2000,
                chains = 4)

#summ <- data.frame(summary(fit)[["summary"]])
#sampler_params  <- get_sampler_params(fit, inc_warmup = FALSE)
#diagnostics <- list(
#  max_treedepth= max(sapply(sampler_params, function(x) max(x[, "treedepth__"]))),
#  max_divergence = max(sapply(sampler_params, function(x) sum(x[, "divergent__"]))),
#  max_rhat = max(summ$Rhat, na.rm = TRUE),
#  min_ess = min(summ$n_eff, na.rm = TRUE)
#)

saveRDS(fit, file = 'analyseBudSeed/output/fit_full_angio_natural.rds')
#saveRDS(summ, file = 'analyseBudSeed/output/summary_full_angio_natural.rds')
#saveRDS(diagnostics, file = 'analyseBudSeed/output/diagnostics_full_angio_natural.rds')
  }
  if(scaled){
    # Compile and run model
    smordbeta <-stan_model("stan/orderedbetalikelihood_2slopes_scaled.stan")
    
    fit <- sampling(smordbeta, mdl.dataAngio, 
                    iter = 4000, warmup = 2000,
                    chains = 4)
    saveRDS(fit, file = 'analyseBudSeed/output/fit_full_angio_scaled.rds')
  }
}
# For gymnosperm
dg <- gym
phylo <- gymPhy
subby <- unique(dg$latbi)

namesphy <- phylo$tip.label
phylo <- phytools::force.ultrametric(phylo, method="extend")
phylo$node.label <- seq(1,length(phylo$node.label),1)
ape::is.ultrametric(phylo)
# plot(phylo, cex=0.7)

phylo <- ape::keep.tip(phylo, subby) # exclude gymnosperms
# plot(phylo, cex=0.7)
cphy <- ape::vcv.phylo(phylo,corr=TRUE)
rm(subby)

cphy <- vcv.phylo(phylo,corr=TRUE)

# numsp
# Prepare data for Stan - chilling hours between -20 and 10

dg$numspp = as.integer(factor(dg$latbi, levels = colnames(cphy)))

#dg$chillDurationS <- scale(dg$chillDuration)
#dg$tempDayS <- scale(dg$germTempGen)
dg$chillDurationBW <- dg$chillDuration/14

mdl.dataGym <- list(N_degen = sum(dg$responseValue %in% c(0,1)),
                     N_prop = sum(dg$responseValue>0 & dg$responseValue<1),
                     
                     Nsp =  length(unique(dg$latbi)),
                     sp_degen = array(dg$numspp[dg$responseValue %in% c(0,1)],
                                      dim = sum(dg$responseValue%in% c(0,1))),
                     sp_prop = array(dg$numspp[dg$responseValue>0 & dg$responseValue<1],
                                     dim = sum(dg$responseValue>0 & dg$responseValue<1)),
                     
                     y_degen = array(dg$responseValue[dg$responseValue %in% c(0,1)],
                                     dim = sum(dg$responseValue%in% c(0,1))),
                     y_prop = array(dg$responseValue[dg$responseValue>0 & dg$responseValue<1],
                                    dim = sum(dg$responseValue>0 & dg$responseValue<1)),
                     
                     c_degen = array(dg$chillDurationBW[dg$responseValue %in% c(0,1)],
                                     dim = sum(dg$responseValue%in% c(0,1))),
                     c_prop = array(dg$chillDurationBW[dg$responseValue>0 & dg$responseValue<1],
                                    dim = sum(dg$responseValue>0 & dg$responseValue<1)),
                     
                     f_degen = array(dg$germTempGen[dg$responseValue %in% c(0,1)],
                                     dim = sum(dg$responseValue%in% c(0,1))),
                     f_prop = array(dg$germTempGen[dg$responseValue>0 & dg$responseValue<1],
                                    dim = sum(dg$responseValue>0 & dg$responseValue<1)),
                     Vphy = cphy)

if(runmodel){
# Compile and run model
smordbeta <-stan_model("stan/orderedbetalikelihood_2slopes.stan")
fit <- sampling(smordbeta, mdl.dataGym, 
                iter = 4000, warmup = 3000,
                chains = 4)

summ <- data.frame(summary(fit)[["summary"]])
sampler_params  <- get_sampler_params(fit, inc_warmup = FALSE)
diagnostics <- list(
  max_treedepth= max(sapply(sampler_params, function(x) max(x[, "treedepth__"]))),
  max_divergence = max(sapply(sampler_params, function(x) sum(x[, "divergent__"]))),
  max_rhat = max(summ$Rhat, na.rm = TRUE),
  min_ess = min(summ$n_eff, na.rm = TRUE)
)

saveRDS(fit, file = 'analyseBudSeed/output/fit_full_gymno.rds')
saveRDS(summ, file = 'analyseBudSeed/output/summary_full_gymno.rds')
saveRDS(diagnostics, file = 'analyseBudSeed/output/diagnostics_full_gymno.rds')
}



diagnostic <- FALSE
if(diagnostic){
source('modeling/mcmc_analysis_tools_rstan.R', local=util)

samples <- util$extract_expectand_vals(fit)
f_names <- sapply(1:mdl.dataUSDA$N_degen,
                  function(n) paste0('y_degen_gen[', n, ']'))
d$y_gen_mean <- NA

d[d$responseValue %in% c(0,1), 'y_gen_mean'] <-
  sapply(f_names, function(n){
    mean(rowMeans(samples[[n]]))})


f_names <- sapply(1:mdl.data$N_prop,
                  function(n) paste0('y_prop_gen[', n, ']'))
modeld[modeld$responseValue>0 & modeld$responseValue<1, 'y_gen_mean'] <-
  sapply(f_names, function(n){
    mean(rowMeans(samples[[n]]))})

library(paletteer)
nColor <- 100
colors = paletteer_c("viridis::inferno", n=nColor)
rank <- as.factor( as.numeric( cut(ppcheck$numspp, nColor)))

ppcheck <- d[c('numspp', 'responseValue', 'y_gen_mean', 'tempDayS', 'chillDurationS')]
plot(ppcheck$responseValue ~ ppcheck$y_gen_mean, 
     col = colors[ rank ], cex = 0.5)
abline(a=0, b=1, col = 'white', lwd = 4)
abline(a=0, b=1, col = 'black', lwd = 1)



s <- sample(unique(ppcheck$numspp), 1)
ppchecks <- ppcheck[ppcheck$numspp ==s, ]
plot(ppchecks$responseValue ~ ppchecks$time, 
     col = 'grey', cex = 1)
points(ppchecks$y_gen_mean ~ ppchecks$time, cex = 0.5)



sp <- 94
idxs_degen <- which(mdl.data$sp_degen == sp)
idxs_prop <- which(mdl.data$sp_prop == sp)
y_prop_names <- sapply(idxs_prop, function(n) paste0('y_prop_gen[', n, ']'))



par(mfrow=c(1, 1))
plot.new()
xlim=c(0, 1)
ylim=c(0, 1)
abline(a=0, b=1, col = 'white', lwd = 4)
abline(a=0, b=1, col = 'black', lwd = 1)
points(x= mdl.data$y_prop[idxs_prop], y =  summ[y_prop_names, 'mean'], pch=16, cex=1.0, col="white")
points(x= mdl.data$y_prop[idxs_prop], y =  summ[y_prop_names, 'mean'], pch=16, cex=0.8, col="black")

sub <- modeld[modeld$numspp == sp, ]
sub <- d[d$genusspecies == 'Clematis_vitalba',]

par(mfrow=c(1, 3))
mdl.data$dataID_prop <- as.integer(factor(modeld$datasetID[modeld$responseValue>0 & modeld$responseValue<1]))
idxs_prop <- which(mdl.data$sp_prop == sp)

for(id in unique(mdl.data$dataID_prop[idxs_prop])){
  
  idxs_prop_sp <- which(mdl.data$dataID_prop[idxs_prop] == id)
  plot(mdl.data$y_prop[idxs_prop_sp] ~ mdl.data$t_prop[idxs_prop_sp], pch = 16, cex = 0.5,
       col = unique(mdl.data$dataID_prop[idxs_prop_sp]))
  
  
}

length(unique(modeld$numspp))



summ_df <- data.frame( bf.mean = summ[paste0("bf[", 1:mdl.data$Nsp, "]"), "mean"],
                       bf.q2.5 = summ[paste0("bf[", 1:mdl.data$Nsp, "]"), "X2.5."],
                       bf.q97.5 = summ[paste0("bf[", 1:mdl.data$Nsp, "]"), "X97.5."],
                       bf.q25 = summ[paste0("bf[", 1:mdl.data$Nsp, "]"), "X25."],
                       bf.q75 = summ[paste0("bf[", 1:mdl.data$Nsp, "]"), "X75."],
                       bt.mean = summ[paste0("bt[", 1:mdl.data$Nsp, "]"), "mean"],
                       bt.q2.5 = summ[paste0("bt[", 1:mdl.data$Nsp, "]"), "X2.5."],
                       bt.q97.5 = summ[paste0("bt[", 1:mdl.data$Nsp, "]"), "X97.5."],
                       bt.q25 = summ[paste0("bt[", 1:mdl.data$Nsp, "]"), "X25."],
                       bt.q75 = summ[paste0("bt[", 1:mdl.data$Nsp, "]"), "X75."],
                       species = colnames(cphy))

# Add baskin data, at species-level, or at genus-level when required (= the most frequent in the genus)

summ_df <- data.frame( lambda.mean = summ[paste0("lambda_", c('bf',  'bt')), "mean"],
                       lambda.q2.5 = summ[paste0("lambda_", c('bf',  'bt')), "X2.5."],
                       lambda.q97.5 = summ[paste0("lambda_", c('bf',  'bt')), "X97.5."],
                       lambda.q25 = summ[paste0("lambda_", c('bf',  'bt')), "X25."],
                       lambda.q75 = summ[paste0("lambda_", c('bf',  'bt')), "X75."],
                       sigma.mean = summ[paste0("sigma_", c('bf',  'bt')), "mean"],
                       sigma.q2.5 = summ[paste0("sigma_", c('bf',  'bt')), "X2.5."],
                       sigma.q97.5 = summ[paste0("sigma_", c('bf',  'bt')), "X97.5."],
                       sigma.q25 = summ[paste0("sigma_", c('bf',  'bt')), "X25."],
                       sigma.q75 = summ[paste0("sigma_", c('bf',  'bt')), "X75."],
                       broot.mean = summ[paste0("b", c('f',  't'), '_z'), "mean"],
                       broot.q2.5 = summ[paste0("b", c('f',  't'), '_z'), "X2.5."],
                       broot.q97.5 = summ[paste0("b", c('f',  't'), '_z'), "X97.5."],
                       broot.q25 = summ[paste0("b", c('f',  't'), '_z'), "X25."],
                       broot.q75 = summ[paste0("b", c('f',  't'), '_z'), "X75."],
                       aroot.mean = summ['a_z', "mean"],
                       aroot.q2.5 = summ['a_z', "X2.5."],
                       aroot.q97.5 = summ['a_z', "X97.5."],
                       aroot.q25 = summ['a_z', "X25."],
                       aroot.q75 = summ['a_z', "X75."],
                       var = c('forcing',  'chill'))

ggplot(data = summ_df) +
  geom_pointrange(aes(xmin = lambda.q25, xmax = lambda.q75, x = lambda.mean, y = var,
                      col = ifelse(lambda.q25 > 0, 'pos', ifelse(lambda.q97.5 < 0, 'neg', 'nothing'))), 
                  size = 0.07, linewidth = 0.7) +
  geom_pointrange(aes(xmin = lambda.q2.5, xmax = lambda.q97.5, x = lambda.mean, y = var,
                      col = ifelse(lambda.q25 > 0, 'pos', ifelse(lambda.q97.5 < 0, 'neg', 'nothing'))), 
                  size = 0.05, linewidth = 0.5, alpha = 0.5) +
  geom_point(aes(x = lambda.mean, y = var), col = 'white', size = 0.01) +
  theme_bw() +
  scale_color_manual(values = c('#a7495c', 'grey', '#498ba7'), breaks = c('neg', 'nothing', 'pos')) +
  theme(legend.position = 'none', 
        axis.title.y = element_blank(), axis.text.y = element_text(size = 7),
        axis.ticks.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank()) +
  labs(x = "Lambda")

ggplot(data = summ_df) +
  geom_pointrange(aes(xmin = sigma.q25, xmax = sigma.q75, x = sigma.mean, y = var,
                      col = ifelse(sigma.q25 > 0, 'pos', ifelse(sigma.q97.5 < 0, 'neg', 'nothing'))), 
                  size = 0.07, linewidth = 0.7) +
  geom_pointrange(aes(xmin = sigma.q2.5, xmax = sigma.q97.5, x = sigma.mean, y = var,
                      col = ifelse(sigma.q25 > 0, 'pos', ifelse(sigma.q97.5 < 0, 'neg', 'nothing'))), 
                  size = 0.05, linewidth = 0.5, alpha = 0.5) +
  geom_point(aes(x = sigma.mean, y = var), col = 'white', size = 0.01) +
  theme_bw() +
  scale_color_manual(values = c('#a7495c', 'grey', '#498ba7'), breaks = c('neg', 'nothing', 'pos')) +
  theme(legend.position = 'none', 
        axis.title.y = element_blank(), axis.text.y = element_text(size = 7),
        axis.ticks.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank()) +
  labs(x = "Sigma")

ggplot(data = summ_df) +
  geom_pointrange(aes(xmin = broot.q25, xmax = broot.q75, x = broot.mean, y = var,
                      col = ifelse(broot.q25 > 0, 'pos', ifelse(broot.q75 < 0, 'neg', 'nothing'))), 
                  size = 0.07, linewidth = 0.7) +
  geom_pointrange(aes(xmin = broot.q2.5, xmax = broot.q97.5, x = broot.mean, y = var,
                      col = ifelse(broot.q25 > 0, 'pos', ifelse(broot.q75 < 0, 'neg', 'nothing'))), 
                  size = 0.05, linewidth = 0.5, alpha = 0.5) +
  geom_point(aes(x = broot.mean, y = var), col = 'white', size = 0.01) +
  theme_bw() +
  scale_color_manual(values = c('#a7495c', 'grey', '#498ba7'), breaks = c('neg', 'nothing', 'pos')) +
  theme(legend.position = 'none', 
        axis.title.y = element_blank(), axis.text.y = element_text(size = 7),
        axis.ticks.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank()) +
  labs(x = "Root slope")


ggplot(data = summ_df) +
  geom_pointrange(aes(xmin = aroot.q25, xmax = aroot.q75, x = aroot.mean, y = var,
                      col = ifelse(aroot.q25 > 0, 'pos', ifelse(aroot.q75 < 0, 'neg', 'nothing'))), 
                  size = 0.07, linewidth = 0.7) +
  geom_pointrange(aes(xmin = aroot.q2.5, xmax = aroot.q97.5, x = aroot.mean, y = var,
                      col = ifelse(aroot.q25 > 0, 'pos', ifelse(aroot.q75 < 0, 'neg', 'nothing'))), 
                  size = 0.05, linewidth = 0.5, alpha = 0.5) +
  geom_point(aes(x = broot.mean, y = var), col = 'white', size = 0.01) +
  theme_bw() +
  scale_color_manual(values = c('#a7495c', 'grey', '#498ba7'), breaks = c('neg', 'nothing', 'pos')) +
  theme(legend.position = 'none', 
        axis.title.y = element_blank(), axis.text.y = element_text(size = 7),
        axis.ticks.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank()) +
  labs(x = "Root intercept")

}