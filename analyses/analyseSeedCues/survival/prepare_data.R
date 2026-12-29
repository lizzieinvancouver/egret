# Started Dec 2026
# by Victor

library(stringr)
library(rstan)
options(mc.cores = parallel::detectCores())

# housekeeping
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
} else if(length(grep("britanywuuu", getwd()) > 0)) {
  setwd("/Documents/ubc/year5/TemporalEcologyLab/egret/analyses")
} else if(length(grep("Ken", getwd())) > 0){
  setwd("/Users/Ken Michiko Samson/Documents/Temporal Ecology Lab/egret/analyses")
} else if(length(grep("christophe_rouleau-desrochers", getwd())) > 0){
  setwd("/Users/christophe_rouleau-desrochers/Documents/github/egret/analyses")
} else if(length(grep("victor", getwd())) > 0){
  setwd('~/projects/egret/analyses/modeling')
  util <- new.env()
  source('mcmc_analysis_tools_rstan.R', local=util)
  source('mcmc_visualization_tools.R', local=util)
  setwd('~/projects/egret/analyses')
} 

# Load data, discard some experiments following various decision rules
source('studyDesign/decisionRules_numberofseeds.R')
# source('studyDesign/decisionRules_abundant0s_Deirdre.R')

# # Process data 
# # (1) - removing rows where we do not have any info on forcing) 
modeld <- newd[!is.na(newd$germDuration) & !is.na(newd$germTempGen) & newd$germDuration != 'unknown' & newd$germTempGen != "ambient",] 
# (2) - separating warm and cold strat. durations
modeld$warmStratDur <- as.numeric(sapply(1:nrow(modeld), function(i){
  seq <-  unlist(stringr::str_split(modeld$stratSequence_condensed[i], ' then '))
  temp <-  unlist(stringr::str_split(modeld$stratDur_condensed[i], ' then '))
  id <- which(seq == 'warm')
  return(ifelse(is.null(id), NA, temp[id]))
}))
modeld$warmStratTemp <- as.numeric(sapply(1:nrow(modeld), function(i){
  seq <-  unlist(stringr::str_split(modeld$stratSequence_condensed[i], ' then '))
  dur <-  unlist(stringr::str_split(modeld$stratDur_condensed[i], ' then '))
  id <- which(seq == 'warm')
  temp <-  unlist(stringr::str_split(modeld$stratTemp_condensed[i], ' then '))
  return(ifelse(is.null(id), NA, temp[id]))
}))
modeld$coldStratDur <- as.numeric(sapply(1:nrow(modeld), function(i){
  seq <-  unlist(stringr::str_split(modeld$stratSequence_condensed[i], ' then '))
  temp <-  unlist(stringr::str_split(modeld$stratDur_condensed[i], ' then '))
  id <- which(seq == 'cold')
  return(ifelse(is.null(id), NA, temp[id]))
}))
modeld$coldStratTemp <- as.numeric(sapply(1:nrow(modeld), function(i){
  seq <-  unlist(stringr::str_split(modeld$stratSequence_condensed[i], ' then '))
  dur <-  unlist(stringr::str_split(modeld$stratDur_condensed[i], ' then '))
  id <- which(seq == 'cold')
  temp <-  unlist(stringr::str_split(modeld$stratTemp_condensed[i], ' then '))
  return(ifelse(is.null(id), NA, temp[id]))
}))


# (3) - assuming NA strat. mean 0
modeld$warmStratDur <- ifelse(is.na(modeld$warmStratDur) & !is.na(modeld$warmStratTemp), NA,
                              ifelse(is.na(modeld$warmStratDur) & is.na(modeld$warmStratTemp), 0, modeld$warmStratDur))
modeld$coldStratDur <- ifelse(is.na(modeld$coldStratDur) & !is.na(modeld$coldStratTemp), NA,
                              ifelse(is.na(modeld$coldStratDur) & is.na(modeld$coldStratTemp), 0, modeld$coldStratDur))
modeld$warmStratTemp <- ifelse(modeld$warmStratDur == 0, 0, modeld$warmStratTemp)
modeld$coldStratTemp <- ifelse(modeld$coldStratDur == 0, 0, modeld$coldStratTemp)



# (4) - removing species not present in the phylo tree
# modeld$genusspecies <- sapply(modeld$genusspecies, function(i) stringr::str_split_i(i, ' ', 1))
# # test <- modeld[!(modeld$genusspecies %in% phylo$tip.label), ]
# # unique(test$genusspecies) # check only Gymno!
# modeld <- modeld[(modeld$genusspecies %in% phylo$tip.label), ]

# (4) - transform response to proportion and germ. covariates to numeric
modeld$responseValueNum <- as.numeric(modeld$responseValueNum)/100
modeld$germDuration <- as.numeric(modeld$germDuration)
modeld$germTempGen <- as.numeric(modeld$germTempGen)
# temporary - need to check whether odd values (>>> scrapping uncertainty) have been corrected
# modeld[modeld$responseValueNum < 1.05,] # not needed anymore!

# (5) - transform values a bit above or below 0 (due to scrapping uncertainty)
# modeld$responseValueNum <- ifelse(modeld$responseValueNum > 1, 1, modeld$responseValueNum)
# modeld$responseValueNum <- ifelse(modeld$responseValueNum < 0, 0, modeld$responseValueNum)
modeld$germDuration <- ifelse(modeld$germDuration < -modeld$coldStratDur, -modeld$coldStratDur, modeld$germDuration)

modeld <- modeld[, c('datasetID', 'study', 'genusspecies', 'variety', 'provLatLonAlt', 'treatment', 'other.treatment', 'other.treatment.details', 'responseValueNum', 'nseeds', 'nseeds_total', 
                     'warmStratTemp', 'warmStratDur', 'chillTemp', 'coldStratTemp', 'coldStratDur', 'germTemp', 'germTempGen', 'germDuration')]
modeld <- modeld[complete.cases(modeld[ , setdiff(names(modeld), c('variety',"provLatLonAlt", 'chillTemp', 'treatment', 'other.treatment', 'other.treatment.details'))]), ]

print(nrow(modeld[modeld$genusspecies == 'Atriplex_patula',]))

# # Removing potential duplicates
modeld_wodup <- modeld[!duplicated(modeld),]
message(paste0("Removing ", nrow(modeld)-nrow(modeld_wodup), ' potential duplicates!'))# 137 rows
# Other test for duplicate removal
# modeld$responseValueRounded <- round(modeld$responseValueNum,3) # rounded to 3 digits, ie percentage with 1 digits (data scraping uncertainty...?)
# modeld_wodup <- modeld[!duplicated(modeld[c('datasetID', 'study', 'genusspecies', 'responseValueRounded', 'warmStratDur', 'coldStratDur', 'germTempGen', 'germDuration')]),]
# nrow(modeld)-nrow(modeld_wodup) # 14() when responseValue rounded to 3 digits (XX.X%)
modeld <- modeld_wodup
rm(modeld_wodup)

modeld$uniqueID <- paste(modeld$datasetID, modeld$study, modeld$genusspecies, modeld$provLatLonAlt,
                         modeld$other.treatment.details, 
                         modeld$warmStratTemp, modeld$warmStratDur, 
                         modeld$coldStratTemp, modeld$coldStratDur, modeld$germTemp,
                         sep = '_')

misctreatments_tokeep <- c("brown/black seeds", "light/dark seeds")
modeld$uniqueID <- ifelse(modeld$other.treatment %in% misctreatments_tokeep, 
                          paste(modeld$uniqueID, modeld$other.treatment.details, sep = '_'),
                          paste(modeld$uniqueID, NA, sep = '_'))

# al-absi10 has two different controls
modeld[modeld$datasetID == 'al-absi10', 'uniqueID'] <- paste(modeld[modeld$datasetID == 'al-absi10', 'uniqueID'],
                                                             modeld[modeld$datasetID == 'al-absi10', 'treatment'], sep = '_')

# ren15 has a subspecies
modeld[modeld$datasetID == 'ren15' & modeld$variety %in% "subsp. albosinensis", 'uniqueID'] <- paste(modeld[modeld$datasetID == 'ren15' & modeld$variety %in% "subsp. albosinensis", 'uniqueID'], 
                                                                                                     'subsp', sep = '_')

# wang09 alternate chilling temp, but the average is the same
modeld[modeld$datasetID %in% 'wang09' & modeld$study %in% 'exp1' & modeld$chillTemp %in% '15 and 5', 'uniqueID'] <-
  paste(modeld[modeld$datasetID %in% 'wang09' & modeld$study %in% 'exp1' & modeld$chillTemp %in% '15 and 5', 'uniqueID'], 
        "alternate", sep = '_')

# liu13 has a 0% that should not be 0%
modeld <- modeld[!(modeld$datasetID %in% 'liu13' & modeld$study %in% 'exp2' & modeld$germDuration %in% 21 & modeld$nseeds == 0), ]

# Commented below, as I don't remember why was the problem
# modeld <- modeld[!(modeld$genusspecies == "Cytisus_scoparius"), ]

# stop()
# # Color of seeds...
modeld <- modeld[!(modeld$datasetID == 'nurse08' & modeld$study == 'exp4' & modeld$other.treatment.details %in%  c('brown seeds')),] # keep black

# Prepare data
uniq_exp_ids <- unique(modeld$uniqueID)
Nexps <- length(uniq_exp_ids)

source('analyseSeedCues/checkExperiments.R')

uniq_species_ids <- unique(modeld$genusspecies)
Nspecies <- length(uniq_species_ids)

modeld <- modeld[!(modeld$uniqueID %in% toremove), ]

uniq_exp_ids <- unique(modeld$uniqueID)
Nexps <- length(uniq_exp_ids)

uniq_species_ids <- unique(modeld$genusspecies)
Nspecies <- length(uniq_species_ids)

N_exps <- length(uniq_exp_ids)
N_species <- length(uniq_species_ids)

species_idxs <- c()
N_seeds <- c()
dxs_chill <- c()
Txs_chill <- c()
Txs_incub <- c()
N_census_perexp <- c()
start_census_idxs <- c()
end_census_idxs <- c()
exp_idxs <- c()
txs_start <- c()
txs_ends <- c()
N_germ <- c()

start_census_id <- 1
for(i in 1:N_exps){
  
  d_exp <- modeld[modeld$uniqueID %in% uniq_exp_ids[i],]
  d_exp <- unique(d_exp[,names(d_exp)[names(d_exp) != 'treatment']])
  d_exp <- d_exp[order(d_exp$germDuration),]
  
  if(length(unique(d_exp$coldStratDur)) > 1){stop()}
  if(length(unique(d_exp$germTempGen)) > 1){stop()}
  
  # cumulative number of germinated seeds at each census
  resp <- round(d_exp$nseeds, 0)
  resp <- apply_tol(resp, tolerance = ceiling(max(resp)*0.05))
  N_total <- d_exp$nseeds_total[1]
  if(max(resp) - N_total > 0.01 * N_total){
    stop('More germinated than possible!')
  }
  resp[resp > N_total] <- N_total
  
  # new germinated seeds in each census interval
  germ <- resp - c(0, resp[-length(resp)])
  if(any(germ < 0)){stop('Negative counts!')}
  
  # census times, from the start of chilling
  d_chill <- d_exp$coldStratDur[1]
  ends <- d_chill + d_exp$germDuration
  
  # a census at time 0 (no chilling, germDuration 0) is an empty interval: drop it
  if(any(germ[ends <= 0] > 0)){
    stop('Germination at time 0!')
  }
  germ <- germ[ends > 0]
  ends <- ends[ends > 0]
  starts <- c(0, ends[-length(ends)])
  
  N_cens_exp <- length(ends)
  
  species_idxs <- c(species_idxs, which(uniq_species_ids == d_exp$genusspecies[1]))
  N_seeds <- c(N_seeds, N_total)
  dxs_chill <- c(dxs_chill, d_chill)
  Txs_chill <- c(Txs_chill, d_exp$coldStratTemp[1])
  Txs_incub <- c(Txs_incub, d_exp$germTempGen[1])
  
  N_census_perexp <- c(N_census_perexp, N_cens_exp)
  start_census_idxs <- c(start_census_idxs, start_census_id)
  end_census_id <- start_census_id + N_cens_exp - 1
  end_census_idxs <- c(end_census_idxs, end_census_id)
  start_census_id <- end_census_id + 1
  
  exp_idxs <- c(exp_idxs, rep(i, N_cens_exp))
  txs_start <- c(txs_start, starts)
  txs_ends <- c(txs_ends, ends)
  N_germ <- c(N_germ, germ)
  
}

# Phylogeny: C_phy and clade (1 = angiosperm, 2 = gymnosperm)
stop()

# Prepare phylogeny
phylo <- ape::read.tree("/home/victor/projects/egret/analyses/output/egretPhylogenyFull.tre")
phylo <- phytools::force.ultrametric(phylo, method = "extend")
phylo$node.label <- seq(1, length(phylo$node.label), 1)
ape::is.ultrametric(phylo)

gymnos <- c("Juniperus_communis", "Juniperus_oxycedrus", "Hesperocyparis_arizonica", "Pseudotsuga_menziesii",
            "Pinus_roxburghii", "Pinus_heldreichii", "Pinus_sylvestris", "Pinus_halepensis", "Pinus_brutia",
            "Pinus_canariensis", "Pinus_bungeana", "Pinus_koraiensis", "Pinus_wallichiana", "Pinus_strobus",
            "Picea_orientalis", "Picea_abies", "Picea_sitchensis", "Picea_glauca",
            "Abies_amabilis", "Abies_procera", "Abies_grandis", "Abies_nordmanniana", "Abies_marocana",
            "Abies_chensiensis", "Abies_lasiocarpa", "Tsuga_heterophylla", "Tsuga_mertensiana", "Ginkgo_biloba")

spp <- uniq_species_ids 
angiogymno_idxs <- spp %in% gymnos + 1 

# One block per clade
C_phy <- matrix(0, length(spp), length(spp), dimnames = list(spp, spp))
for (c in 1:2) {
  tips <- spp[angiogymno_idxs == c]
  sub <- ape::keep.tip(phylo, tips)
  C_phy[tips, tips] <- ape::vcv(sub, corr = TRUE)[tips, tips]
}

# Check
all(diag(C_phy) == 1)
all(C_phy[angiogymno_idxs == 1, angiogymno_idxs == 2] == 0)


stan_data <- list(
  N_species = N_species,
  N_exps = N_exps,
  species_idxs = species_idxs,
  N_census_perexp = N_census_perexp,
  start_census_idxs = start_census_idxs,
  end_census_idxs = end_census_idxs,
  
  N_seeds = N_seeds,
  
  dxs_chill = dxs_chill,
  Txs_chill = Txs_chill,
  Txs_incub = Txs_incub,
  
  N_census = length(txs_ends),
  exp_idxs = exp_idxs,
  txs_start = txs_start,
  txs_ends = txs_ends,
  
  N_germ = N_germ,
  uniq_species = uniq_species_ids,
  angiogymno_idxs = angiogymno_idxs,
  C_phy = C_phy
)

saveRDS(stan_data, file = file.path('analyseSeedCues/survival/input', 'stan_data_79species.rds'))
