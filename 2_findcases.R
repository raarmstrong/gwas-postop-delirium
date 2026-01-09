# get filenames/locations
source(CONFIG_FILE)

# set complication --------------------------------------------------------

# delirium F05* "Delirium, not induced by alcohol and other psychoactive substances"
# AF I489 "Atrial fibrillation and atrial flutter, unspecified"
# AKI N17 "Acute kidney failure"
# SSI T814 "Infection following a procedure, not eleewhere classified"
# Stroke I61|I63|I64 "Intracerebral haemorrhage","Cerebral infarction", "Stroke, not specified as haemorrhage or infarction"

# set list

comps <- list("delirium" = "F05")

compnames <- c("delirium")

# find them ---------------------------------------------------------------

# list to populate
linked_all <- list()

# loop through complications
for(i in 1:length(comps)){
  
  # set complication of interest
  compname <- names(comps)[i]
  comp <- comps[[i]]
  
  # find cases (first diagnosis only) and save to file
  cases <- findICD(comp,compname)
  
  # link procedures and save to file
  linked <- linkOps(hesin_oper_count)

  # return all list to environment
  linked_all[[compname]] <- linked
  rm(linked)
}

# weighting by time within episode ----------------------------------------

# add fixes from thresholding here

# epidur is available from hesin_raw - as.numeric(epiend-opdate)/epidur (doesn't work if episode coded incorrectly!)
# set weights >1 to 1
# only need to do this for linked_inc as others don't have the negative dates the same way

for(i in 1:length(linked_all)){
    linked_all[[i]] <- linked_all[[i]] %>% 
      # calculate weight for those in same episode
      mutate(post = if_else(same_ep == TRUE, epiend-opdate, NA)) %>% 
      # filter those which are not same episode, or who have postoperative days >0
      # i.e. exclude those with no postoperative days in episode (because v unlikely complication occured on that final day)
      # the majority of these (approx 331/489, 68%, are 1 day episodes)
      # appropriate to remove two less than 0 (both SSI) as data inconsistent
      filter(is.na(post) | post>0) %>% 
      mutate(weight = if_else(same_ep == TRUE,
        as.numeric(epiend-opdate)/as.numeric(epiend-epistart.oper),1)) %>% 
      # if comes out >1 due to opdate being earlier, then weight should be 1 anyway (1, 3, 2, 1, 1 cases)
      # there are no negative weights
      mutate(weight = if_else(
        weight>1, 1, weight)) %>% 
      select(-post)
}

# combine together from list ----------------------------------------------

# combine together for the inc group

all_cases <- data.frame(NULL)

for (i in 1:length(linked_all)){
  
  all_cases <- rbind(all_cases,
                     linked_all[[i]])
  
}

# controls - ----------------------------------------------------------------
# i.e. surgical patients without the complication
# excluding those with a previous diagnosis (as with the cases)

controls_all <- list()

for(i in 1:length(linked_all)){
  controls_all[[i]] <- findControls(linked_all[[i]])

  names(controls_all)[[i]] <- names(linked_all)[[i]]
}

# combine together 

all_controls <- data.frame(NULL)

for (i in 1:length(controls_all)){
  
  inc <- controls_all[[i]] %>% mutate(cont = names(controls_all)[[i]])
  
  all_controls <- rbind(all_controls,
                        inc)
  
}

# combine cases controls in one -------------------------------------------

all_cc <- all_cases %>% 
  mutate(case = 1) %>% 
  bind_rows(all_controls %>% 
              mutate(case = 0) %>% 
              rename(comp = cont))

# separate out
cc_delirium <- all_cc %>% filter(comp == "delirium")

# gwas export ----------------------------------------------------
# based on first half of episode only

# import linkers and covariates
linker <- read_csv(file.linker)
covariates <- read_table(file.covariates, 
                         col_names = FALSE)
colnames(covariates) <- c("FID", "IID", "sex", "chip")

covariates_pc <- read_table(file.covariates_pc, 
                            col_names = FALSE)
colnames(covariates_pc) <- c("FID", "IID", "sex", "chip", "PC1","PC2","PC3","PC4","PC5","PC6","PC7","PC8","PC9","PC10")

for(comp in compnames){
  makePhenoThresh(comp, threshold=0.5)
}