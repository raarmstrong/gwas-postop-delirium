# find complications by ICD10 (first diagnosis only)----------------------------

findICD <- function(comp,compname){
  hesin_diag %>% 
    filter(str_detect(diag_icd10, comp)) %>% 
    mutate(comp = compname) %>% 
    left_join(hesin_raw %>% 
                select(eid, ins_index, epistart, epiend, admidate),
              by = c("eid", "ins_index")) %>% 
    # filter down to first diagnosis
    group_by(eid) %>% 
    filter(epistart == min(epistart)) %>% 
    # remove duplicate epistarts
    distinct(pick(eid,epistart), .keep_all = TRUE)
}

# link operations ---------------------------------------------------------

# link to operation data
linkOps <- function(oper) {
  # first do the join
  a <- oper %>% 
    inner_join(cases %>% 
                 select(eid, diag_icd10, comp, epistart), by = "eid", suffix = c(".oper",".comp"), relationship = "many-to-many")
  # moderate: same episode as surgery and within 14 days if start, or 0-30 days after operation date
  linked <- a %>% 
    filter((epistart.oper == epistart.comp & epistart.comp-opdate >=-14) | 
             between(epistart.comp-opdate, duration(0, units = "days"), duration(30, units = "days"))) %>% 
    mutate(same_ep = if_else(epistart.oper == epistart.comp, 1, 0),
                         diff = epistart.comp-opdate) %>%
    group_by(eid,opdate) %>% 
    # keep the earliest recorded diagnosis that matches
    filter(epistart.comp == min(epistart.comp)) %>% 
    ungroup() %>% 
  # filter down to index procedure (first in admission)
    group_by(eid, admidate) %>% 
    filter(opdate == min(opdate)) %>% 
    ungroup() %>% 
  # and where epistart comp is duplicated, need to take earliest opdate
    group_by(eid, epistart.comp) %>% 
    filter(opdate == min(opdate)) %>% 
    ungroup()
    
  return(linked)
}

# find controls -----------------------------------------------------------

findControls <- function(cases){

  # get ids that are not cases but had qualifying surgery
  control_oper <- hesin_oper_count %>% 
    filter(!eid %in% cases$eid) %>% 
    # only keep earliest procedure so each eid only appears once
    group_by(eid) %>% 
    filter(opdate == min(opdate)) %>% 
    ungroup()
  
  # and then remove those who had the diagnosis previously
  if (names(comps)[i] == names(linked_all)[i]){
    
    control_diag <- findICD(comps[[i]],names(comps)[i]) %>%
      inner_join(control_oper, by = "eid", suffix = c(".comp",".op")) %>% 
      filter(epistart.comp < opdate) %>% 
      select(eid)
    
    control_done <- control_oper %>% 
      filter(!eid %in% control_diag$eid)
    
  } else {
    print("Error")
  }
  
  return(control_done)
}




# threshold weights and make binary ---------------------------------------

makePhenoThresh <- function(compname, threshold=0.5){
  # set weight threshold
  i <- threshold
  
  # get cases
  cases <- linked_all[[compname]] %>% 
    filter(same_ep == FALSE | (same_ep == TRUE & weight>=i)) %>% 
    mutate(phenotype1 = 2) %>% 
    select(eid,phenotype1)

  # get controls
  controls <- controls_all[[compname]] %>% 
    select(eid) %>% 
    mutate(phenotype1 = 1)

  # join and attach other stuff
  both <- bind_rows(cases,
                    controls) %>%
    left_join(linker, by = c("eid" = "app")) %>% 
    mutate(FID = ieu,
            IID = FID) %>% 
    select(FID, IID, phenotype1) %>% 
    left_join(covariates, by = c("FID", "IID")) %>% 
    na.omit

  # output
  write.table(both, file = paste0("data/final/", compname, "_", i, ".txt"), sep = " ", row.names = FALSE, quote = FALSE)

}