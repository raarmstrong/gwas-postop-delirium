library(tidyverse)
library(data.table)

# read in results -----------------------------------------------------------

# combine scores

score_files <- list.files(SCORE_DIR, pattern = "score", full.names = FALSE)

scores <- data.frame(NULL)

for (f in score_files){
    
    score <- fread(paste0(SCORE_DIR, f)) %>% 
      select(score_id = `Polygenic Score ID & Name`, trait = `Reported Trait`, n_variants = `Number of Variants`) %>%
      mutate(n_variants = as.character(n_variants),
             n_variants = as.numeric(gsub(",", "", n_variants)),
             score_id = str_replace(score_id, " .*", ""))
    
    scores <- bind_rows(scores, score)
    
}

# phenotype

phenos <- data.frame(NULL)

compnames <- c("delirium")

for (comp in compnames){

    pheno <- fread(paste0(PHENO_DIR, comp, ".txt")) %>% 
        select(IID, phenotype1) %>% 
        mutate(comp = comp)
    
    phenos <- bind_rows(phenos, pheno)
    
}

match <- fread(paste0(RESULTS_DIR, "/match/plink_summary.csv")) %>% 
  filter(score_pass == TRUE & !duplicated(accession)) %>% 
  mutate(score_id = str_replace(accession, "_.*", "")) %>%
  select(score_id)

pgs_imp <- fread(paste0(RESULTS_DIR, "/score/aggregated_scores.txt.gz"), nThread = 14) %>% 
  filter(PGS %in% match$score_id) %>% 
  select(IID, PGS, SUM, AVG)

pgs_imp <- pgs_imp %>% 
  left_join(scores %>% select(-trait), by = c("PGS" = "score_id"), relationship = "many-to-one")

# do the linking with phenotype data

pgs_imp_phenos <- phenos %>% left_join(pgs_imp, by = c("IID", "comp"))

pgs_imp_phenos <- pgs_imp_phenos %>% 
  filter(!is.na(SUM))

# sum and standardise
pgs_imp_phenos_norm <- pgs_imp_phenos %>% 
  mutate(nSUM = SUM/n_variants) %>% 
  group_by(PGS) %>% 
  mutate(stdSUM = scale(SUM)[,1]) %>% 
  ungroup() %>% 
  select(-SUM, -AVG, -n_variants)


# average score per complication for each individual
# quintile per complication based on average scores

pgs_export <- pgs_imp_phenos_norm %>% 
  group_by(IID, comp) %>% 
  summarise(mean_SUM = mean(stdSUM), 
            phenotype1 = first(phenotype1)) %>% 
  ungroup() %>% 
  group_by(comp) %>% 
  mutate(quin = ntile(mean_SUM, 5)) %>% 
  ungroup()

pgs_export <- pgs_export %>% 
  left_join(linker, by = c("IID" = "ieu"), relationship = "many-to-one") %>% 
  select(eid = app,
         comp,
         phenotype1,
         pgs_score = mean_SUM,
         quin,
         tert)

#######
# run logistic regression to get ORs
#######

# bring in demographic data
# contains age at surgery, sex and other variables
basicdata <- read_csv(file.basic_demographics)

basic_all_pgs <- basicdata %>% 
  left_join(pgs_export %>% 
              select(-phenotype1), by = c("eid", "comp")) %>% 
  mutate(case = as.factor(case))

# run logistic regression per complication
all_output <- data.frame()

for (cn in c("delirium")){
  regdata <- basic_all_pgs %>% 
    filter(comp == cn) %>% 
    mutate(quin = as.factor(quin))
  
  unadj <- glm(case ~ quin, family = "binomial", data = regdata)
  adj <- glm(case ~ quin + age_surgery + sex, family = "binomial", data = regdata)
  
  or_output <- exp(coef(unadj)) %>% as.data.frame
  confint_output <- exp(confint(unadj)) %>% as.data.frame

  p_values <- summary(unadj)$coefficients[, "Pr(>|z|)"]
  
  this_output <- cbind(or_output, confint_output, p_values) %>% rownames_to_column("quintile")
  
  adj_or_output <- exp(coef(adj)) %>% as.data.frame %>% rownames_to_column("quintile")
  adj_confint_output <- exp(confint(adj)) %>% as.data.frame %>% rownames_to_column("quintile")

  p_values_adj <- summary(adj)$coefficients[, "Pr(>|z|)"] %>% as.data.frame %>% rownames_to_column("quintile")
  
  this_output <- this_output %>% 
    full_join(adj_or_output, by = "quintile", suffix = c("_unadj", "_adj")) %>% 
    full_join(adj_confint_output, by = "quintile",  suffix = c("_unadj", "_adj")) %>% 
    full_join(p_values_adj, by = "quintile", suffix = c("_unadj", "_adj")) %>% 
    filter(quintile != "(Intercept)") %>% 
    mutate(comp = cn)
  
  all_output <- bind_rows(all_output, this_output)
  
}

names(all_output) <- c("quintile", "or", "lower", "upper", "p_value", "adj_or", "adj_lower", "adj_upper", "p_value_adj", "comp")
all_output <- all_output %>% 
  mutate(quintile = str_sub(quintile, 5))

# NB: for sensivity analyses adjusting for additional covariates:
# e4_count: add factor(e4_count) to the glm formula
# cci: add factor(cci) to the glm formula