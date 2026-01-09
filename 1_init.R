
# packages, functions, locations ----------------------------------------------------------------

library(tidyverse)
library(readr)
library(readxl)
library(lubridate)

# get filenames/locations
source(CONFIG_FILE)

# define functions
source("0_functions.R")

# keys --------------------------------------------------------------------

key_opcs <- read_tsv(file.opcskey) %>% 
  select(coding,meaning)

key_spec <- read_tsv(file.speckey) %>% 
  select(coding,meaning)

key_tretspef_uni <- read_tsv(file.tretspef_unikey) %>% 
  select(coding,meaning)

key_mainspef_uni <- read_tsv(file.mainspef_unikey) %>% 
  select(coding,meaning)

key_admimeth_uni <- read_tsv(file.admimeth_unikey) %>% 
  select(coding,meaning)

key_ethnicity <- read_tsv(file.demogkey) %>% 
  select(coding,meaning)

key_smoking <- read_tsv(file.smoking_key) %>% 
  select(coding,meaning)

key_alcohol <- read_tsv(file.alcohol_key) %>% 
  select(coding,meaning)

# main hes ----------------------------------------------------------------

# main hes table

hesin_raw <- read_delim(file.hesin,
                        delim = "\t", escape_double = FALSE, 
                        trim_ws = TRUE) %>% 
  select(eid, 
         ins_index, 
         epistart, epiend, epidur, epiorder,
         spell_index, spell_seq, spelbgin, spelend, speldur,
         admidate, admimeth_uni, # elective or emergency
         classpat_uni, intmanag_uni, # inpatient or daycase
         mainspef_uni, tretspef_uni, 
         disdate, dismeth_uni
  )

hesin_raw <- hesin_raw %>% 
  mutate(across(.cols = c(epistart, epiend, admidate, disdate), ~dmy(.)),
         admimeth_uni = case_when(
           str_starts(admimeth_uni, "1") ~ "elective",
           str_starts(admimeth_uni, "2") ~ "emergency",
           str_starts(admimeth_uni, "3") ~ "maternity",
           str_starts(admimeth_uni, "4") ~ "psychiatry",
           str_starts(admimeth_uni, "5") ~ "transfer",
           str_starts(admimeth_uni, "6") ~ "deferred",
           str_starts(admimeth_uni, "7") ~ "other",
           admimeth_uni %in% c("8000", "9000") ~ "not_app_known"),
         classpat_uni = if_else(between(classpat_uni, 2000, 2005), "daycase", "other"),
         intmanag_uni = case_when( # https://biobank.ctsu.ox.ac.uk/showcase/coding.cgi?id=271)
           intmanag_uni %in% c(100, 300, 500) ~ "inpatient",
           intmanag_uni %in% c(200, 400) ~ "daycase",
           intmanag_uni %in% c(800, 900) ~ "not_app_known"),  
         dismeth_uni = case_when( # https://biobank.ctsu.ox.ac.uk/showcase/coding.cgi?id=268
           between(dismeth_uni, 1000, 2004) ~ "discharged",
           between(dismeth_uni, 3000, 3004) ~ "death",
           between(dismeth_uni, 4000, 5000) ~ "not_app_known")) %>% 
  left_join(key_tretspef_uni, by = c("tretspef_uni" = "coding")) %>% 
  select(-tretspef_uni) %>% 
  rename(tretspef_uni = meaning) %>% 
  left_join(key_mainspef_uni, by = c("mainspef_uni" = "coding")) %>% 
  select(-mainspef_uni) %>% 
  rename(mainspef_uni = meaning)


# diagnoses -------------------------------------------------------------

# diagnoses table

hesin_diag_raw <- read_delim(file.hesin_diag,
                         delim = "\t", escape_double = FALSE, 
                         trim_ws = TRUE)

# sort diagnoses for complications

hesin_diag <- hesin_diag_raw %>% 
  select(-c(diag_icd9, diag_icd9_nb, diag_icd10_nb)) %>% 
  filter(!is.na(diag_icd10))

# operations --------------------------------------------------------------

# operation table

hesin_oper_raw <- read_delim(file.hesin_oper, 
                             delim = "\t", escape_double = FALSE, 
                             trim_ws = TRUE)


# tidy operation data -----------------------------------------------
demog_fields <- c(90 # baseline date
) 

date_baseline <- data.table::fread(file.demog,
                               select = c(1,
                                          demog_fields),
                               showProgress = TRUE,
                               nThread = 16)
colnames(date_baseline) <- c("eid",
                         "date"
                         )

# sort missing opdate
# filter out those before baseline

hesin_oper <- hesin_oper_raw %>% 
  # remove those with missing/no opcs4 code
  filter(!is.na(oper4)) %>% 
  select(-c(oper3,oper3_nb,oper4_nb,posopdur,preopdur)) %>% 
  # join fields from hes mastersheet
  left_join(hesin_raw %>% 
              select(eid, ins_index, epistart, epiend, admidate, admimeth_uni, mainspef_uni, tretspef_uni, classpat_uni),
            by = c("eid", "ins_index")) %>% 
  # sort the missing opdates by assigning episode start date - reduces missing opdate from 900000 to 15000 and they are all in the 1990s
  mutate(opdate = dmy(opdate),
         opdate = if_else(
           is.na(opdate), epistart, opdate)) %>% 
  # if admidate missing, use epistart
  mutate(admidate = coalesce(admidate, epistart)) %>% 
  # add baseline date of enrolment, filter out procedures before enrolment
  left_join(date_baseline %>%
              select(eid, baselinedate = date), by = "eid") %>% 
  filter(opdate > baselinedate)


# sort procedure code and grade -------------------------------------------

# first remove daycase

hesin_oper <- hesin_oper %>% 
  filter(classpat_uni != "daycase") %>% 
  select(-classpat_uni)

# option 1:
# https://academic.oup.com/bja/article/119/2/249/4049141
# ‘inclusive’ procedures that might be considered surgery, 
# ‘intermediate’ procedures routinely undertaken in an operating theatre and/or under general or regional anaesthesia
# ‘restrictive’ category major procedures
# 1179 inclusive category of surgery
# 1047 intermediate category
# 553 restrictive category

opcs4 <- list()
opcs4$inc <- read_excel(file.opcscodes, 
                        sheet = "inclusive")
opcs4$int <- read_excel(file.opcscodes, 
                        sheet = "intermediate")
opcs4$res <- read_excel(file.opcscodes, 
                        sheet = "restrictive")

# make flat version
opcs4_flat <- bind_rows(
  opcs4$res,
  opcs4$int %>% filter(!intermediate %in% opcs4$res$restrictive),
  opcs4$inc %>% filter(!inclusive %in% opcs4$int$intermediate)) %>% 
  pivot_longer(cols = c("inclusive", "intermediate", "restrictive"), names_to = "opcat_abbott") %>% 
  filter(!is.na(value)) %>% 
  rename(oper4_short = value)

# need to mutate the code to match (three characters only)
hesin_oper <- hesin_oper %>% 
  mutate(oper4short = substr(oper4, 1, 3)) %>% 
  mutate(opcat_abbott = if_else(
    oper4short %in% opcs4["res"][[1]][[1]], "restrictive",
    if_else(
      oper4short %in% opcs4["int"][[1]][[1]], "intermediate", 
      if_else(
        oper4short %in% opcs4["inc"][[1]][[1]], "inclusive", "noc")))) %>% 
  select(-oper4short)

# option 2:
# import bupa grades and tidy
# https://codes.bupa.co.uk/procedures (accessed 12/05/2021)
bupa <- read_excel(file.bupa,
                   col_types = c("text", "text", "skip",
                                 "skip", "text", "skip", "skip", "skip",
                                 "text", rep("skip", 9)
                   )) %>% 
  filter(str_starts(`Charge Code: Charge code`, "[[:alpha:]]")) %>% 
  rename(coding = "Charge Code: Charge code",
         description = "Description",
         category_surgeon = "Surgeon's category",
         category_hospital = "Hospital category") %>% 
  mutate(grade = case_when(
    str_detect(category_hospital, "MINOR") ~ "minor",
    str_detect(category_hospital, "INT") ~ "intermediate",
    str_detect(category_hospital, "MAJOR") ~ "major",
    str_detect(category_hospital, "CMO") ~ "complex")) %>% 
  filter(!is.na(grade)) %>% 
  mutate(coding = substr(coding, 1, 4),
         coding = str_remove(coding, "0+$")) %>% 
  distinct(coding, .keep_all = TRUE) %>% 
  select(coding, description, grade)

# make flat version of bupa

# problem with three character versions of codes clashing with 4 character

bupa_flat <- bupa %>% 
  mutate(coding = if_else(str_length(coding) == 2 , paste0(coding,"0"), coding)) 

opcats_flat <- bupa_flat %>% 
  select(oper4 = coding,
         opcat_bupa = grade) %>% 
  mutate(oper4_short = if_else(str_length(oper4) == 3, oper4, NA),
         oper4 = if_else(str_length(oper4) == 3, NA, oper4)) %>% 
  full_join(opcs4_flat)

# link to existing set
hesin_oper <- hesin_oper %>% 
  left_join(bupa %>% select(coding, opcat_bupa = grade), by = c("oper4" = "coding")) %>% 
  mutate(opcat_bupa = replace_na(opcat_bupa, "noc"))

# tidy

# get rid of those which are noc in both - e.g X998 'no procedure performed'
# and set the major/complex, restrictive element
# there are duplicates of same opdate and procedure code in different ins_index
# keep ins_index minimum?

hesin_oper <- hesin_oper %>% 
  filter(opcat_bupa %in% c("major","complex") | (opcat_bupa == "noc" & opcat_abbott == "restrictive"))

hesin_oper <- hesin_oper %>% 
  arrange(eid,ins_index) %>% 
  distinct(pick(eid,opdate,oper4), .keep_all = TRUE)

# if multiple - keep level 1
# if not multiple - keep
# if multiple with no level 1...
# need heirachy to decide between multiple secondaries on same date
# also should you keep 1 and then any 2s that are on later dates within same admission?

# 1. if multiple on same day, keep the one that is level 1 (if there is one) - 31000 have level >1
refined <- hesin_oper %>% 
  group_by(eid,opdate) %>% 
  filter(level == min(level)) %>% 
  ungroup %>% 
  mutate(idid = row_number())
# 2. if multiple on same day and all level 2, keep major>intermediate>restrictive>bupa(noc)

# this finds all the ones with more than one procedure on the same day and applies tiebreak criteria to rank 1-9
tiebreak <- refined %>% 
  group_by(eid,opdate) %>% 
  filter(n()>1) %>% 
  mutate(tiebreak = case_when(
    opcat_bupa == "complex" & opcat_abbott == "restrictive" ~ 1,
    opcat_bupa == "complex" & opcat_abbott == "intermediate" ~ 2,
    opcat_bupa == "complex" & opcat_abbott == "inclusive" ~ 3,
    opcat_bupa == "complex" & opcat_abbott == "noc" ~ 4,
    opcat_bupa == "major" & opcat_abbott == "restrictive" ~ 5,
    opcat_bupa == "major" & opcat_abbott == "intermediate" ~ 6,
    opcat_bupa == "major" & opcat_abbott == "inclusive" ~ 7,
    opcat_bupa == "major" & opcat_abbott == "noc" ~ 8,
    opcat_bupa == "noc" & opcat_abbott == "restrictive" ~ 9)) %>% 
  # then selects the one(s) with highest rank
  filter(tiebreak == min(tiebreak)) %>% 
  select(eid,opdate,ins_index,arr_index,idid,tiebreak) %>% 
  ungroup()

# this finds those where there is only one with the highest rank, and returns winner
# previously this was group by eid/opdate/ins_index: think the ins_index is a mistake due to multiple ins on same day in some people
tiebreak1 <- tiebreak %>% 
  group_by(eid,opdate) %>% 
  filter(n()==1) %>% 
  ungroup() %>% 
  mutate(winner = 1)

# 3. if still multiple, keep minimum array index

# this takes those where more than one procedure on same date with same tiebreak rank
tiebreak2 <- tiebreak %>% 
  group_by(eid,opdate) %>% 
  filter(n()>1) %>% 
  # and selects the min arr_index - but won't fix where multiple ins_index per person
  filter(arr_index == min(arr_index)) %>% 
  ungroup() %>% 
  mutate(winner = 1)

tiebreak_12 <- bind_rows(tiebreak1,tiebreak2)

# need to flag that they're duplicates and then remove the ones that aren't the winner

losers <- refined %>% 
  left_join(tiebreak_12 %>% select(eid, opdate, idid, winner), by = c("eid", "opdate", "idid")) %>% 
  group_by(eid,opdate) %>% 
  filter(n()>1) %>% 
  # each group should have a winner == 1 and losers where winner == NA
  filter(is.na(winner)) %>% 
  ungroup() %>% 
  select(idid)

# still duplicates where same opdate but different ins_index
# think solution is to keep both codes
# this finds all that are still tied, adds the second procedure to the min ins_index and returns
tiebreak3 <- refined %>% 
  filter(!idid %in% losers$idid) %>% 
  mutate(tied = 1) %>% 
  group_by(eid,opdate) %>% 
  filter(n()>1) %>% 
  arrange(ins_index, .by_group = TRUE) %>% 
  mutate(oper4_2 = if_else(
    ins_index == min(ins_index), lead(oper4), NA)) %>% 
  ungroup() %>% 
  select(idid, tied, oper4_2)

# so now need to get rid of the rows that are tied without an oper4_2

hesin_oper <- refined %>% 
  filter(!idid %in% losers$idid) %>% 
  left_join(tiebreak3, by = "idid") %>% 
  filter(is.na(tied) | (tied == 1 & !is.na(oper4_2))) %>% 
  select(-c(idid,tied))

# add flag for repeat procedure within admission and repeat procedure since start

hesin_oper_count <- hesin_oper %>%
  group_by(eid) %>% 
  arrange(opdate, .by_group = TRUE) %>% 
  mutate(count_all = row_number()) %>% 
  ungroup() %>% 
  group_by(eid,ins_index) %>%
  arrange(opdate, .by_group = TRUE) %>% 
  mutate(count_ins = row_number()) %>% 
  ungroup()
