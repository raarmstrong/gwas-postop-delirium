[![DOI](https://zenodo.org/badge/1131018490.svg)](https://doi.org/10.5281/zenodo.18196798)

This repository contains the scripts and workflows used in the analyses for the paper "The genetic architecture of postoperative delirium after major surgery and its relationship with non-postoperative neurocognitive conditions". 

The scripts are designed to process UK Biobank data including linked HES data, perform case-control GWAS using REGENIE, and analyze polygenic risk scores.

---

## Data Access

The analyses in this repository rely on data from the UK Biobank. Access to this data requires an approved application through the UK Biobank Access Management System. The scripts do not include raw data, and users must obtain the data independently.

---

## Dependencies

* R with packages `tidyverse`, `readr`, `readxl`, `lubridate`, `data.table`
* REGENIE (version 3.2.2)
* Python, nextflow, docker/singularity for `pgsc_calc` workflow

---

## Case/control definition in UK Biobank

The following scripts define the cases and controls for each outcome in the UK Biobank cohort.

### 0_functions.R

Contains helper functions that other scripts import and use

### 1_init.R

Cleans filters UKB and HES data

### 2_findcases.R

Identifies cases and controls in the clean dataset

---

## Case-control GWAS

The following scripts run REGENIE for each outcome using genomic data preprocessed according to the MRC-IEU QC pipeline.

### 3_regenie_step1_final.sh

Runs step 1

### 4_regenie_step2_final.sh

Runs step 2, using output of step 1

### 5_concatenate.sh

Concatenate results from individual chromosomes

---

## Genetic correlation analyses

### Local genetic correlation (LAVA)

LAVA was performed using https://github.com/josefin-werme/LAVA. Default parameters and loci definitions were used as per the instructions in the readme. The ```run.univ.bivar()``` function was used to filter automatically based on the univariate signal.

---

## Polygenic risk score analyses

Polygenic scores were identified, downloaded, matched and calculated using the ```pgsc_calc``` workflow: https://pgsc-calc.readthedocs.io/en/latest/

### 6_prs_analysis.R

The score outputs from PGS Catalog are imported here and joined with the phenotype and demographic data from earlier steps. PRS association with outcomes then analysed.

---

## Acknowledgements

This research has been conducted using the UK Biobank Resource under Application Number 128619. This includes linked data provided by patients and collected by the NHS as part of their care and support and data assets made available by National Safe Haven as part of the Data and Connectivity National Core Study, led by Health Data Research UK in partnership with the Office for National Statistics and funded by UK Research and Innovation (grant ref MC_PC_20058).

Quality Control filtering of the UK Biobank data used the process described by R.Mitchell, G.Hemani, T.Dudding, L.Corbin, S.Harrison, L.Paternoster (https://data.bris.ac.uk/data/dataset/1ovaau5sxunp2cv8rcy88688v). 

This work was carried out using the computational and data storage facilities of the Advanced Computing Research Centre, University of Bristol (http://www.bristol.ac.uk/acrc/).
