#!/bin/bash

#SBATCH configuration hidden

config=config_step1_final.txt

input=$(awk -v ArrayTaskID=$SLURM_ARRAY_TASK_ID '$1==ArrayTaskID {print $2}' $config)
output=$(awk -v ArrayTaskID=$SLURM_ARRAY_TASK_ID '$1==ArrayTaskID {print $3}' $config)

module load apps/regenie/3.2.2

regenie \
 --step 1 \
 --bed ${chr1-22_merged} \
 --extract qc_pass.snplist \
 --keep qc_pass.id \
 --covarFile ${input} \
 --covarCol age_surgery,sex,chip,PC1,PC2,PC3,PC4,PC5,PC6,PC7,PC8,PC9,PC10 \
 --covarColList age_surgery,PC1,PC2,PC3,PC4,PC5,PC6,PC7,PC8,PC9,PC10 \
 --catCovarList sex,chip \
 --phenoFile ${input} \
 --phenoCol phenotype1 \
 --bt \
 --bsize 1000 \
 --cc12 \
 --out ${output}

# NB: for sensitivity analyses including additional covariates:
# e4_count: add to covarCol and catCovarList
# cci: add to covarCol and catCovarList