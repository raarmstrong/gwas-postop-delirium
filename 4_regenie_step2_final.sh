#!/bin/bash

#SBATCH configuration hidden

comp=${1}

config=config_step2_final.txt

bgen=$(awk -v ArrayTaskID=$SLURM_ARRAY_TASK_ID '$1==ArrayTaskID {print $2}' $config)
pheno=${comp}.txt
out=${comp}_test_${SLURM_ARRAY_TASK_ID}

module load apps/regenie/3.2.2

regenie \
 --step 2 \
 --bgen ${bgen} \
 --sample ${sample} \
 --covarFile ${pheno} \
 --covarCol age_surgery,sex,chip,PC1,PC2,PC3,PC4,PC5,PC6,PC7,PC8,PC9,PC10 \
 --covarColList age_surgery,PC1,PC2,PC3,PC4,PC5,PC6,PC7,PC8,PC9,PC10 \
 --catCovarList sex,chip \
 --phenoFile ${pheno} \
 --phenoCol phenotype1 \
 --bt \
 --cc12 \
 --bsize 2000 \
 --firth --approx \
 --pred ${comp}_pred.list \
 --out ${out}

# NB: for sensitivity analyses including additional covariates:
# e4_count: add to covarCol and catCovarList
# cci: add to covarCol and catCovarList