#!/bin/bash

#SBATCH configuration hidden

# concatenate, do p, zip

comp=$1

# concatenate
head -n 1 ${comp}_test_1_phenotype1.regenie > ${comp}_test_all.txt
tail -n +2 -q ${comp}_test_*_phenotype1.regenie >> ${comp}_test_all.txt

# do the p conversion
awk 'NR==1 {print; next} { $13 = 10^(-$13); print }' ${comp}_test_all.txt > ${comp}_test_all_p.txt

# do the columns for plink
sed -i 's/\bID\b/SNP/g' ${comp}_test_all_p.txt
sed -i 's/\bLOG10P\b/P/g' ${comp}_test_all_p.txt
# zip
gzip -c ${comp}_test_all_p.txt > ${comp}_test_all_p.txt.gz