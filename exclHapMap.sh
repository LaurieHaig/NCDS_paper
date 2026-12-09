#!/bin/bash -l
#$ -S /bin/bash
#$ -l h_rt=01:00:00
#$ -l mem=5G
#$ -l tmpfs=15G
#$ -pe smp 10
#$ -N exclHapMap
#$ -wd
#$ -m be

module purge
module load gcc-libs
module load plink/1.90b3.40
set -o errexit

IN=""
OUT="/SCZ_PGI/"

plink --bfile ${IN}NCDS_TOPMed_EUR --extract hapmap3plusinfo.snplist --make-bed --out ${OUT}NCDS_TOPMed_EUR-exc-hapmap3plusinfo
