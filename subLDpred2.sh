#!/bin/bash -l
#$ -S /bin/bash
#$ -l h_rt=02:00:00
#$ -l mem=8G
#$ -l tmpfs=8G
#$ -pe smp 32
#$ -t 1-2
#$ -N subLDpred2_2PGI
#$ -wd 
#$ -m be


export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export R_LIBS=~/Rlibs

## Set up job enviroment:
module -f unload compilers mpi gcc-libs
module load r/r-4.2.3

set -o errexit

WORKdir=

cd $WORKdir

sumstat=$(awk -F',' "NR==$SGE_TASK_ID {print \$1}" ${WORKdir}/sumstats_list.csv)                                       #take first column of excel input file
#type=$(awk -F',' "NR==$SGE_TASK_ID {print \$2}" ${WORKdir}/sumstats_list.csv)                                         #take second column of excel input file
type_raw=$(awk -F',' "NR==$SGE_TASK_ID {gsub(/\r/,\"\",\$2); gsub(/^ +| +\$/,\"\",\$2); print \$2}" ${WORKdir}/sumstats_list.csv)
type_lower=$(echo "$type_raw" | tr '[:upper:]' '[:lower:]')
if [[ "$type_lower" == "true" || "$type_lower" == "t" || "$type_lower" == "1" ]]; then
  type_arg=TRUE
else
  type_arg=FALSE
fi
ldref=hapmap3plus/
genofile=genoHapMap3plus_info95.rds
outfile=out/
sumstatdir=sumstats/

Rscript --vanilla ldpred2_auto_inf_qc.r -s $sumstat --type="$type_arg" -m $ldref -g $genofile -o $outfile -c 32 -d $sumstatdir

