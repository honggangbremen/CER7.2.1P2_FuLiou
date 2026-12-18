#!/bin/csh

#$ -S /bin/csh
#$ -l arch=lx-amd64
#$ -q scf.q
#$ -o /CERES/clouds/workArea/hong/temp/sarb/data/debug.log
#$ -e /CERES/clouds/workArea/hong/temp/sarb/data/debug.err

echo "===== SGE ENVIRONMENT ====="
date
hostname
pwd
echo "HOME=$HOME"
echo "SHELL=$SHELL"
echo "PATH=$PATH"
echo "LD_LIBRARY_PATH=$LD_LIBRARY_PATH"

echo "===== DIRECTORY ====="
cd /homedir/ghong/sarb/CER7.2.1P2_FuLiou/rcf/
echo "PWD=$cwd"
ls -l run_CER7.2.1P2.pl
ls -l pcf/CER7.2.1P2_FuLiou_PCF_Aqua-MODIS_Alpha4-Ed5_000000.202007Z001

echo "===== PERL ====="
which perl
perl -v

echo "===== END ====="
