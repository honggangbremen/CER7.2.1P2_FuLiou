#!/bin/csh -f

# SH configuration file
  setenv FF_CONFIG_FILE /homedir/ghong/sarb/CER7.2.1P2_FuLiou/configuration/ff.SWLWX.v7.20240828.hdf


#
# SYNI files
#
  setenv SS7_2 "Aqua-MODIS"
  setenv PS7_2 "Alpha4-Ed5"
  setenv CC7_2 "000000"
#
# TSIB files
#
  setenv SS7_3_4 "Aqua-MODIS"
  setenv PS7_3_4 "Alpha4-Ed5"
  setenv CC7_3_4 "000000"
#
# SAH Terra files
#
  setenv SS5   "Aqua-FM3-MODIS"
  setenv PS5   "Edition4A"
  setenv CC5   "405407"
#
# SAH Aqua files
#
  setenv SS5_2  "null"
  setenv PS5_2  "null"
  setenv CC5_2  "null"
#
# Ice Age files
#
  setenv SS5_5  "CERES"
  setenv PS5_5  "AFWA-Mesh16th"
  setenv CC5_5  "999999"
##
## MOA files
##
#  setenv SS12  "CERES"
#  setenv PS12  "GMAO-G541-Ed4"
#  setenv CC12  "400400"

#
# ERA5-MOA files
#
  setenv SS12  "CERES"
  setenv PS12  "ECMWF-ERA5-Ed5-Take3"
  setenv CC12  "999999"


  
#
# ECS files
#
  setenv SS4_2 "Aqua-MODIS"
  setenv PS4_2 "Beta2-Ed4"
  setenv CC4_2 "402403"
#
# ESNOW and EICE files
#
  setenv SS4_0 "CERES"
  setenv PS4_0_8 "NSIDC-CLASS"
  setenv CC4_0P1_8 "200201" 

  setenv PS4_0_16 "NSIDC-AFWA-Mesh16th"
  setenv CC4_0P1_16 "200200" 
# 
  setenv SAT   "Aqua"
  setenv INST  "FM3"
  setenv IMAG  "MODIS"
#
# MATCH files
#
  setenv SS_MATCH "Terra-Aqua-MODIS"
  setenv PS_MATCH "Edition4"
  setenv CC_MATCH "402402"
#
  setenv EntropyCode "true"
  setenv PristineCode "true"
  setenv TuningCode "false"
#
  setenv MCD_Col "C6"
#
  setenv SW7_2   "1185"
  setenv DATA7_2 "1185" 

# Set Input File Checking to Default
  setenv InputCheck "Enable" 

# Set Input Archives
  setenv InputArchive "/CERES_prd"
  setenv OutputArchive "$CERESHOME/sarb/data"

  setenv PROD "no"
  setenv DATE "201907"

  #setenv PERL5LIB /CERES/lib/rhel/perl-lib

