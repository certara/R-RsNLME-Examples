# ******************************************************************************
# Script:  Example runner for converting a long-format NONMEM CSV to NLME wide format
#
# DISCLAIMER:
# This script is provided as-is as an illustrative example for educational and
# reference purposes only. It is NOT a validated or supported Certara software
# product and was NOT developed under the Software Development Life Cycle (SDLC)
# used for the Certara.RsNLME R package.
#
# While pivot_nonmem_wide() has been checked on tested sample datasets, this
# separated runner-script interface has not been separately QC'd. Users should
# review and verify outputs against their own requirements.
# ******************************************************************************

## run this script to convert *.csv LONG to WIDE format data
#
# This script expects the function and data file to be in the same folder
#
# see pivot_nonmem_wide.R for help on converter requirements and extensibility
# this script is set up for a standard NONMEM ready data file (with intact ID, DV and AMT columns)


# user input ----
# specify data file name (without extension)
fileName      <- "PKPD_Data" # exclude csv extension
pivotVariable <- "CMT"       # typically CMT or DVID


# function file
source("pivot_nonmem_wide.R")


wd = getwd()
dataFile <- paste0(wd,"/",fileName,".csv")
pivot_nonmem_wide(dataFileIn = dataFile,dataFileName=fileName,cmt_var = pivotVariable)
