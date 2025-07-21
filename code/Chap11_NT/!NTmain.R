# /*******************************************************************************************************************************
# Program: 				NTmain.R
# Purpose: 				Main file for the Nutrition Chapter. 
# 						    The main file will call other do files that will produce the NT indicators and produce tables.
# Data outputs:		coded variables and table output in excel tables.  
# Author: 				Shireen Assaf 
# Date last modified:		February 4, 2021
# 
# *******************************************************************************************************************************/

rm(list = ls(all = TRUE))

# libraries needed
library(tidyverse)  # most variable creation here uses tidyverse 
library(tidyselect) # used to select variables in FP_EVENTS.R
library(haven)      # used for Haven labeled DHS variables
library(labelled)   # used for Haven labeled variable creation
library(expss)      # for creating tables with Haven labeled data
library(rJava)      # required for xlsx package
library(xlsx)       # for exporting to excel
library(naniar)     # to use replace_with_na function
library(here)       # to get R project path
library(fs)         # for file path manipulation
library(openxlsx) 　# for exporting to excel

#path for R project
here()
dataRoot <- here("..", "..", "2012") %>%
  path_abs() %>%
  trimws()

# path for this chapter. This is also where the data is stored
chap <- "Chap11_NT"

source("myTools.R")
source(paste0(chap,"/nt_getDHSfiles.R"))

KRdatafile <- dhsFiles$`2005`$KR
PRdatafile <- dhsFiles$`2005`$PR
IRdatafile <- dhsFiles$`2005`$IR
HRdatafile <- dhsFiles$`2005`$HR

# *******************************************************************************************************************************
# # KR Files
# KRdatafile <- "/PEKR6IDT/PEKR6IFL.DTA"
# # PR Files
# PRdatafile <- "/PEPR6IDT/PEPR6IFL.DTA"
# # IR Files
# IRdatafile <- "/PEIR6IDT/PEIR6IFL.DTA"
# # MR Files
# MRdatafile <- "usePR"
# # HR Files
# HRdatafile <- "/PEHR6IDT/PEHR6IFL.DTA"
# ****************************

# KR file variables

# Note: For the NT_MICRO do file, you need to merge the KR with the HR file. 
# The merge will be performed before running any of the do files below. 
#open HR file

# ファイルのパスとして結合
HRdata <-  read_dta(HRdatafile)

# rename IDs
HRdata <- HRdata %>%
  mutate(v001=hv001) %>%
  mutate(v002=hv002) 

# 対象の列名
vars_to_keep <- c("v001", "v002", "hv234a")
# 存在する列だけ抽出
existing_vars <- vars_to_keep[vars_to_keep %in% names(HRdata)]
# 存在しない列をNAで作成
missing_vars <- setdiff(vars_to_keep, existing_vars)
for (var in missing_vars) {
  HRdata[[var]] <- NA  # NAを代入（必要ならどのNAかも指定可能：NA_character_など）
}
# 順序を保って選択
HRtemp <- HRdata[, vars_to_keep]

# * open IR dataset
KRdata <-  read_dta(KRdatafile)
#perform merge
KRdata <- merge(KRdata,HRtemp,by=c("v001", "v002"))
rm(HRtemp)

# Calculate age of child. If b19 is not available in the data use v008 - b3
if ("TRUE" %in% (!("b19" %in% names(KRdata))))
  KRdata [[paste("b19")]] <- NA
if ("TRUE" %in% all(is.na(KRdata$b19)))
{ b19_included <- 0} else { b19_included <- 1}

if (b19_included==1) {
  KRdata <- KRdata %>%
    mutate(age = b19)
} else {
  KRdata <- KRdata %>%
    mutate(age = v008 - b3)
}


source(here(paste0(chap,"/NT_CH_MICRO.R")))
# Purpose: 	Code micronutrient indicators
 
source(here(paste0(chap,"/NT_BF_INIT.R")))
# Purpose:   Code initial breastfeeding indicators

#source(here(paste0(chap,"/NT_BF_MED.do"))) 
# Purpose: 	Code breastfeeding indicators


#############
# Note: The following files select for the youngest child under 2 years living with the mother. 
# Therefore a subset of the KR file (KRiycf)  will be produced to select for these children. 
# Open KR file - if not open from code above
# KRdata <-  read_dta(here(chap,KRdatafile))


#create subset of KRfile to select for children for IYCF indicators
KRiycf <- KRdata %>%
  subset(age < 24 & b9==0) %>% # children under 24 months living at home
  arrange(caseid, bidx) %>% # make sure the data is sorted
  subset(is.na(lag(caseid)) | caseid!=lag(caseid)) # select just the youngest

source(here(paste0(chap,"/NT_IYCF.R")))
# Purpose: 			Code to compute infant and child feeding indicators
# 

source(here(paste0(chap,"/NT_tables_KR.R")))
# Purpose: 	Produce tables for indicators computed from KR file. This includes the KRiycf data. 



# *******************************************************************************************************************************
# *******************************************************************************************************************************
# PR file variables

# open dataset
PRdata <-  read_dta(PRdatafile)
 
source(here(paste0(chap,"/NT_CH_NUT.R")))
# Purpose: 	Code child's anthropometry indicators

source(here(paste0(chap,"/NT_tables_PR.R")))
# Purpose: 	Produce tables for indicators computed from the PR file 

# *******************************************************************************************************************************
stop('ここでまでくればOK🙆')
# *******************************************************************************************************************************


# *******************************************************************************************************************************
# *******************************************************************************************************************************
# HR file variables
 
# open dataset
HRdata <-  read_dta(HRdatafile)

source(here(paste0(chap,"/NT_SALT.R")))
# Purpose: 	Code salt indicators

source(here(paste0(chap,"/NT_tables_HR.R")))
# Purpose: 	Produce tables for indicators computed from HR file. 
# *******************************************************************************************************************************
# *******************************************************************************************************************************
# IR file variables

# A merge with the HR file is required to compute one of the indicators. 
# open HR file
HRdata <-  read_dta(HRdatafile)
# rename IDs
HRdata <- HRdata %>%
  mutate(v001=hv001) %>%
  mutate(v002=hv002) 
# keep relevant vars
HRtemp =subset(HRdata, select=c(v001, v002, hv234a))
# * open IR dataset
IRdata <-  read_dta(IRdatafile)
#perform merge
IRdata <- merge(IRdata,HRtemp,by=c("v001", "v002"))
rm(HRtemp)

source(here(paste0(chap,"/NT_WM_NUT.R")))
# Purpose: 	Code women's anthropometric indicators

source(here(paste0(chap,"/NT_tables_adults.R")))
# Purpose: 	Produce tables for indicators computed from IR file. 
# Note:		  The indicators are filtered for age 15-49. This can be changed if required for all women/men. 

# *******************************************************************************************************************************
# *******************************************************************************************************************************
# MR file variables

# A merge with the PR file is required to compute the indicators below.
# open PR file
PRdata <-  read_dta(PRdatafile)
# rename IDs
PRdata <- PRdata %>%
  mutate(mv001=hv001) %>%
  mutate(mv002=hv002) %>%
  mutate(mv003=hvidx) 
# keep relevant vars
PRtemp =subset(PRdata, select=c(mv001, mv002, mv003, hv042, hb55, hb56, hb57, hb40, hv103))

if (MRdatafile == "usePR") {
  # If using the PR file as MR file, then we need to rename the variables
  # 男性（例：15～59歳）を抽出し MRdata に格納
  MRdata <- PRdata %>%
    filter(hv104 == 1, hv105 >= 15, hv105 <= 59) %>%
    mutate(mv001 = hv001,
           mv002 = hv002,
           mv003 = hvidx)
} else {
  # If using the MR file, then we keep the variable names as is.
  #open MR dataset
  MRdata <-  read_dta(MRdatafile)
  #perform merge
  MRdata <- merge(MRdata,PRtemp,by=c("mv001", "mv002", "mv003"))
  rm(PRtemp)
}

source(here(paste0(chap,"/NT_MN_NUT.R")))
# Purpose: 	Code men's anthropometric indicators

source(here(paste0(chap,"/NT_tables_adults.R")))
# Purpose: 	Produce tables for indicators computed from MR file. 
# Note:	 The indicators are filtered for age 15-49. This can be changed if required for all women/men. 

# *******************************************************************************************************************************
# *******************************************************************************************************************************