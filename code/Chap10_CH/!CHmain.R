# /*******************************************************************************************************************************
# Program: 				  !CHmain.R
# Purpose: 				  Main file for the Child Health Chapter. 
# 						      The main file will call other syntax files that will produce the CH indicators and produce tables.
# Data outputs:			Coded variables and table output in excel tables.  
# Author: 				  Shireen Assaf	
# Date last modified:		August 17, 2022 by Shireen Assaf
# *******************************************************************************************************************************/
rm(list = ls(all = TRUE))

# libraries needed
library(tidyverse)  # most variable creation here uses tidyverse 
library(tidyselect) # used to select variables in FP_EVENTS.R
library(haven)      # used for Haven labeled DHS variables
library(labelled)   # used for Haven labeled variable creation
library(expss)      # for creating tables with Haven labeled data
library(xlsx)       # for exporting to excel
library(naniar)     # to use replace_with_na function
library(here)       # to get R project path
library(sjlabelled) # to set variables label
library(survey)     # to calculate weighted ratio for GAR

#path for R project
here()

# 分析対象となる年を指定
year <- 2009

# ソースコードのルートフォルダを指定
chap <- "Chap10_CH"

# 出力用のルートフォルダを指定
outputDir <- here("..", "/output", year) %>%
  normalizePath() %>%
  trimws() # 正規化してトリムする
# 出力用のルートフォルダが存在しない場合は作成
if (!dir_exists(outputDir)) {
  dir_create(outputDir)
}

# 各種の関数セット読み込み
source("myTools.R")

# 指定したルートフォルダ以下に存在するすべてのDHSファイル名の取得（-> dhsFiles）
source("nt_getDHSfiles.R")

# 設定した年に基づいて2種類のファイル名を取得します。
KRdatafile <- dhsFiles[[as.character(year)]]$KR
IRdatafile <- dhsFiles[[as.character(year)]]$IR
# *******************************************************************************************************************************
# KR file variables

#open dataset
KRdata <-  read_dta(KRdatafile)

source(here(paste0(chap,"/CH_SIZE.R")))
# Purpose: 	Code child size indicators

source(here(paste0(chap,"/CH_ARI_FV.R")))
# Purpose:	Code ARI indicators

source(here(paste0(chap,"/CH_DIAR.R")))
# Purpose:	Code diarrhea indicators

source(here(paste0(chap,"/CH_VAC.R")))
# Purpose:	Code vaccination indicators
# Note:     This code will create a data subset KRvac for children in the vaccination age group

source(here(paste0(chap,"/CH_STOOL.R")))
# Purpose:	Safe disposal of stool
# Note:     This code will create a data subset KRstool to selected for youngest child under age 2 living with the mother


# *******************************************************************************************************************************
stop('ここでまでくればOK🙆')
# *******************************************************************************************************************************

# do CH_tables.do
# *Purpose: 	Produce tables for indicators computed from above do files. 


# *******************************************************************************************************************************
# *******************************************************************************************************************************
 
# IR file variables
#open dataset
IRdata <-  read_dta(here(chap,IRdatafile))

source(here(paste0(chap,"/CH_KNOW_ORS.R")))
# Purpose: 	Code knowledge of ORS
# 
# *******************************************************************************************************************************

source(here(paste0(chap,"/CH_tables.R")))
# Purpose: 	Produce tables for indicators computed from above files. 


