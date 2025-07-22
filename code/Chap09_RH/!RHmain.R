# *******************************************************************************************************************************
# Program: 				!RHmain.R
# Purpose: 				Main file for the Reproductive Health Chapter. 
#						      The main file will call other do files that will produce the RH indicators and produce tables.
# Data outputs:		coded variables and table output in excel tables.
# Author: 				Shireen Assaf 
# Date last modified:		September 29, 2021 by Shireen Assaf
# Notes:					
# *******************************************************************************************************************************

rm(list = ls(all = TRUE))

# libraries needed
library(tidyverse)  # most variable creation here uses tidyverse 
library(tidyselect) # used to select variables in FP_EVENTS.R
library(haven)      # used for Haven labeled DHS variables
library(labelled)   # used for Haven labeled variable creation
library(expss)    # for creating tables with Haven labeled data
library(xlsx)     # for exporting to excel
library(naniar)   # to use replace_with_na function
library(here)       # to get R project path
library(fs)

#path for R project
here()

# 分析対象となる年を指定
year <- 2012

# ソースコードのルートフォルダを指定
chap <- "Chap09_RH"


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

# 設定した年に基づいて四種類のファイル名を取得します。
IRdatafile <- dhsFiles[[as.character(year)]]$IR

# *******************************************************************************************************************************

# IR file variables

# open dataset
IRdata <-  read_dta(IRdatafile)

# do separate R scripts for each subtopic
source(here(paste0(chap,"/RH_ANC.R")))
# Purpose: 	Code ANC indicators

# source(here(paste0(chap,"/RH_PNC.R")))
# Purpose: 	Code PNC indicators for mother and newborn

source(here(paste0(chap,"/RH_Probs.R")))
# Purpose: 	Code indicators for problems accessing health care 


# *******************************************************************************************************************************
stop('ここでまでくればOK🙆')
# *******************************************************************************************************************************

# ****************************

# BR file variables
 
# open dataset
BRdata <-  read_dta(BRdatafile)

source(here(paste0(chap,"/RH_DEL.R")))
# Purpose: Code delivery indicators

# ****************************

source(here(paste0(chap,"/RH_tables.R")))
# Purpose: 	Produce tables for indicators computed from above do files (both from IR and BR data)

# ******************************************************************************************************************************
