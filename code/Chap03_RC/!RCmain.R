# /*******************************************************************************************************************************
# Program: 			!RCmain.R
# Purpose: 			Main file for the Respondents' Characteristics Chapter. 
#               The main file will call other R files that will produce the RC indicators and produce tables.
# Data outputs:	coded variables and table output on screen and in excel tables.  
# Author: 			Mahmoud Elkasabi 
# Date last modified:	Sept 29, 2021 by Shireen Assaf
# *******************************************************************************************************************************/
rm(list = ls(all = TRUE))

# install the following library if needed.
library(haven)
library(naniar) #to replace values with NA
library(dplyr)
library(sjlabelled)
library(matrixStats) # for weightedMedian function
library(expss)
library(xlsx)
library(here)       # to get R project path

#path for R project
here()

# 分析対象となる年を指定
year <- 2012

# ソースコードのルートフォルダを指定
chap <- "Chap03_RC"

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

# Respondent characteristic indicators for women
IRdata <-  read_dta(IRdatafile)

# create analytic variables
source(here(paste0(chap,"/RC_CHAR_WM.R")))
# run the chapter tables
source(here(paste0(chap,"/RC_tables_WM.R")))

# *******************************************************************************************************************************
stop('ここでまでくればOK🙆')
# *******************************************************************************************************************************

#####################################################################################

# Respondent characteristic indicators for men
MRdata <-  read_dta(here(chap,MRdatafile))

# create analytic variables
source(here(paste0(chap,"/RC_CHAR_MN.R")))
# run the chapter tables
source(here(paste0(chap,"/RC_tables_MN.R")))

#####################################################################################
