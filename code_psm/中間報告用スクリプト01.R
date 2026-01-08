# 必要なパッケージをインストール・読み込み
# Staggered DID関連パッケージ
library(did)              # Callaway & Sant'Anna (2021)
library(fixest)           # Sun & Abraham (2021) 
library(bacondecomp)      # Bacon decomposition
library(TwoWayFEWeights)  # de Chaisemartin & D'Haultfoeuille
library(DIDmultiplegt)    # 多期間DID

# PSM関連パッケージ  
library(MatchIt)          # PSM実装
library(cobalt)           # バランステスト
library(WeightIt)         # 追加マッチング手法

# 複雑調査デザイン対応
library(survey)           # 複雑調査デザイン
library(srvyr)            # dplyr風survey操作
library(estimatr)         # 頑健推定
library(clubSandwich)     # クラスター頑健SE

# データ操作・可視化
library(dplyr)            # データ操作
library(ggplot2)          # 可視化
library(tidyr)            # データ整形
library(patchwork)        # プロット結合
library(broom)            # 回帰結果整理

library(here)             # 
library(stringr)          # 文字列操作
library(purrr)            # 関数型プログラミング
library(gt)              # 表形式の出力
library(tidyverse)        # データ操作・可視化のためのパッケージ群
library(broom)            # モデル結果の整理

# パッケージインストール（初回のみ）
# install.packages(c("MatchIt", "cobalt", "WeightIt", "marginaleffects",
#                    "survey", "srvyr", "clubSandwich", "estimatr"))


#path for R project
here()

setwd(here())

# source fileを指定
orgDataFile <- here("..", "..", "/stata/output/data/alldata/dataset.dta") %>%
  normalizePath() %>%
  trimws() # 正規化してトリムする

# 各種の関数セット読み込み
tool_path <- here("..", "/myTools.R") %>%
  normalizePath() %>%
  trimws() # 正規化してトリムする 

# ツール関数の読み込み
source(tool_path)

# CRECERプログラムの介入タイミング設定
crecer_timing <- data.frame(
  state = c("apurimac", "ayacucho", "huancavelica",      # 2009年開始群
            "amazonas", "cajamarca", "huanuco"),            # 2011年開始群  
  treatment_start = c(rep(2009, 3), rep(2011, 3)),
  early_treatment = c(rep(1, 3), rep(0, 3)),             # 早期処理群ダミー
  late_treatment = c(rep(0, 3), rep(1, 3))               # 後期処理群ダミー
) %>%
  # ⚠ state列を文字列に明示的に変換
  mutate(state = as.character(state))

## 2. データ準備とStaggered Treatment設定  

# DHSデータの読み込みとStaggered DID用前処理
prepare_staggered_data <- function(myFile) {
  
  # # 複数年のDHSデータを読み込み・結合
  # all_data <- map_dfr(myFile, function(path) {
  #   data <- readRDS(path)  # または適切な読み込み関数
  #   return(data)
  # })
  # 
  all_data <- read_dta(myFile) %>%
    mutate(state = as_factor(region)) 
  
  print(names(all_data))
  # データの前処理
  analysis_data <- all_data %>%
    mutate(
      # 時間変数
      time_period = case_when(
        year %in% c(2005, 2008) ~ "pre_treatment",
        year %in% c(2009, 2010) ~ "early_treatment", 
        year %in% c(2011, 2012) ~ "late_treatment",
        TRUE ~ NA_character_
      )
    ) %>%
    
    # 処理状況の設定
    left_join(crecer_timing, by = "state") %>%
    mutate(
      # 処理群の定義
      treated_ever = ifelse(!is.na(treatment_start), 1, 0),
      
      # 時点別処理状況
      treated = case_when(
        is.na(treatment_start) ~ 0,  # 非処理州
        year >= treatment_start ~ 1,  # 処理期間中
        TRUE ~ 0  # 処理前
      ),
      
      # Staggered DID用の処理開始年（0 = never treated）
      treatment_cohort = ifelse(is.na(treatment_start), 0, treatment_start),
      
      # 相対時間（処理開始からの経過年数）
      relative_time = ifelse(treated_ever == 1, 
                             year - treatment_start, 
                             NA),
      
      # 介入前後の期間ダミー
      post_treatment = ifelse(year >= 2009, 1, 0)
    ) %>%
    
    # 分析対象の絞り込み
    filter(
      !is.na(stunted),
      !is.na(haz),
      age <= 59,
      year %in% c(2005, 2008, 2009, 2010, 2011, 2012)
    )
  
  # データ構造の確認
  cat("=== Staggered DID データ構造 ===\n")
  cat("観測数:", nrow(analysis_data), "\n")
  cat("州数:", n_distinct(analysis_data$state), "\n")
  cat("年数:", n_distinct(analysis_data$year), "\n")
  cat("クラスター数:", n_distinct(analysis_data$cluster_id), "\n\n")
  
  # 処理群の分布確認
  treatment_summary <- analysis_data %>%
    group_by(year, treatment_cohort) %>%
    summarise(n = n(), .groups = "drop") %>%
    pivot_wider(names_from = treatment_cohort, values_from = n, values_fill = 0)
  
  cat("処理群別観測数:\n")
  print(treatment_summary)
  
  # 介入タイミングの可視化
  timing_plot <- analysis_data %>%
    group_by(state, year) %>%
    summarise(treated = first(treated), .groups = "drop") %>%
    ggplot(aes(x = year, y = reorder(state, treated), fill = factor(treated))) +
    geom_tile(color = "gray") +
    scale_fill_manual(values = c("0" = "lightblue", "1" = "darkred")) +
    labs(title = "timing of CRECER introduction by department",
         x = "year", y = "region", fill = "status of treatment") +
    theme_minimal()
  
  print(timing_plot)
  
  return(analysis_data)
}

# データ準備の実行
staggered_data <- prepare_staggered_data(orgDataFile)

stub_label <- c(
  "mean_stunted", "sd_stunted", 
  "mean_haz", "sd_haz", 
  "mean_multi0", "sd_multi0", 
  "mean_multi1_all", "sd_multi1_all",
  "mean_multi2_all", "sd_multi2_all",
  "mean_multi3", "sd_multi3",
  "mean_food_adeq", "sd_food_adeq",
  "mean_caring_adeq", "sd_caring_adeq",
  "mean_healthenv_adeq", "sd_healthenv_adeq",
  "mean_numintv", "sd_numintv",
  "mean_urban", "sd_urban",
  "mean_wealth", "sd_wealth",
  "mean_educated", "sd_educated",
  "mean_LSU", "sd_LSU",
  "mean_farmland", "sd_farmland",
  "mean_age", "sd_age",
  "n"
)


# 1. 長い形式にして観測値付きで準備（`group_by`のため）
long_data <- staggered_data %>%
  mutate(
    group = case_when(
      is.na(treatment_start) & year < 2009 ~ "never_treated_before",
      is.na(treatment_start) & year >= 2009 ~ "never_treated_after",
      treatment_start == 2009 & year < 2009 ~ "early_treated_before",
      treatment_start == 2009 & year >= 2009 ~ "early_treated_after",
      treatment_start == 2011 & year < 2011 ~ "late_treated_before",
      treatment_start == 2011 & year >= 2011 ~ "late_treated_after"
    )
  ) %>%
  filter(!is.na(group))  # 不要な行を除く

# 2. 比較対象リスト（差分を取り、t検定をする相手）
comparison_pairs <- tibble(
  group1 = c("early_treated_before", "late_treated_before", "early_treated_after", "late_treated_after"),
  baseline = c("never_treated_before", "never_treated_before", "never_treated_after", "never_treated_after"),
  diff_label = c("diff_early_treated_before", "diff_late_treated_before", "diff_early_treated_after", "diff_late_treated_after")
)

# 3. 集計対象の変数リスト（stunted, haz, など）
target_vars <- c("stunted", "haz", "multi0", "multi1_all", "multi2_all", "multi3",
                 "food_adeq", "caring_adeq", "healthenv_adeq", "numintv", "urban",
                 "wealth", "educated", "LSU", "farmland", "age")

# 各変数の行タイトル（後で整形用）
row_titles <- c("stunted", "haz", "multi0", "multi11", "multi2", "multi3",
                 "food_adeq", "caring_adeq", "healthenv_adeq", "multi_count", "urban",
                 "wealth", "educated", "livestock", "farmland", "age")


# 4. summaryを計算（meanのみ = sd_行を除く）
summary_means <- long_data %>%
  group_by(group) %>%
  summarise(across(all_of(target_vars), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(-group, names_to = "variable", values_to = "mean") %>%
  pivot_wider(names_from = group, values_from = mean)

# 5. 差分の計算
for (i in seq_len(nrow(comparison_pairs))) {
  g1 <- comparison_pairs$group1[i]
  base <- comparison_pairs$baseline[i]
  label <- comparison_pairs$diff_label[i]
  
  summary_means[[label]] <- summary_means[[g1]] - summary_means[[base]]
}

# 6. t検定で差の有意性を検定してラベルを追加
get_significance_stars <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.01) return("**")
  if (p < 0.05) return("*")
  return("")
}

# 各変数ごとに差分ごとの t 検定
pvals <- map_dfr(seq_len(nrow(comparison_pairs)), function(i) {
  g1 <- comparison_pairs$group1[i]
  base <- comparison_pairs$baseline[i]
  label <- comparison_pairs$diff_label[i]
  
  map_dfr(target_vars, function(var) {
    group_df <- long_data %>%
      filter(group %in% c(base, g1)) %>%
      select(group, value = !!sym(var))
    
    test <- t.test(value ~ group, data = group_df)
    tibble(
      variable = var,
      diff = label,
      p = test$p.value
    )
  })
})

# 7. p値に応じて星マークを作成
pval_stars <- pvals %>%
  mutate(stars = map_chr(p, get_significance_stars)) %>%
  select(variable, diff, stars)

# 8. マージして、diff列に星を併記
for (label in comparison_pairs$diff_label) {
  star_df <- pval_stars %>% filter(diff == label)
  summary_means[[label]] <- sprintf("%.3f%s", summary_means[[label]], star_df$stars)
}

# 9. 整形（出力列選択／順序調整）
final_table <- summary_means %>%
  select(
    variable,
    never_treated_before,
    diff_early_treated_before,
    diff_late_treated_before,
    never_treated_after,
    diff_early_treated_after,
    diff_late_treated_after
  ) %>%
  rename(mycategory = variable)

# 10. 表示
table1 <- gt(final_table, rowname_col = "row_titles") %>%
  fmt_number(columns = "never_treated_before", decimals = 3, sep_mark = "") %>%
  fmt_number(columns = "never_treated_after", decimals = 3, sep_mark = "") %>%
  
  # set colummn label
  cols_label(
    never_treated_before = "Control",
    diff_early_treated_before = "diff_early",
    diff_late_treated_before = "diff_late",
    never_treated_after = "Control",
    diff_early_treated_after = "diff_early",
    diff_late_treated_after = "diff_late",
    mycategory = "",
  )  %>%
  
  # スパナーの設定（列グループのラベル）
  tab_spanner(
    label = "Before(2005-2008)",
    columns = c(never_treated_before, diff_early_treated_before, diff_late_treated_before)
  ) %>%
  tab_spanner(
    label = "After(2009-2012)",
    columns = c(never_treated_after, diff_early_treated_after, diff_late_treated_after)
  ) %>%
  
  # 任意：ヘッダータイトル
  tab_header(
    title = "Table1.1:Descriptive Statistics by Treatment Group",
    subtitle = "Difference vs Control (* p < 0.05, ** p < 0.01)"
  )

table1
