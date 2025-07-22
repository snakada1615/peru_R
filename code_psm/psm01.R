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

# パッケージインストール（初回のみ）
# install.packages(c("MatchIt", "cobalt", "WeightIt", "marginaleffects",
#                    "survey", "srvyr", "clubSandwich", "estimatr"))


#path for R project
here()

# source fileを指定
myFile <- here("..", "..", "/stata/output/data/alldata/dataset.dta") %>%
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
prepare_staggered_data <- function(file_paths) {
  
  # # 複数年のDHSデータを読み込み・結合
  # all_data <- map_dfr(file_paths, function(path) {
  #   data <- readRDS(path)  # または適切な読み込み関数
  #   return(data)
  # })
  # 
  all_data <- read_dta(file_paths) %>%
    mutate(state = as_factor(region)) 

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
  timing_plot <- staggered_data %>%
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
staggered_data <- prepare_staggered_data(myFile)

## 3. Bacon Decompositionによる異質性の診断

# Bacon分解による処理効果の異質性診断（修正版）
diagnose_treatment_heterogeneity <- function(myData) {
  
  cat("=== Bacon Decomposition 分析 ===\n")
  
  # 1. 州レベルでの集計（weighted mean）
  panel <- myData %>%
    filter(!is.na(stunted), !is.na(treated), !is.na(wt)) %>%
    group_by(state, year) %>%
    summarise(
      # 加重平均でstuntedを集計
      stunted_rate = weighted.mean(stunted, wt, na.rm = TRUE),
      # 処理状況（州-年レベルでは一意）
      treated = first(treated),
      # 観測数
      n_obs = n(),
      .groups = "drop"
    ) %>%
    mutate(
      state = as.character(state),
      year = as.integer(year)
    )
  
  # 2. バランスパネルの確認と作成
  cat("州-年の組み合わせ数:", nrow(panel), "\n")
  cat("期待される組み合わせ数:", n_distinct(panel$state) * n_distinct(panel$year), "\n")
  
  # 完全なバランスパネルを作成
  all_state_year <- expand_grid(
    state = unique(panel$state),
    year = unique(panel$year)
  )
  
  panel_balanced <- all_state_year %>%
    left_join(panel, by = c("state", "year")) %>%
    # 欠損値を処理（前後の値で補間または除外）
    arrange(state, year) %>%
    group_by(state) %>%
    # treatmentステータスを補完
    fill(treated, .direction = "downup") %>%
    ungroup() %>%
    # stuntedが欠損している州-年の組み合わせを除外
    filter(!is.na(stunted_rate))
  
  # 最終的なバランスチェック
  balance_check <- panel_balanced %>%
    group_by(state) %>%
    summarise(n_years = n_distinct(year), .groups = "drop")
  
  cat("各州の年数:\n")
  print(table(balance_check$n_years))
  
  # 完全にバランスされた州のみを使用
  complete_states <- balance_check$state[balance_check$n_years == max(balance_check$n_years)]
  
  panel_final <- panel_balanced %>%
    filter(state %in% complete_states) %>%
    mutate(
      state = as.character(state),
      year = as.integer(year)
    )
  
  cat("最終的なパネル:\n")
  cat("州数:", n_distinct(panel_final$state), "\n")
  cat("年数:", n_distinct(panel_final$year), "\n")
  cat("観測数:", nrow(panel_final), "\n")
  
  # バランステーブルの表示
  cat("\nバランステーブル:\n")
  print(table(panel_final$state, panel_final$year))
  
  # 3. bacon実行
  tryCatch({
    bacon_result <- bacon(
      formula = stunted_rate ~ treated,
      data = panel_final,
      id_var = "state",
      time_var = "year"
    )
    
    cat("\nBacon Decomposition 成功！\n")
    print(summary(bacon_result))
    
    # 結果の可視化
    bacon_plot <- ggplot(bacon_result, aes(x = weight, y = estimate, shape = type)) +
      geom_point(size = 3) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      labs(title = "Bacon Decomposition: Treatment Effect Heterogeneity",
           subtitle = "各2x2 DIDの重みと推定値（州レベル集計）",
           x = "Weight", y = "Estimate", shape = "Comparison Type") +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    print(bacon_plot)
    
    # 重みの分析
    cat("\nBacon Decomposition 要約:\n")
    cat("平均処理効果:", round(sum(bacon_result$estimate * bacon_result$weight), 4), "\n")
    
    # Treated vs Never treatedの効果
    treated_vs_never <- bacon_result[bacon_result$type == "Treated vs Never Treated", ]
    if(nrow(treated_vs_never) > 0) {
      cat("Treated vs Never treated 効果:", 
          round(mean(treated_vs_never$estimate), 4), "\n")
    }
    
    # Earlier vs Later treatedの効果
    earlier_vs_later <- bacon_result[bacon_result$type == "Earlier vs Later Treated", ]
    if(nrow(earlier_vs_later) > 0) {
      cat("Earlier vs Later treated 効果:", 
          round(mean(earlier_vs_later$estimate, na.rm = TRUE), 4), "\n")
    }
    
    return(bacon_result)
    
  }, error = function(e) {
    cat("Bacon Decomposition エラー:", e$message, "\n")
    
    # デバッグ情報
    cat("\nデバッグ情報:\n")
    cat("データの構造:\n")
    str(panel_final)
    
    cat("\n処理群の分布:\n")
    print(table(panel_final$treated, panel_final$year))
    
    # 代替案：通常のtwo-way fixed effects
    cat("\n代替：通常の two-way fixed effects 推定:\n")
    twfe_model <- feols(stunted_rate ~ treated | state + year, 
                        data = panel_final, 
                        cluster = "state")
    print(summary(twfe_model))
    
    return(NULL)
  })
}

# 修正版の実行
bacon_results <- diagnose_treatment_heterogeneity(staggered_data)


## 4. PSMによる前処理マッチング

# 処理前特性によるPSMマッチング
perform_pretreatment_matching <- function(data) {
  
  # 処理前データの抽出（2005, 2008年）
  pre_treatment_data <- data %>%
    filter(year %in% c(2005, 2008)) %>%
    group_by(state) %>%
    summarise(
      # 州レベル変数の集約
      treated_ever = first(treated_ever),
      mean_mother_edu = mean(educated, na.rm = TRUE),
      mean_wealth = mean(hr_wealth_class, na.rm = TRUE),
      prop_urban = mean(urban, na.rm = TRUE),
      prop_improved_water = mean(hr_wtr_improve, na.rm = TRUE),
      prop_facility_delivery = mean(caring_fac_delivery, na.rm = TRUE),
      baseline_stunting = mean(stunted, na.rm = TRUE),
      baseline_haz = mean(haz, na.rm = TRUE),
      n_observations = n(),
      .groups = "drop"
    ) %>%
    filter(n_observations >= 50)  # 最小サンプルサイズ
  
  # 州レベルPSMの実行
  psm_formula <- treated_ever ~ mean_mother_edu + mean_wealth + prop_urban + 
    prop_improved_water + prop_facility_delivery + 
    baseline_stunting
  
  state_match <- matchit(
    formula = psm_formula,
    data = pre_treatment_data,
    method = "nearest",
    caliper = 0.2,
    ratio = 1
  )
  
  cat("=== 州レベルPSMマッチング結果 ===\n")
  print(summary(state_match))
  
  # バランステスト
  bal_test <- bal.tab(state_match, thresholds = c(m = 0.1))
  print(bal_test)
  
  # マッチされた州のリスト
  matched_states <- match.data(state_match)$state
  
  # 全データからマッチ된 주のみ抽出
  matched_full_data <- data %>%
    filter(state %in% matched_states)
  
  cat("\nマッチング後:\n")
  cat("분석対象州数:", length(matched_states), "\n")
  cat("総観測数:", nrow(matched_full_data), "\n")
  
  return(list(
    matched_data = matched_full_data,
    matched_states = matched_states,
    psm_result = state_match,
    balance = bal_test
  ))
}

# PSMマッチングの実行
psm_results <- perform_pretreatment_matching(staggered_data)
