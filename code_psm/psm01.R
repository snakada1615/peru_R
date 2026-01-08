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

# パッケージインストール（初回のみ）
# install.packages(c("MatchIt", "cobalt", "WeightIt", "marginaleffects",
#                    "survey", "srvyr", "clubSandwich", "estimatr"))


#path for R project
here()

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

# 家庭レベルPSMによるCRECER効果評価

## 1. 家庭レベルPSM用データ準備

prepare_household_psm_data <- function(myData) {
  
  # 分析用データの準備
  household_data <- myData %>%
    mutate(
      # 処理群の定義（介入州に居住 = 1）
      treatment_group = ifelse(treated_ever == 1, 1, 0),
      
      # マッチング用共変量の準備
      mother_edu_years = as.numeric(educated),
      wealth_quintile = as.numeric(hr_wealth_class),
      urban_residence = as.numeric(urban),
      improved_water = as.numeric(hr_wtr_improve),
      improved_toilet = as.numeric(hr_sani_improve),
      facility_delivery = as.numeric(caring_fac_delivery),
      antenatal_visits = as.numeric(caring_anc4),
      child_age_months = as.numeric(age),
      child_sex = as.numeric(sex),
      household_size = as.numeric(hr_size),
      
      # 結果変数
      outcome_stunted = as.numeric(stunted),
      outcome_haz = as.numeric(haz)
    ) %>%
    
    # 欠損値の処理
    filter(
      !is.na(treatment_group),
      !is.na(outcome_stunted),
      !is.na(outcome_haz),
      age <= 59  # 5歳未満のみ
    ) %>%
    
    # サンプリングウェイトの準備
    mutate(
      sampling_weight = ifelse(is.na(wt), 1, wt),
      cluster_id = as.character(cluster_id)
    )
  
  return(household_data)
}

## 2. 時期別PSMマッチング戦略

# 戦略A: 介入前データのみでマッチング（推奨）
perform_pretreatment_psm <- function(data) {
  
  cat("=== 介入前データによる家庭レベルPSM ===\n")
  
  # 介入前データ（2005, 2008年）のみ使用
  pre_data <- data %>%
    filter(year %in% c(2005, 2008)) %>%
    drop_na(mother_edu_years, wealth_quintile, urban_residence, 
            improved_water, facility_delivery, child_age_months, child_sex)
  
  cat("介入前サンプルサイズ:\n")
  cat("- 処理群:", sum(pre_data$treatment_group == 1), "\n")
  cat("- 対照群:", sum(pre_data$treatment_group == 0), "\n")
  
  # PSマッチング用の式
  psm_formula <- treatment_group ~ mother_edu_years + wealth_quintile + 
    urban_residence + improved_water + facility_delivery + 
    child_age_months + child_sex + household_size
  
  # マッチング実行（複数手法）
  
  # 1. Nearest Neighbor Matching with Caliper
  match_nn <- matchit(
    formula = psm_formula,
    data = pre_data,
    method = "nearest",
    distance = "glm",  # logistic regression
    caliper = 0.2,     # プロペンシティスコアの標準偏差の0.2倍
    ratio = 1,         # 1:1マッチング
    replace = FALSE    # 非復元マッチング
  )
  
  # 2. Optimal Matching
  match_optimal <- matchit(
    formula = psm_formula,
    data = pre_data,
    method = "optimal",
    distance = "glm",
    ratio = 1
  )
  
  # 3. Kernel Matching（参考）
  # match_kernel <- matchit(
  #   formula = psm_formula,
  #   data = pre_data,
  #   method = "kernel",
  #   distance = "glm"
  # )
  
  # バランステストの実行
  cat("\n=== Nearest Neighbor Matching結果 ===\n")
  print(summary(match_nn))
  
  bal_nn <- bal.tab(match_nn, thresholds = c(m = 0.1, v = 2))
  print(bal_nn)
  
  cat("\n=== Optimal Matching結果 ===\n")
  print(summary(match_optimal))
  
  bal_optimal <- bal.tab(match_optimal, thresholds = c(m = 0.1, v = 2))
  print(bal_optimal)
  
  # マッチング後データの作成
  matched_data_nn <- match.data(match_nn)
  matched_data_optimal <- match.data(match_optimal)
  
  # マッチングペアIDを全データに結合するための準備
  matched_ids_nn <- matched_data_nn %>%
    mutate(household_id = rownames(matched_data_nn)) %>%
    select(household_id, subclass, weights) %>%
    mutate(matched_method = "nearest_neighbor")
  
  matched_ids_optimal <- matched_data_optimal %>%
    mutate(household_id = rownames(matched_data_optimal)) %>%
    select(household_id, subclass, weights) %>%
    mutate(matched_method = "optimal")
  
  return(list(
    nn_result = match_nn,
    optimal_result = match_optimal,
    nn_data = matched_data_nn,
    optimal_data = matched_data_optimal,
    nn_balance = bal_nn,
    optimal_balance = bal_optimal
  ))
}

# 戦略B: 各時期別マッチング
perform_period_specific_psm <- function(data) {
  
  cat("=== 時期別家庭レベルPSM ===\n")
  
  results_by_period <- list()
  
  for(period_year in unique(data$year)) {
    
    cat("\n年次:", period_year, "\n")
    
    period_data <- data %>%
      filter(year == period_year) %>%
      drop_na(mother_edu_years, wealth_quintile, urban_residence, 
              improved_water, facility_delivery, child_age_months, child_sex)
    
    if(nrow(period_data) < 100) {
      cat("サンプルサイズが不十分です\n")
      next
    }
    
    # PSM実行
    psm_formula <- treatment_group ~ mother_edu_years + wealth_quintile + 
      urban_residence + improved_water + facility_delivery + 
      child_age_months + child_sex
    
    match_result <- matchit(
      formula = psm_formula,
      data = period_data,
      method = "nearest",
      distance = "glm",
      caliper = 0.25,
      ratio = 1
    )
    
    # バランステスト
    balance_result <- bal.tab(match_result, thresholds = c(m = 0.1))
    
    results_by_period[[as.character(period_year)]] <- list(
      match = match_result,
      balance = balance_result,
      data = match.data(match_result)
    )
    
    cat("マッチング成功。処理群:", sum(period_data$treatment_group == 1),
        "→", sum(match.data(match_result)$treatment_group == 1), "\n")
  }
  
  return(results_by_period)
}

## 3. マッチング後の効果推定

# ATT推定（マッチング後）
estimate_att_post_matching <- function(matched_data, outcome_var = "outcome_stunted") {
  
  cat("=== マッチング後のATT推定 ===\n")
  
  # 1. 単純平均の差
  simple_diff <- matched_data %>%
    group_by(treatment_group) %>%
    summarise(
      mean_outcome = weighted.mean(!!sym(outcome_var), weights, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )
  
  att_simple <- simple_diff$mean_outcome[simple_diff$treatment_group == 1] - 
    simple_diff$mean_outcome[simple_diff$treatment_group == 0]
  
  cat("単純ATT:", round(att_simple, 4), "\n")
  
  # 2. 重み付き回帰（追加の共変量調整）
  weighted_model <- lm(
    formula = as.formula(paste(outcome_var, "~ treatment_group + mother_edu_years + 
                              child_age_months + child_sex")),
    data = matched_data,
    weights = weights
  )
  
  cat("\n重み付き回帰結果:\n")
  print(summary(weighted_model))
  
  # 3. クラスター頑健標準誤差（サンプリングデザイン考慮）
  if("cluster_id" %in% names(matched_data)) {
    cluster_model <- lm_robust(
      formula = as.formula(paste(outcome_var, "~ treatment_group + mother_edu_years + 
                                child_age_months + child_sex")),
      data = matched_data,
      weights = weights,
      clusters = cluster_id
    )
    
    cat("\nクラスター頑健標準誤差:\n")
    print(summary(cluster_model))
  }
  
  return(list(
    simple_att = att_simple,
    weighted_model = weighted_model,
    cluster_model = if(exists("cluster_model")) cluster_model else NULL
  ))
}

## 4. 実行例とロバストネスチェック

# メイン分析の実行
run_household_psm_analysis <- function(myData) {
  
  # データ準備
  household_data <- prepare_household_psm_data(myData)
  
  # 介入前マッチング（推奨手法）
  psm_results <- perform_pretreatment_psm(household_data)
  
  # 効果推定
  # Stunting率での効果
  att_stunted <- estimate_att_post_matching(
    psm_results$nn_data, 
    "outcome_stunted"
  )
  
  # HAZスコアでの効果
  att_haz <- estimate_att_post_matching(
    psm_results$nn_data, 
    "outcome_haz"
  )
  
  # ロバストネスチェック：Optimal Matching
  att_stunted_optimal <- estimate_att_post_matching(
    psm_results$optimal_data, 
    "outcome_stunted"
  )
  
  return(list(
    psm_results = psm_results,
    att_stunted = att_stunted,
    att_haz = att_haz,
    att_robust = att_stunted_optimal
  ))
}

## 5. マッチング品質の可視化

plot_matching_quality <- function(psm_result) {
  
  # プロペンシティスコア分布の比較
  ps_plot <- plot(psm_result$nn_result, type = "hist", interactive = FALSE)
  
  # Love plot（共変量バランス）
  love_plot <- love.plot(psm_result$nn_result, 
                         threshold = 0.1,
                         binary = "std",
                         title = "共変量バランス（マッチング前後）")
  
  # QQプロット
  qq_plot <- plot(psm_result$nn_result, type = "qq", interactive = FALSE,
                  which.xs = c("mother_edu_years", "wealth_quintile", 
                               "urban_residence", "child_age_months"))
  
  return(list(
    propensity_score = ps_plot,
    love_plot = love_plot,
    qq_plot = qq_plot
  ))
}

# 分析の実行
psm_matching <- run_household_psm_analysis(staggered_data)
# 

# # 結果の可視化
plots <- plot_matching_quality(psm_matching$psm_results)
print(plots$love_plot)

