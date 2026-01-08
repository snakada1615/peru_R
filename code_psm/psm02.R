# PSM + Staggered DID による CRECER 効果評価

## 1. PSM結果と全期間データの統合

integrate_psm_with_full_data <- function(psm_results, staggered_data) {
  
  cat("=== PSM結果と全期間データの統合 ===\n")
  
  # PSMマッチング結果からマッチングペアを取得
  matched_data <- psm_results$nn_data  # または optimal_data
  
  # マッチングされた家庭のIDを取得
  matched_household_ids <- matched_data %>%
    mutate(household_key = paste(state, cluster_id, hhid, year, sep = "_")) %>%
    select(household_key, subclass, weights, distance) %>%
    rename(psm_weights = weights, psm_subclass = subclass, psm_distance = distance)
  
  # 全期間データにマッチング情報を結合
  integrated_data <- staggered_data %>%
    mutate(household_key = paste(state, cluster_id, hhid, year, sep = "_")) %>%
    inner_join(matched_household_ids, by = "household_key") %>%
    
    # Staggered DID用の変数を再定義
    mutate(
      # 処理開始年の設定（never treatedは0）
      gvar = case_when(
        state %in% c("apurimac", "ayacucho", "huancavelica") ~ 2009,
        state %in% c("amazonas", "cajamarca", "huanuco") ~ 2011,
        TRUE ~ 0  # never treated
      ),

      # int型に変換（重要）
      gvar_num = as.integer(gvar),
      
      # 相対時間
      rel_time = ifelse(gvar > 0, year - gvar, NA),
      
      # Post treatment indicator
      post = ifelse(gvar > 0 & year >= gvar, 1, 0),
      
      # 処理状況
      treat_status = case_when(
        gvar == 0 ~ "Never treated",
        gvar == 2009 ~ "Early treated (2009)",
        gvar == 2011 ~ "Late treated (2011)"
      ),
      
      # 統合ウェイト（PSM × sampling weight）
      combined_weight = psm_weights * wt,
      
      # クラスターID（文字列に変換）
      cluster_str = as.character(cluster_id),
      state_str = as.character(state)
    ) %>%
    
    # 必要な変数の確認
    filter(
      !is.na(stunted),
      !is.na(haz),
      !is.na(gvar),
      year %in% c(2005, 2008, 2009, 2010, 2011, 2012)
    )
  
  cat("統合後のデータ構造:\n")
  cat("総観測数:", nrow(integrated_data), "\n")
  cat("家庭数:", n_distinct(integrated_data$household_key), "\n")
  cat("州数:", n_distinct(integrated_data$state), "\n")
  cat("年数:", n_distinct(integrated_data$year), "\n")
  
  # 処理群分布の確認
  treatment_dist <- integrated_data %>%
    group_by(year, treat_status) %>%
    summarise(n = n(), .groups = "drop") %>%
    pivot_wider(names_from = treat_status, values_from = n, values_fill = 0)
  
  cat("start gvar check:\n")
  cat("unique gvar:", unique(integrated_data$gvar), "\n")
  cat("end gvar check:\n")
  
    cat("\n処理群別観測数（年次別）:\n")
  print(treatment_dist)
  
  return(integrated_data)
}

## 2. 並行トレンド検証（PSM後）

test_parallel_trends_post_psm <- function(integrated_data) {
  
  cat("=== PSM後の並行トレンド検証 ===\n")
  
  # 介入前データでのトレンド比較
  pre_treatment_trends <- integrated_data %>%
    filter(year %in% c(2005, 2008, 2009)) %>%  # 2009年は早期処理群の処理開始年
    mutate(
      time_to_treat = year - 2009,  # 2009年を基準とした相対時間
      early_treat = ifelse(gvar == 2009, 1, 0),
      never_treat = ifelse(gvar == 0, 1, 0)
    )
  
  # Early treated vs Never treated のトレンド
  trend_model_early <- lm_robust(
    haz ~ factor(year) * early_treat + 
      educated + hr_wealth_class + age + sex,
    data = pre_treatment_trends %>% filter(gvar %in% c(0, 2009)),
    weights = combined_weight,
    clusters = cluster_str
  )
  
  cat("Early treated vs Never treated (2005-2009):\n")
  print(summary(trend_model_early))
  
  # 介入前トレンドの可視化
  trend_plot_data <- integrated_data %>%
    filter(year <= 2010) %>%
    group_by(year, treat_status) %>%
    summarise(
      mean_haz = weighted.mean(haz, combined_weight, na.rm = TRUE),
      mean_stunted = weighted.mean(stunted, combined_weight, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )
  
  # HAZ trends
  haz_trend_plot <- ggplot(trend_plot_data, 
                           aes(x = year, y = mean_haz, color = treat_status)) +
    geom_line(size = 1.2) +
    geom_point(size = 2) +
    geom_vline(xintercept = 2009, linetype = "dashed", alpha = 0.7) +
    geom_vline(xintercept = 2011, linetype = "dashed", alpha = 0.7) +
    labs(title = "Parallel Trends Test: HAZ Score (Post-PSM)",
         subtitle = "Vertical lines indicate treatment start",
         x = "Year", y = "Mean HAZ Score", color = "Treatment Status") +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  # Stunting trends  
  stunted_trend_plot <- ggplot(trend_plot_data, 
                               aes(x = year, y = mean_stunted, color = treat_status)) +
    geom_line(size = 1.2) +
    geom_point(size = 2) +
    geom_vline(xintercept = 2009, linetype = "dashed", alpha = 0.7) +
    geom_vline(xintercept = 2011, linetype = "dashed", alpha = 0.7) +
    labs(title = "Parallel Trends Test: Stunting Rate (Post-PSM)",
         subtitle = "Vertical lines indicate treatment start",
         x = "Year", y = "Stunting Rate", color = "Treatment Status") +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  print(haz_trend_plot)
  print(stunted_trend_plot)
  
  return(list(
    trend_model = trend_model_early,
    plot_data = trend_plot_data,
    haz_plot = haz_trend_plot,
    stunted_plot = stunted_trend_plot
  ))
}

## 3. Callaway & Sant'Anna (2021) によるStaggered DID

run_callaway_santanna_did <- function(integrated_data) {
  
  cat("=== Callaway & Sant'Anna Staggered DID ===\n")
  
  # データ形式の確認と調整
  cs_data <- integrated_data %>%
    mutate(
      id = as.numeric(as.factor(household_key)),  # 数値ID
      year_num = as.numeric(year),
      gvar_num = as.numeric(gvar)
    ) %>%
    filter(!is.na(id), !is.na(year_num), !is.na(gvar_num))
  
  # HAZ score用のCS DID
  cs_result_haz <- att_gt(
    yname = "haz",
    tname = "year_num", 
    idname = "id",
    gname = "gvar_num",
    data = cs_data,
    weightsname = "combined_weight",
    clustervars = "cluster_str",
    control_group = "nevertreated",
    anticipation = 0,
    alp = 0.05,
    bstrap = TRUE,
    biters = 500,
    print_details = FALSE,
    panel = FALSE  # ★ここを追加
  )
  
  cat("HAZ Score - Group-Time Average Treatment Effects:\n")
  print(summary(cs_result_haz))
  
  # Stunting用のCS DID
  cs_result_stunted <- att_gt(
    yname = "stunted",
    tname = "year_num",
    idname = "id", 
    gname = "gvar_num",
    data = cs_data,
    weightsname = "combined_weight",
    clustervars = "cluster_str",
    control_group = "nevertreated",
    anticipation = 0,
    alp = 0.05,
    bstrap = TRUE,
    biters = 500,
    print_details = FALSE
  )
  
  cat("\nStunting - Group-Time Average Treatment Effects:\n")
  print(summary(cs_result_stunted))
  
  # 集約された効果の計算
  # Overall ATT
  overall_att_haz <- aggte(cs_result_haz, type = "simple")
  overall_att_stunted <- aggte(cs_result_stunted, type = "simple") 
  
  cat("\n=== Overall Average Treatment Effect ===\n")
  cat("HAZ Score:\n")
  print(summary(overall_att_haz))
  cat("\nStunting Rate:\n") 
  print(summary(overall_att_stunted))
  
  # Group-specific ATT
  group_att_haz <- aggte(cs_result_haz, type = "group")
  group_att_stunted <- aggte(cs_result_stunted, type = "group")
  
  cat("\n=== Group-specific Average Treatment Effect ===\n")
  cat("HAZ Score:\n")
  print(summary(group_att_haz))
  cat("\nStunting Rate:\n")
  print(summary(group_att_stunted))
  
  # Event study (dynamic effects)
  event_study_haz <- aggte(cs_result_haz, type = "dynamic")
  event_study_stunted <- aggte(cs_result_stunted, type = "dynamic")
  
  cat("\n=== Event Study (Dynamic Effects) ===\n")
  cat("HAZ Score:\n")
  print(summary(event_study_haz))
  cat("\nStunting Rate:\n")
  print(summary(event_study_stunted))
  
  return(list(
    cs_haz = cs_result_haz,
    cs_stunted = cs_result_stunted,
    overall_haz = overall_att_haz,
    overall_stunted = overall_att_stunted,
    group_haz = group_att_haz,
    group_stunted = group_att_stunted,
    event_haz = event_study_haz,
    event_stunted = event_study_stunted
  ))
}

## 4. Sun & Abraham (2021) による代替推定

run_sun_abraham_did <- function(integrated_data) {
  
  cat("=== Sun & Abraham Staggered DID ===\n")
  
  # 相対時間ダミーの作成
  sa_data <- integrated_data %>%
    mutate(
      # 相対時間の設定（-2から+3まで）
      rel_time_clean = case_when(
        gvar == 0 ~ -100,  # never treated
        rel_time < -2 ~ -2,  # -2以前をまとめる
        rel_time > 3 ~ 3,    # +3以降をまとめる
        TRUE ~ rel_time
      )
    ) %>%
    filter(rel_time_clean != -100 | gvar == 0)  # never treatedを保持
  
  # Sun-Abraham推定（fixest使用）
  sa_model_haz <- feols(
    haz ~ sunab(gvar, year) + educated + hr_wealth_class + 
      age + sex | state_str + year,
    data = sa_data,
    weights = ~combined_weight,
    cluster = ~cluster_str
  )
  
  sa_model_stunted <- feols(
    stunted ~ sunab(gvar, year) + educated + hr_wealth_class + 
      age + sex | state_str + year, 
    data = sa_data,
    weights = ~combined_weight,
    cluster = ~cluster_str
  )
  
  cat("Sun-Abraham HAZ Model:\n")
  print(summary(sa_model_haz))
  
  cat("\nSun-Abraham Stunted Model:\n")
  print(summary(sa_model_stunted))
  
  # Event study plot
  haz_event_plot <- iplot(sa_model_haz, 
                          main = "Event Study: HAZ Score (Sun-Abraham)",
                          xlab = "Years relative to treatment",
                          ref.line = -1)
  
  stunted_event_plot <- iplot(sa_model_stunted,
                              main = "Event Study: Stunting Rate (Sun-Abraham)", 
                              xlab = "Years relative to treatment",
                              ref.line = -1)
  
  return(list(
    model_haz = sa_model_haz,
    model_stunted = sa_model_stunted,
    haz_plot = haz_event_plot,
    stunted_plot = stunted_event_plot
  ))
}

## 5. 結果の可視化と比較

visualize_staggered_did_results <- function(cs_results, sa_results) {
  
  # Callaway-Sant'Anna Event Study Plot
  cs_event_haz_plot <- ggdid(cs_results$event_haz, 
                             title = "Event Study: HAZ (Callaway-Sant'Anna)")
  
  cs_event_stunted_plot <- ggdid(cs_results$event_stunted,
                                 title = "Event Study: Stunting (Callaway-Sant'Anna)")
  
  # 結果の統合プロット
  combined_plot <- (cs_event_haz_plot / cs_event_stunted_plot)
  
  print(combined_plot)
  
  # 効果サイズの比較表
  comparison_table <- data.frame(
    Method = c("Callaway-Sant'Anna", "Sun-Abraham"),
    HAZ_Effect = c(
      round(cs_results$overall_haz$overall.att, 4),
      "See coefficients"  # SA provides multiple coefficients
    ),
    Stunting_Effect = c(
      round(cs_results$overall_stunted$overall.att, 4),
      "See coefficients"
    ),
    stringsAsFactors = FALSE
  )
  
  cat("\n=== 手法間比較 ===\n")
  print(comparison_table)
  
  return(list(
    cs_haz_plot = cs_event_haz_plot,
    cs_stunted_plot = cs_event_stunted_plot,
    combined_plot = combined_plot,
    comparison_table = comparison_table
  ))
}

## 6. メイン分析の実行関数

run_psm_staggered_did_analysis <- function(psm_results, staggered_data) {
  
  cat("==================================================\n")
  cat("PSM + Staggered DID 統合分析の開始\n") 
  cat("==================================================\n\n")
  
  # Step 1: データ統合
  integrated_data <- integrate_psm_with_full_data(psm_results, staggered_data)
  
  # Step 2: 並行トレンド検証
  trend_results <- test_parallel_trends_post_psm(integrated_data)
  
  # Step 3: Callaway-Sant'Anna DID
  cs_results <- run_callaway_santanna_did(integrated_data)
  
  # Step 4: Sun-Abraham DID  
  sa_results <- run_sun_abraham_did(integrated_data)
  
  # Step 5: 結果の可視化
  visualization_results <- visualize_staggered_did_results(cs_results, sa_results)
  
  # 最終結果のまとめ
  cat("\n==================================================\n")
  cat("分析完了 - 主要結果のサマリー\n")
  cat("==================================================\n")
  
  cat("1. PSMマッチング後サンプルサイズ:", nrow(integrated_data), "\n")
  cat("2. Callaway-Sant'Anna Overall ATT (HAZ):", 
      round(cs_results$overall_haz$overall.att, 4), 
      " (SE:", round(cs_results$overall_haz$overall.se, 4), ")\n")
  cat("3. Callaway-Sant'Anna Overall ATT (Stunting):", 
      round(cs_results$overall_stunted$overall.att, 4),
      " (SE:", round(cs_results$overall_stunted$overall.se, 4), ")\n")
  
  return(list(
    integrated_data = integrated_data,
    trend_results = trend_results,
    cs_results = cs_results,
    sa_results = sa_results,
    visualization = visualization_results
  ))
}

# 使用例:
# 分析の実行（psm_resultsは前のステップで得られた結果）
# final_results <- run_psm_staggered_did_analysis(psm_results, staggered_data)

## 7. ロバストネスチェック

robustness_checks <- function(integrated_data) {
  
  cat("=== ロバストネスチェック ===\n")
  
  # 1. 異なるコントロール群での推定
  # Early vs Late treated のみ
  early_late_data <- integrated_data %>% filter(gvar %in% c(2009, 2011))
  
  # 2. 異なる期間での推定
  # 介入直後期間のみ（2009-2012）
  post_period_data <- integrated_data %>% filter(year >= 2009)
  
  # 3. アウトカム変数の代替定義
  # Severe stunting (HAZ < -3)
  robust_data <- integrated_data %>%
    mutate(severe_stunted = ifelse(haz < -3, 1, 0))
  
  cat("ロバストネスチェック用データ準備完了\n")
  cat("- Early vs Late only:", nrow(early_late_data), "observations\n")
  cat("- Post-period only:", nrow(post_period_data), "observations\n") 
  
  return(list(
    early_late = early_late_data,
    post_period = post_period_data,
    robust_outcomes = robust_data
  ))
}

# 分析の実行（psm_resultsは前のステップで得られた結果）
final_results <- run_psm_staggered_did_analysis(psm_matching$psm_results, staggered_data)
