# 年別PSM + Staggered DID による CRECER 効果評価

library(purrr)

## 1. 年別PSMマッチング実施

perform_yearly_psm <- function(staggered_data) {
  
  cat("=== 年別PSMマッチング実施 ===\n")
  
  # 分析用データの準備
  yearly_psm_data <- staggered_data %>%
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
      child_age_months = as.numeric(age),
      child_sex = as.numeric(sex),
      household_size = as.numeric(hr_size),
      
      # 結果変数
      outcome_stunted = as.numeric(stunted),
      outcome_haz = as.numeric(haz),
      
      # サンプリングウェイト
      sampling_weight = ifelse(is.na(wt), 1, wt),
      cluster_id_str = as.character(cluster_id),
      
      # 各年ごとのhousehold_key（year含む）
      household_key = paste(state, cluster_id, hhid, year, sep = "_")
    ) %>%
    
    # 欠損値の処理
    filter(
      !is.na(treatment_group),
      !is.na(outcome_stunted),
      !is.na(outcome_haz),
      age <= 59,  # 5歳未満のみ
      year %in% c(2005, 2008, 2009, 2010, 2011, 2012)
    ) %>%
    
    # マッチング用共変量の欠損値除去
    drop_na(mother_edu_years, wealth_quintile, urban_residence, 
            improved_water, facility_delivery, child_age_months, child_sex)
  
  # 年別マッチング結果を格納するリスト
  yearly_matches <- list()
  
  # PSMマッチング用の式
  psm_formula <- treatment_group ~ mother_edu_years + wealth_quintile + 
    urban_residence + improved_water + facility_delivery + 
    child_age_months + child_sex + household_size
  
  # 各年ごとにPSMを実行
  years <- sort(unique(yearly_psm_data$year))
  
  for(year_i in years) {
    
    cat("\n--- Year", year_i, "---\n")
    
    # 当該年のデータを抽出
    year_data <- yearly_psm_data %>%
      filter(year == year_i)
    
    # サンプルサイズチェック
    treat_n <- sum(year_data$treatment_group == 1)
    control_n <- sum(year_data$treatment_group == 0)
    
    cat("処理群:", treat_n, "対照群:", control_n, "\n")
    
    if(treat_n < 20 || control_n < 20) {
      cat("サンプルサイズが不十分。スキップします。\n")
      next
    }
    
    tryCatch({
      # PSMマッチング実行
      match_result <- matchit(
        formula = psm_formula,
        data = year_data,
        method = "nearest",
        distance = "glm",
        caliper = 0.25,
        ratio = 1,
        replace = FALSE
      )
      
      # バランステスト
      balance_result <- bal.tab(match_result, thresholds = c(m = 0.15))
      
      # マッチング後データ
      matched_year_data <- match.data(match_result) %>%
        mutate(
          year_matched = year_i,
          psm_weights_yearly = weights,
          psm_subclass_yearly = subclass,
          combined_weight_yearly = weights * sampling_weight
        )
      
      # 結果を保存
      yearly_matches[[paste0("year_", year_i)]] <- list(
        match_result = match_result,
        balance = balance_result,
        matched_data = matched_year_data,
        year = year_i
      )
      
      cat("マッチング成功:", nrow(matched_year_data), "observations\n")
      
      # バランス要約
      if(!is.null(balance_result$Balance)) {
        max_std_diff <- max(abs(balance_result$Balance$Diff.Adj), na.rm = TRUE)
        cat("最大標準化平均差:", round(max_std_diff, 3), "\n")
      }
      
    }, error = function(e) {
      cat("Year", year_i, "でエラー:", e$message, "\n")
    })
  }
  
  cat("\n=== 年別PSM完了 ===\n")
  cat("成功した年数:", length(yearly_matches), "\n")
  
  return(yearly_matches)
}

## 2. 年別マッチング結果の統合

integrate_yearly_matches <- function(yearly_matches) {
  
  cat("=== 年別マッチング結果の統合 ===\n")
  
  # 各年のマッチング済みデータを結合
  all_matched_data <- map_dfr(yearly_matches, function(x) x$matched_data)
  
  # Staggered DID用変数の追加
  integrated_yearly_data <- all_matched_data %>%
    mutate(
      # 処理開始年の設定
      gvar = case_when(
        state %in% c("apurimac", "ayacucho", "huancavelica") ~ 2009,
        state %in% c("amazonas", "cajamarca", "huanuco") ~ 2011,
        TRUE ~ 0  # never treated
      ),
      
      # 相対時間
      rel_time = ifelse(gvar > 0, year - gvar, NA),
      
      # 処理状況
      treat_status = case_when(
        gvar == 0 ~ "Never treated",
        gvar == 2009 ~ "Early treated (2009)",
        gvar == 2011 ~ "Late treated (2011)"
      ),
      
      # ID変数（Staggered DID用）
      id = as.numeric(as.factor(household_key)),
      year_num = as.numeric(year),
      gvar_num = as.numeric(gvar),
      
      # クラスター変数
      cluster_str = as.character(cluster_id),
      state_str = as.character(state)
    )
  
  cat("統合後データ構造:\n")
  cat("総観測数:", nrow(integrated_yearly_data), "\n")
  cat("年数:", n_distinct(integrated_yearly_data$year), "\n")
  cat("州数:", n_distinct(integrated_yearly_data$state), "\n")
  
  # 年別観測数
  cat("\n年別観測数:\n")
  year_dist <- table(integrated_yearly_data$year)
  print(year_dist)
  
  # 処理群分布
  treatment_dist <- integrated_yearly_data %>%
    group_by(year, treat_status) %>%
    summarise(n = n(), .groups = "drop") %>%
    pivot_wider(names_from = treat_status, values_from = n, values_fill = 0)
  
  cat("\n処理群別観測数（年次別）:\n")
  print(treatment_dist)
  
  return(integrated_yearly_data)
}

## 3. 年別PSM後のCallaway & Sant'Anna DID

run_yearly_psm_staggered_did <- function(integrated_yearly_data) {
  
  cat("=== 年別PSM後のStaggered DID ===\n")
  
  # データの最終確認
  cs_data <- integrated_yearly_data %>%
    filter(
      !is.na(id), 
      !is.na(year_num), 
      !is.na(gvar_num),
      !is.na(outcome_haz),
      !is.na(outcome_stunted),
      !is.na(combined_weight_yearly)
    ) %>%
    arrange(id, year_num)
  
  cat("CS DID用データ:\n")
  cat("観測数:", nrow(cs_data), "\n")
  cat("ID数:", n_distinct(cs_data$id), "\n")
  
  # gvar分布確認
  cat("\ngvar分布:\n")
  print(table(cs_data$gvar_num))
  
  # 年別gvar分布
  cat("\ngvar × year クロス表:\n")
  print(addmargins(table(cs_data$gvar_num, cs_data$year_num)))
  
  tryCatch({
    # HAZ score用のCS DID
    cs_result_haz <- att_gt(
      yname = "outcome_haz",
      tname = "year_num", 
      idname = "id",
      gname = "gvar_num",
      data = cs_data,
      weightsname = "combined_weight_yearly",
      clustervars = "cluster_str",
      control_group = "nevertreated",
      anticipation = 0,
      alp = 0.05,
      bstrap = TRUE,
      biters = 250,  # 計算時間短縮
      print_details = FALSE,
      panel = FALSE  # repeated cross-section
    )
    
    cat("HAZ Score - Group-Time ATT成功\n")
    print(summary(cs_result_haz))
    
    # Stunting用のCS DID
    cs_result_stunted <- att_gt(
      yname = "outcome_stunted",
      tname = "year_num",
      idname = "id", 
      gname = "gvar_num",
      data = cs_data,
      weightsname = "combined_weight_yearly",
      clustervars = "cluster_str",
      control_group = "nevertreated",
      anticipation = 0,
      alp = 0.05,
      bstrap = TRUE,
      biters = 250,
      print_details = FALSE,
      panel = FALSE
    )
    
    cat("\nStunting - Group-Time ATT成功\n")
    print(summary(cs_result_stunted))
    
    # 集約された効果の計算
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
    
    cat("\n=== Group-specific ATT ===\n")
    cat("HAZ Score:\n")
    print(summary(group_att_haz))
    cat("\nStunting Rate:\n")
    print(summary(group_att_stunted))
    
    # Event study
    event_study_haz <- aggte(cs_result_haz, type = "dynamic")
    event_study_stunted <- aggte(cs_result_stunted, type = "dynamic")
    
    cat("\n=== Event Study ===\n")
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
    
  }, error = function(e) {
    cat("Staggered DID実行エラー:", e$message, "\n")
    
    # デバッグ情報
    never_treated_count <- sum(cs_data$gvar_num == 0)
    treated_count <- sum(cs_data$gvar_num > 0)
    
    cat("Never treated observations:", never_treated_count, "\n")
    cat("Treated observations:", treated_count, "\n")
    
    if(never_treated_count == 0) {
      cat("エラー原因: Never treated グループが存在しません\n")
    }
    
    return(NULL)
  })
}

## 4. 年別PSMバランス確認

check_yearly_balance <- function(yearly_matches) {
  
  cat("=== 年別PSMバランス確認 ===\n")
  
  balance_summary <- map_dfr(yearly_matches, function(match_info) {
    
    year_i <- match_info$year
    balance <- match_info$balance
    
    if(!is.null(balance$Balance)) {
      balance_stats <- balance$Balance %>%
        summarise(
          year = year_i,
          n_vars = n(),
          max_std_diff = max(abs(Diff.Adj), na.rm = TRUE),
          mean_std_diff = mean(abs(Diff.Adj), na.rm = TRUE),
          vars_over_01 = sum(abs(Diff.Adj) > 0.1, na.rm = TRUE),
          .groups = "drop"
        )
    } else {
      balance_stats <- data.frame(
        year = year_i,
        n_vars = NA,
        max_std_diff = NA,
        mean_std_diff = NA,
        vars_over_01 = NA
      )
    }
    
    return(balance_stats)
  })
  
  print(balance_summary)
  
  # 全体バランス評価
  overall_balance <- balance_summary %>%
    summarise(
      years_successful = sum(!is.na(max_std_diff)),
      avg_max_std_diff = mean(max_std_diff, na.rm = TRUE),
      years_good_balance = sum(max_std_diff <= 0.1, na.rm = TRUE)
    )
  
  cat("\n全体バランス評価:\n")
  print(overall_balance)
  
  return(balance_summary)
}

## 5. メイン実行関数

run_yearly_psm_analysis <- function(staggered_data) {
  
  cat("==================================================\n")
  cat("年別PSM + Staggered DID 統合分析\n") 
  cat("==================================================\n\n")
  
  # Step 1: 年別PSMマッチング
  yearly_matches <- perform_yearly_psm(staggered_data)
  
  if(length(yearly_matches) == 0) {
    cat("エラー: 年別PSMが成功しませんでした\n")
    return(NULL)
  }
  
  # Step 2: バランス確認
  balance_summary <- check_yearly_balance(yearly_matches)
  
  # Step 3: 年別マッチング結果の統合
  integrated_data <- integrate_yearly_matches(yearly_matches)
  
  # Step 4: Staggered DID実行
  staggered_results <- run_yearly_psm_staggered_did(integrated_data)
  
  # 最終結果まとめ
  if(!is.null(staggered_results)) {
    cat("\n==================================================\n")
    cat("分析完了 - 主要結果\n")
    cat("==================================================\n")
    
    cat("1. 成功した年別PSM:", length(yearly_matches), "年\n")
    cat("2. 総サンプルサイズ:", nrow(integrated_data), "\n")
    cat("3. Overall ATT (HAZ):", 
        round(staggered_results$overall_haz$overall.att, 4), 
        " (SE:", round(staggered_results$overall_haz$overall.se, 4), ")\n")
    cat("4. Overall ATT (Stunting):", 
        round(staggered_results$overall_stunted$overall.att, 4),
        " (SE:", round(staggered_results$overall_stunted$overall.se, 4), ")\n")
  }
  
  return(list(
    yearly_matches = yearly_matches,
    balance_summary = balance_summary,
    integrated_data = integrated_data,
    staggered_results = staggered_results
  ))
}

# 実行例
yearly_results <- run_yearly_psm_analysis(staggered_data)