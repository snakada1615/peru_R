
# データのルートフォルダを指定
gdrive_dir <- "/Users/snakada/Library/CloudStorage/GoogleDrive-snakada@g.ecc.u-tokyo.ac.jp/マイドライブ/Peru_work"

dir_2005 <- file.path(gdrive_dir, "peru_DHS/R/output/2005", "merge_all_2005.dta")
dir_all_merged <- file.path(gdrive_dir, "Peru_endes/spss/output","all_data_merged.rds") 

drop_cols_list <- c(
  "b3", "b4", "b5", "b9", "bidx", "caseid", "hc27", "hhid", "m1", "m13", "m14", "m15", 
  "m1d", "m2a", "m2b", "m2c", "m2d", "m2e", "m2f", "m2g", "m2h", "m2i", "m2j", "m2k", 
  "m2l", "m2m", "m3a", "m3b", "m3c", "m3d", "m3e", "m3f", "m3g", "m3h", "m3i", "m3j", 
  "m3k", "m3l", "m3m", "m3n", "m42c", "m42d", "m42e", "m43", "m45", "m60", "m61", 
  "v001", "v002", "v003", "v005", "v008", "v012", "v013", "v021", "v022", "v024", 
  "v025", "v026", "v106", "v190", "v208", "v467b", "v467c", "v467d", "v467f", 
  "wt", "state", "age", "treated_status", "treatment_start", "year_treated", 
  "dm_poorest", "dm_poorer", "dm_middle", "dm_richer", "dm_richest", 
  "nt_ch_stunt", "nt_ch_sev_stunt", "nt_ch_haz", "nt_ch_sev_wast", 
  "nt_ch_wast", "nt_ch_whz", "nt_ch_ovwt_ht", "nt_ch_ovwt_age", 
  "nt_ch_underwt", "nt_ch_sev_underwt", "nt_ch_any_anem", 
  "nt_ch_mod_anem", "nt_ch_sev_anem"
)

df_2005 <- read_dta(dir_2005)
df_all_merged <- readRDS(dir_all_merged)

# データの確認
names_2005 <- names(df_2005) %>% setdiff( ., drop_cols_list)
names_all_merged <- names(df_all_merged) %>% setdiff( ., drop_cols_list)
setdiff(names_2005, names_all_merged)
setdiff(names_all_merged, names_2005)
common_names <- intersect(names_2005, names_all_merged)
