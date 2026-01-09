# 重複しているkeyのデータだけ抽出
dup_keys <- temp %>%
  count(v001, v002, v003) %>%
  filter(n > 1) %>%
  select(v001, v002, v003)

# 実際の詳細比較
dup_rows <- temp %>%
  semi_join(dup_keys, by = c("v001", "v002", "v003")) %>%
  arrange(v001, v002, v003)

# データフレーム df を data.csv に保存（行名はつけずに出力）
write.csv(dup_rows, file = "dup_rows.csv", row.names = FALSE)

print("hello world")
