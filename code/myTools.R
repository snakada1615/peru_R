
# myTools.R

# required libraries for this script
library(haven)


# ******************************************************************************
#' @title データフレームから変数ラベルを抽出する
#' @description Stataの`.dta`ファイルから読み込まれたデータフレームの各変数に付与されている
#'              ラベル属性を抽出し、変数名とラベルの対応表（データフレーム）として返します。
#'
#' @param df (data.frame) ラベル属性を抽出したいデータフレーム。通常、`haven`パッケージなどで
#'   `.dta`ファイルを読み込んだ際に、変数にラベルが付与されます。
#'
#' @return (data.frame) 以下の2つの列を持つデータフレームを返します。
#'   \itemize{
#'     \item \strong{variable}: (character) 元のデータフレームの変数名。
#'     \item \strong{label}: (character) 各変数に対応するラベル属性。ラベルが存在しない場合は `NA`。
#'   }
#'
#' @details
#'   この関数は、`attr(x, "label")` を使用して各列の"label"属性を調べます。
#'   これは、特に`haven`パッケージの`read_dta()`関数でStataのデータファイルを
#'   Rに読み込んだ際に、Stataの変数ラベルがRの変数属性として保持される性質を利用しています。
#'   戻り値のデータフレームは、変数名とそのラベルの一覧を提供し、データの理解や
#'   報告書の作成に役立ちます。
#'
#' @examples
#' # サンプルデータの作成 (Stataの.dtaファイルから読み込んだ状況をシミュレート)
#' sample_df <- data.frame(
#'   id = 1:3,
#'   age = c(25, 30, 35),
#'   gender = factor(c(1, 2, 1), levels = c(1, 2), labels = c("Male", "Female"))
#' )
#'
#' # 変数にラベル属性を付与 (通常はread_dtaなどが自動で行う)
#' attr(sample_df$id, "label") <- "参加者ID"
#' attr(sample_df$age, "label") <- "年齢"
#' # genderにはfactorのラベルがあるが、別途"label"属性は付与されていないと仮定
#'
#' # ラベルを抽出
#' variable_labels <- getLabelfromDTA(sample_df)
#' print(variable_labels)
#' # 期待される出力:
#' #   variable  label
#' # 1       id 参加者ID
#' # 2      age     年齢
#' # 3   gender     <NA>
#'
#' # データフレームでない入力を試す
#' # tryCatch({
#' #   getLabelfromDTA(c(1, 2, 3))
#' # }, error = function(e) {
#' #   message("エラー: ", e$message)
#' # })
#'
#' @seealso \code{\link[base]{attr}}, \code{\link[base]{attributes}}, \code{\link[haven]{read_dta}}
#' @export
#'
getLabelfromDTA <- function(df) {
  # 入力がデータフレームであるかどうかのバリデーション
  if (!is.data.frame(df)) {
    stop("Input must be a data frame.")
  }
  
  # 各列の"label"属性を抽出
  attr_list <- sapply(df, function(x) {
    lbl <- attr(x, "label")
    if (is.null(lbl)) NA else lbl # label属性がなければNA、あればその値
  })
  
  # 結果をデータフレームとして整形
  label_df <- data.frame(
    variable = names(attr_list), # 変数名
    label = attr_list,           # 抽出されたラベル
    stringsAsFactors = FALSE     # 文字列をファクターに変換しない
  )
  
  return(label_df)
}

# --- 関数定義ここまで ---

# ******************************************************************************
#' @title ディレクトリツリーの描画 (内部補助関数)
#' @description 指定されたディレクトリ以下のファイルやサブディレクトリの階層構造を、
#'              ツリー形式でコンソールに再帰的に描画します。
#'              この関数は通常、直接呼び出すのではなく、より上位の関数 (`print_directory_tree`など)
#'              によって内部的に使用されることを想定しています。
#'
#' @param path (character) ツリーを描画する現在のディレクトリのパス。
#' @param prefix (character) ツリーの各行の前に付加されるインデントとツリーの線を表す文字列。
#'   再帰呼び出し時に内部的に使用されます。デフォルトは `""` (空文字列)。
#' @param is_last (logical) 現在のディレクトリが親ディレクトリの最後のエントリであるかどうかを示す論理値。
#'   ツリーの描画線 (`├──` または `└──`) を決定するために内部的に使用されます。デフォルトは `TRUE`。
#' @param show_hidden (logical) 隠しファイルや隠しディレクトリ (`.`で始まるファイル/ディレクトリ) を表示するかどうか。
#'   デフォルトは `FALSE`。
#' @return (NULL) ディレクトリツリーをコンソールに出力し、明示的な値は返しません。
#'
#' @details
#'   この関数は再帰的に呼び出され、指定されたディレクトリの内容を走査し、
#'   適切なインデントとツリーの線を使用してファイルやサブディレクトリを表示します。
#'   隠しファイルやディレクトリの表示は `show_hidden` パラメータで制御されます。
#'   ファイルのパーミッションやアクセス権によっては、一部のディレクトリにアクセスできない場合、
#'   エラーが発生する可能性があります。
#'
#' @examples
#' # この関数は通常、直接呼び出すのではなく、上位の関数によって使用されます。
#' # 例: `print_directory_tree(getwd(), show_hidden = TRUE)`
#' # もし単独でテストしたい場合は、以下のように一時ディレクトリを作成して試すことができます:
#' # temp_dir <- tempdir()
#' # dir.create(file.path(temp_dir, "test_dir", ".hidden_folder"), recursive = TRUE)
#' # file.create(file.path(temp_dir, "test_dir", "file1.txt"))
#' # file.create(file.path(temp_dir, "test_dir", ".hidden_file"))
#' # message("--- Test Tree ---")
#' # draw_tree(file.path(temp_dir, "test_dir"))
#' # message("--- Test Tree with hidden files ---")
#' # draw_tree(file.path(temp_dir, "test_dir"), show_hidden = TRUE)
#' # unlink(temp_dir, recursive = TRUE) # テストディレクトリをクリーンアップ
#'
#' @seealso \code{\link[base]{dir.exists}}, \code{\link[base]{list.files}}, \code{\link[base]{file.path}}
#' @noRd # この関数は内部補助関数であるため、外部にドキュメントを生成しないことを示します。
#'
draw_tree <- function(path, prefix = "", is_last = TRUE, show_hidden = FALSE) {
  # パスが存在するかチェック
  if (!dir.exists(path)) {
    stop("指定されたディレクトリが存在しません: ", path)
  }
  
  # ディレクトリ内容を取得
  entries <- list.files(path, full.names = FALSE, all.files = show_hidden)
  
  # 隠しファイルを除外（show_hidden = FALSEの場合）
  if (!show_hidden) {
    entries <- entries[!grepl("^\\.", entries)]
  }
  
  # エントリをソート
  entries <- sort(entries)
  
  # 各エントリに対してツリー描画
  for (i in seq_along(entries)) {
    entry <- entries[i]
    is_last_entry <- (i == length(entries))
    
    # ツリーの線を決定
    if (is_last_entry) {
      tree_line <- "└── "
      next_prefix <- paste0(prefix, "    ") # '│' の代わりにスペース4つ
    } else {
      tree_line <- "├── "
      next_prefix <- paste0(prefix, "│   ")
    }
    
    # エントリを印字
    cat(prefix, tree_line, entry, "\n", sep = "")
    
    # ディレクトリの場合は再帰的に処理
    full_path <- file.path(path, entry)
    if (dir.exists(full_path)) {
      draw_tree(full_path, next_prefix, is_last_entry, show_hidden)
    }
  }
}

# --- 関数定義ここまで ---
