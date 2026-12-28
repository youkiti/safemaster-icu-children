# Build data/reports.rds, the input of the analysis, from the yearly CSV files of accident
# reports that JCQHC publishes at https://www.med-safe.jp/contents/report/report.html
# (MedicalReportPubA_2013.csv to MedicalReportPubA_2024.csv).
#
# The public files hold Japanese labels, and several labels in one cell for the questions
# that allow more than one answer. The analysis uses numeric codes and one column per
# answer (1 or missing), so this script converts the columns that the analysis reads.
# It stops at an unknown label in a question with one answer, and when an answer that the
# analysis needs from a question with several answers never occurs.
#
# Usage (from the repository root):
#   Rscript tools/build_from_public_csv.R <folder with the 12 CSV files>

if (!file.exists(".safemaster-root")) stop("Run this script from the repository root.")
folder <- commandArgs(trailingOnly = TRUE)
if (length(folder) != 1) stop("Give the folder that holds the CSV files.")
files <- file.path(folder, sprintf("MedicalReportPubA_%d.csv", 2013:2024))
if (!all(file.exists(files))) stop("Not found: ", paste(files[!file.exists(files)], collapse = ", "))
if (file.exists("data/reports.rds")) stop("Already exists, remove it first: data/reports.rds")

raw <- do.call(rbind, lapply(files, function(f)
  read.csv(f, fileEncoding = "CP932", colClasses = "character", check.names = FALSE)))

blank_to_na <- function(x) replace(x, x == "", NA)
# Labels to codes; the code is the position in `labels` unless `codes` is given.
recode <- function(column, labels, codes = seq_along(labels)) {
  x <- blank_to_na(raw[[column]])
  unknown <- setdiff(x, c(labels, NA))
  if (length(unknown)) stop("Unknown label in ", column, ": ", paste(unknown, collapse = ", "))
  as.character(codes[match(x, labels)])
}
# Leading number of "2013年", "5年" or "３回" (full-width digits).
leading_number <- function(column, other = character()) {
  x <- chartr("０１２３４５６７８９", "0123456789", blank_to_na(raw[[column]]))
  n <- sub("^([0-9]+)(年|回)$", "\\1", x)
  bad <- !is.na(x) & !x %in% other & !grepl("^[0-9]+$", n)
  if (any(bad)) stop("Unexpected value in ", column, ": ", paste(unique(x[bad]), collapse = ", "))
  n
}
# One column per answer: 1 when the cell lists it, missing otherwise.
answers <- function(column) strsplit(raw[[column]], "[ \u3000\r\n]+")
one_hot <- function(lists, labels) {
  absent <- setdiff(labels, unlist(lists))
  if (length(absent)) stop("Answer never used: ", paste(absent, collapse = ", "))
  sapply(labels, function(l) ifelse(vapply(lists, function(a) l %in% a, NA), "1", NA_character_),
         simplify = FALSE)
}

OCCUPATIONS <- c("医師", "看護師", "准看護師", "看護助手", "言語聴覚士（ST）", "作業療法士（OT）",
  "理学療法士（PT）", "臨床検査技師", "臨床工学技士", "衛生検査技師", "診療放射線技師", "薬剤師",
  "助産師", "歯科医師", "歯科衛生士", "歯科技工士", "管理栄養士", "栄養士", "調理師・調理従事者", "その他")
# In one report the wave dash of the time label is garbled to "?".
raw[["発生時間帯"]] <- sub("?", "～", raw[["発生時間帯"]], fixed = TRUE)

d <- c(
  list(
    "事例ID" = raw[["事例ID"]],
    "報告年" = leading_number("報告年"),
    "曜日区分" = recode("曜日区分", c("平日", "休日・祝日")),
    "発生時間帯" = recode("発生時間帯",
      c(sprintf("%d:00～%d:59", seq(0, 22, 2), seq(1, 23, 2)), "不明")),
    "医療の実施の有無" = recode("医療の実施の有無", c("実施あり", "実施なし")),
    "治療の程度" = recode("治療の程度", c("治療なし", "軽微な治療", "濃厚な治療", "不明")),
    "事故の程度" = recode("事故の程度", c("死亡", "障害残存の可能性がある（高い）",
      "障害残存の可能性がある（低い）", "障害残存の可能性なし", "障害なし", "不明")),
    "概要" = recode("概要", c("ドレーン・チューブ", "医療機器等", "検査", "治療・処置", "薬剤",
                              "輸血", "療養上の世話", "その他")),
    "患者の年齢" = recode("患者の年齢", c("10歳未満", sprintf("%d歳代", seq(0, 100, 10))), c(1, 1:11)),
    "患者の性別" = recode("患者の性別", c("男性", "女性")),
    "患者区分" = recode("患者区分", c("外来", "入院")),
    "当事者職種経験（年数）_1" = leading_number("当事者職種経験（年数）_1"),
    "直前１週間の当直・夜勤回数_1" = sub("不明", "8", leading_number("直前１週間の当直・夜勤回数_1", "不明"))
  ),
  sapply(paste0("当事者職種_", 1:10), recode, labels = OCCUPATIONS, simplify = FALSE),
  one_hot(answers("発生場所"), c("ＮＩＣＵ", "ＩＣＵ", "ＣＣＵ")),
  one_hot(answers("関連診療科"), c("小児科", "小児外科", "小児歯科")),
  one_hot(answers("直前の患者の状態"), c("意識障害", "下肢障害", "構音障害", "視覚障害", "床上安静",
    "上肢障害", "睡眠中", "精神障害", "聴覚障害", "認知症・健忘", "歩行障害", "麻酔中・麻酔前後",
    "薬剤の影響下", "その他特記する心身状態あり")),
  one_hot(answers("発生要因_当事者の行動に関わる要因"),
          c("確認を怠った", "観察を怠った", "連携ができていなかった")),
  one_hot(answers("発生要因_ヒューマンファクター"), c("技術・手技が未熟だった", "勤務状況が繁忙だった"))
)
d <- as.data.frame(d, check.names = FALSE)
saveRDS(d, "data/reports.rds")
message("Wrote ", nrow(d), " reports x ", ncol(d), " columns to data/reports.rds")
