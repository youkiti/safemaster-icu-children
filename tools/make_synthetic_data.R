# Write random artificial data for checking that the analysis runs without the real data.
#
# Every value is drawn at random, independently of the real data, so all estimates from this
# file are meaningless. Only the columns that the analysis reads are written.
#
# Usage (from the repository root): Rscript tools/make_synthetic_data.R
# Writes data/synthetic.csv and data/synthetic_adjudication.csv.

if (!file.exists(".safemaster-root")) stop("Run this script from the repository root.")
set.seed(1)
n <- 3000
pick <- function(values, prob = NULL) sample(values, n, replace = TRUE, prob = prob)
one_hot <- function(p) ifelse(runif(n) < p, "1", ".")

d <- data.frame(row.names = seq_len(n))
d[["事例ID"]] <- sprintf("SYNTH%05d", seq_len(n))
d[["報告年"]] <- pick(2013:2024)
d[["曜日区分"]] <- pick(1:2, c(.7, .3))
d[["発生時間帯"]] <- pick(1:13)
d[["医療の実施の有無"]] <- pick(1:2, c(.8, .2))
d[["事故の程度"]] <- pick(1:6, c(.15, .2, .2, .2, .2, .05))
d[["治療の程度"]] <- pick(1:4, c(.2, .3, .45, .05))
d[["治療の程度"]][d[["医療の実施の有無"]] == 2] <- "."   # blank when no medical act was performed
place <- pick(c("ＮＩＣＵ", "ＩＣＵ", "ＣＣＵ", "none"), c(.2, .5, .15, .15))
for (p in c("ＮＩＣＵ", "ＩＣＵ", "ＣＣＵ")) d[[p]] <- ifelse(place == p, "1", ".")
d[["概要"]] <- pick(1:8)
d[["患者の年齢"]] <- pick(c(1:11, "."), c(.25, .05, rep(.07, 9), .07))
d[["患者の性別"]] <- pick(1:2)
d[["患者区分"]] <- pick(1:2, c(.05, .95))
for (col in c("小児科", "小児外科", "小児歯科")) d[[col]] <- one_hot(.2)
for (col in c("意識障害", "下肢障害", "構音障害", "視覚障害", "床上安静", "上肢障害",
              "睡眠中", "精神障害", "聴覚障害", "認知症・健忘", "歩行障害",
              "麻酔中・麻酔前後", "薬剤の影響下", "その他特記する心身状態あり")) d[[col]] <- one_hot(.05)
d[["当事者職種_1"]] <- pick(c(1:3, 9), c(.35, .5, .05, .1))
for (k in 2:10) d[[paste0("当事者職種_", k)]] <- ifelse(runif(n) < 1 / k^2, pick(1:3), ".")
d[["当事者職種経験（年数）_1"]] <- pick(0:35)
d[["直前１週間の当直・夜勤回数_1"]] <- pick(0:8)
for (col in c("確認を怠った", "観察を怠った", "連携ができていなかった", "技術・手技が未熟だった",
              "勤務状況が繁忙だった")) d[[col]] <- one_hot(.2)
write.csv(d, "data/synthetic.csv", row.names = FALSE, fileEncoding = "UTF-8")

# Random judgments for the reports that the analysis expects to be adjudicated.
adj <- place != "none" & d[["事故の程度"]] %in% 2:3 & d[["治療の程度"]] == "." &
  d[["医療の実施の有無"]] == 2
write.csv(data.frame(case_id = d[["事例ID"]][adj],
                     judgment = sample(c("intensive", "not_intensive", "undeterminable"),
                                       sum(adj), replace = TRUE)),
          "data/synthetic_adjudication.csv", row.names = FALSE)
message("Wrote ", n, " artificial reports, ", sum(adj), " of them with an adjudication.")
