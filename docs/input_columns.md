# Input columns

The analysis reads the 48 columns below from `data/reports.rds`, one row per report, every
value as text. `tools/build_from_public_csv.R` creates them from the public CSV files. Blank
cells and `.` are missing values. A flag column holds `1` when the answer applies and is
missing otherwise.

| Column | Meaning | Codes |
|---|---|---|
| 事例ID | Report ID | |
| 報告年 | Year of report | 2013 to 2024 |
| 曜日区分 | Day type | 1 weekday, 2 weekend or holiday |
| 発生時間帯 | Time of occurrence | 1 = 0:00-1:59, ..., 12 = 22:00-23:59, 13 unknown |
| 医療の実施の有無 | Medical act performed | 1 yes, 2 no |
| 治療の程度 | Treatment grade | 1 none, 2 minor, 3 intensive, 4 unknown |
| 事故の程度 | Harm grade | 1 death, 2 high likelihood of residual disability, 3 low likelihood of residual disability, 4 no residual disability, 5 no harm, 6 unknown |
| 概要 | Incident category | 1 drain/tube, 2 medical devices, 3 examination, 4 treatment/procedure, 5 medication, 6 transfusion, 7 nursing care, 8 other |
| 患者の年齢 | Patient age | 1 = 0-9 years, 2 = 10-19 years, ..., 10 = 90-99 years, 11 = 100 years or older |
| 患者の性別 | Patient sex | 1 male, 2 female |
| 患者区分 | Patient category | 1 outpatient, 2 inpatient |
| ＮＩＣＵ, ＩＣＵ, ＣＣＵ | Place of occurrence: NICU, ICU, CCU | flags |
| 小児科, 小児外科, 小児歯科 | Department: pediatrics, pediatric surgery, pediatric dentistry | flags |
| 意識障害 | Patient state before the event: impaired consciousness | flag |
| 下肢障害 | Lower limb impairment | flag |
| 構音障害 | Speech impairment | flag |
| 視覚障害 | Visual impairment | flag |
| 床上安静 | Bed rest | flag |
| 上肢障害 | Upper limb impairment | flag |
| 睡眠中 | Asleep | flag |
| 精神障害 | Mental disorder | flag |
| 聴覚障害 | Hearing impairment | flag |
| 認知症・健忘 | Dementia or amnesia | flag |
| 歩行障害 | Gait impairment | flag |
| 麻酔中・麻酔前後 | Under or around anaesthesia | flag |
| 薬剤の影響下 | Under the influence of drugs | flag |
| その他特記する心身状態あり | Other notable physical or mental state | flag |
| 当事者職種_1 to 当事者職種_10 | Occupation of each involved staff member | 1 physician, 2 nurse, 3 to 20 other occupations |
| 当事者職種経験（年数）_1 | Years of experience, first staff member | |
| 直前１週間の当直・夜勤回数_1 | On-call or night shifts in the previous week, first staff member | 0 to 7, 8 unknown |
| 確認を怠った | Contributing factor: failed to verify | flag |
| 観察を怠った | Contributing factor: failed to observe | flag |
| 連携ができていなかった | Contributing factor: poor coordination | flag |
| 技術・手技が未熟だった | Contributing factor: immature skill or technique | flag |
| 勤務状況が繁忙だった | Contributing factor: high workload | flag |
