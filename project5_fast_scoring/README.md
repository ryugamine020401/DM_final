# 快速 SCOTH 與 Delayed3 整合

整合兩項工作：同組成員的 Delayed3 尖峰修補與延遲候選釋放，以及
`project5_fast_scoring` 的 heap、鏈結串列、區間成本與 selection 加速。
`project0_reproduction` 保留原論文重現基準；本目錄同時包含原快速版流程與
Delayed3 整合流程。原快速版結果留在 `results/`，整合結果放在
`results/integration/`。

## 方法流程

```text
原始序列
  → 整條序列固定修補孤立尖峰（k=4，修補比例上限 2%）
  → 以原線性成本進行快速 SCOTH scoring
  → 前兩層抑制距離過近的候選，第 3 層起釋放
  → 以快速 selection helper 建立 10 層巢狀分割
```

尖峰修補結果先固定，再把修補後序列直接交給支援的線性成本。
這樣能實際使用快速引擎，避免自訂 cost closure 被辨識為不支援而回退原版。
Delayed3 的 mask、release、既有切點保留規則均沿用固定版本的語義。

## 執行

沿用根目錄 README 的 R 與套件安裝步驟，以及
`project0_reproduction/public-data/kpis.RDS` 和 `annotations.json`。
本整合版不附 R 執行環境、套件二進位檔或資料集。

兩個執行入口各自保留：

| 入口 | 用途 |
| --- | --- |
| `run_all.ps1` | 原快速版的安裝、測試與八階段實驗；沿用根目錄 README 的基準重現準備 |
| `run_delayed_fast.ps1` | Delayed3 整合測試、五方法比較、交叉驗證、批次計時與報告 |

從 repository 根目錄執行 Delayed3 整合流程：

```powershell
powershell -NoProfile -ExecutionPolicy Bypass -File .\project5_fast_scoring\run_delayed_fast.ps1
```

小型確認（apple 與 nile 兩個資料集）：

```powershell
powershell -NoProfile -ExecutionPolicy Bypass -File .\project5_fast_scoring\run_delayed_fast.ps1 -Smoke
```

也可以分別執行：

```powershell
Rscript project5_fast_scoring/tests/test_integration.R
Rscript project5_fast_scoring/experiments/run_integration_comparison.R --timing-repeats=3
Rscript project5_fast_scoring/experiments/benchmark_integration_timing.R --timing-repeats=3
Rscript project5_fast_scoring/experiments/summarize_integration_results.R
```

完整流程包含專用測試、42 個資料集、24 個 threshold、level 0–10、
來源分組五折驗證，以及同 process 的三次重複計時。
每次執行將原始序列、分數與完整分割存到新的 `integration/output-data/run_*/`，
執行紀錄存到 `logs/integration/`，兩者都由 Git 忽略。
這份快取和原快速版的 `output-data/` 分開，避免原 `main_fast.R` 重建輸出時影響整合結果。
`--smoke` 的公開輸出寫入 `results/integration/smoke/`，不取代完整結果。

## 固定比較方法

| 代號 | 方法 | 主表 threshold |
| --- | --- | --- |
| original | 原線性 SCOTH | 0.10 |
| original_fast | 我們的快速 SCOTH | 0.10 |
| delayed3_reference | 同組 Delayed3，原版計算引擎 | 0.09 |
| delayed3_fast | 整合版，短區間 exact、長區間 prefix sums，cutoff 64 | 0.09 |
| delayed3_fast_exact | 整合版，所有區間使用 exact replica（Inf） | 0.09 |

主表逐資料集以正確標註選擇最佳 level，平手取較小 level，並納入無切點的 level 0。
此協定用於重現同組的數字；它不是無標註自動部署的表現。
`results/integration/same_threshold_control.csv` 另以相同的 0.09／0.10 比較各方法，控制門檻差異。

[五方法直接對照](results/integration/method_comparison.md) 整理各方法的改動矩陣、
四組直接比較與 42 個資料集的時間表，將我們的速度改善與同組的品質改善分開呈現。
速度以相同方法的新舊引擎比較；品質差異需搭配相同 threshold 的控制結果解讀。
主表的原版與 Delayed3 使用不同 threshold，兩者的 F1 差異同時包含門檻影響。

`FixedLevel` 五折驗證只用訓練來源群組選 threshold 與 level，再固定到測試折。
`OracleLevel` 只從訓練折選 threshold，測試折仍依標註選 level，兩者分開回報。
同來源資料不跨折。此 benchmark 先前已被檢視，因此仍屬探索性內部驗證。
CV 搜尋上述 24 個有限門檻，各門檻均含 level 0；排除原 pipeline 另外加入的
0／Inf 極端控制。同組保存的 CV 選參皆在有限範圍內，實際數值另行核對。

## 結果檔案

| 路徑 | 內容 |
| --- | --- |
| `results/integration/summary.csv` | 五個方法的主表 F1、F1-biased、covering、TP／FP／FN |
| `results/integration/method_comparison.md` | 五方法改動矩陣、四組直接比較與逐資料集時間表 |
| `results/integration/method_pairwise_comparison.csv` | 四組方法的直接比較數值 |
| `results/integration/timing_methods_by_dataset.csv` | 42 列資料集、五方法並列的時間表 |
| `results/integration/method_comparison.png` | 五方法直接對照圖 |
| `results/integration/best_by_dataset.csv` | 各資料集選定的 threshold、level 與指標 |
| `results/integration/score_identity.csv` | 新舊分數是否相同及最大誤差 |
| `results/integration/selection_identity.csv` | 每個 threshold／level 的切點與分割比較 |
| `results/integration/identity_summary.csv` | 選點一致性摘要 |
| `results/integration/upstream_reproduction_check.csv` | 本機重現與同組保存結果的數值核對 |
| `results/integration/same_threshold_control.csv` | 相同 threshold 下的控制比較 |
| `results/integration/grouped_cv_summary.csv` | 固定來源分組五折驗證 |
| `results/integration/timing_summary.csv` | 同機重複計時與加速倍率 |
| `results/integration/timing_highres_summary.csv` | 高解析自適應批次計時，最終報告優先採用 |
| `results/integration/comparison.png` | F1 與實測耗時圖 |
| `results/integration/run_manifest.json` | 參數、版本、資料與程式雜湊 |
| `results/integration/audit_manifest.json` | 實際載入之 project0／project5／整合版源碼雜湊 |
| `results/integration/report.md` | 自動產生的主表、驗證與限制說明 |
| `integration/output-data/`、`logs/integration/` | 原始資料／完整預測與執行紀錄，Git 忽略 |

計時包含 repair、scoring、10 層 selection；排除讀檔、評估、輸出與畫圖。
每次都從原始輸入重算，未沿用保存的分數或區間 memoization。
同一 process 先 warm-up，輪替方法順序，每個資料集重跑三次並取中位數，再加總。
主表的 F1-biased 與 covering 使用由主要 F1 選定的同一份預測。

Windows 的 `proc.time()` 可能以 0.01 秒跳動。流程另使用 `Sys.time()` 的
自適應批次重測，讓每批至少累積 0.05 秒（最多 256 次），再除以呼叫次數。
每個呼叫都從原始資料開始，未重用分數；批次次數、實測時間及觀察到的時鐘
增量都保存在 `timing_highres_*` 檔案。最終報告與圖表優先使用此補充計時。

cutoff 64 的成本定義與原式相同，但浮點運算可能影響近乎同分的刪點順序；
因此實驗另外逐門檻、逐層檢查選點。Inf 模式用於更嚴格的一致性對照，
長區間仍需直接計算成本，不能一併宣稱最壞情況為 O(T log T)。
O(T log T) 描述的是有限 cutoff 下的 scoring；整合流程還包含 Delayed3
候選 mask 與其他步驟，沒有據此宣稱整條流程皆為相同最壞複雜度。

## 來源

- 原 SCOTH：<https://github.com/ahstat/scoth-segmentation>，
  commit `0eecacf1ae892b6cf9c2c3b45f965fe50c4fba5c`。
- Delayed3：<https://github.com/paul33818236/DataMining_Project>，
  commit `f0c887c71b0d3ddb189685ebe8707937b24b71b1`。
- 本機快速引擎：`R/`。

`vendor/delayed3/` 僅保留必要原始碼、測試與小型對照表，來源與 SHA-256
記錄於 `provenance.json`；原作者授權聲明保留於 `THIRD_PARTY_LICENSES.md`。
執行入口會驗證 vendor 大小與 SHA-256；根目錄 `.gitattributes` 保留其原始
位元，避免 Windows 換行轉換造成固定來源驗證失敗。
