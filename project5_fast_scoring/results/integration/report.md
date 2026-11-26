# Delayed3 與快速 SCOTH 整合實測

執行識別：`20261125_115056`；R version 4.6.2 (2026-10-29 ucrt)。


## 主比較

相同 42 個 TCPD 資料集、代表標註、正負 5 樣本配對容忍範圍。
原版與我們的快速版 threshold=0.10；Delayed3 與整合版 threshold=0.09。
主表以正確標註逐資料集選 level 0–10，平手取較小 level。

| 方法 | 平均 F1 | TP | FP | FN | 同機時間（秒） | 相對 Delayed3 加速 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 原線性 SCOTH | 0.755645 | 89 | 62 | 19 | 65.131 | 1.01 倍 |
| 我們的快速 SCOTH | 0.755645 | 89 | 62 | 19 | 1.271 | 51.69 倍 |
| 同組 Delayed3 | 0.791319 | 94 | 62 | 14 | 65.704 | 1.00 倍 |
| 整合版 cutoff 64 | 0.791319 | 94 | 62 | 14 | 1.331 | 49.38 倍 |
| 整合版 exact / Inf | 0.791319 | 94 | 62 | 14 | 1.274 | 51.58 倍 |

時間為同一 process 中，每個資料集重跑 3 次、取中位數後加總；包含 repair、scoring 與 10 層 selection，排除讀檔、指標、圖表與輸出。
主表採 Sys.time 高解析自適應批次計時，各批從原始輸入重算，目標至少 0.05 秒，再除以呼叫次數。原 proc.time 計時另存 timing_summary.csv 供對照。

## 五個既有方法的直接比較

| 方法 | 孤立脈衝修復 | 粗層候選限制，第 3 層釋放 | 評分資料結構／區間成本 | 快速 selection | threshold |
| --- | --- | --- | --- | --- | ---: |
| Original | 無 | 無 | 原版迴圈／原版成本 | 無 | 0.10 |
| Fast SCOTH | 無 | 無 | heap＋鏈結串列／cutoff 64 混合成本 | 有 | 0.10 |
| Delayed3 | 有 | 有 | 原版迴圈／原版成本 | 無 | 0.09 |
| Combined 64 | 有 | 有 | heap＋鏈結串列／cutoff 64 混合成本 | 有 | 0.09 |
| Combined exact | 有 | 有 | heap＋鏈結串列／全部使用原版成本算式（Inf） | 有 | 0.09 |

| 基準 → 候選 | F1 差 | 加速倍數 | 耗時下降 | 候選快／慢／同 |
| --- | ---: | ---: | ---: | ---: |
| Original → Fast SCOTH | +0.000000 | 51.239× | 98.048% | 42／0／0 |
| Delayed3 → Combined 64 | +0.000000 | 49.380× | 97.975% | 42／0／0 |
| Delayed3 → Combined exact | +0.000000 | 51.576× | 98.061% | 42／0／0 |
| Combined 64 → Combined exact | +0.000000 | 1.044× | 4.258% | 29／13／0 |

Combined exact 相對 Combined 64 在本次總耗時下降 4.258%，42 個資料集中 29 個較快、13 個較慢、0 個相同；按未四捨五入秒數比較。這是本次同機量測，沒有計時顯著性檢定，也不能推論 exact 對所有資料都較快。

Original／Fast SCOTH 主表使用 threshold=0.10；Delayed3 與兩個整合版使用 0.09。同門檻比較在 0.09 與 0.10 的 F1 差方向相反，主表跨方法的 F1 差不能全部歸因於演算法。上面四組直接加速比較各自維持相同門檻。

![五方法 F1 與耗時比較](method_comparison.png)

[五方法比較圖](method_comparison.png) · [cutoff 64 與 exact 逐資料比較圖](cutoff64_vs_exact.png)
[直接比較原始 CSV](method_pairwise_comparison.csv) · [逐資料秒數與加速比 CSV](timing_methods_by_dataset.csv)

[完整比較、數值一致性、CV 與 42 個資料集秒數表](method_comparison.md)

## 相同門檻的控制比較

| 相同 threshold | 原版平均 F1 | Delayed3／整合版平均 F1 |
| --- | ---: | ---: |
| 0.09 | 0.747448 | 0.791319 |
| 0.10 | 0.755645 | 0.749186 |

Delayed3 的品質差異依賴門檻；在 0.10 時平均 F1 略低，在 0.09 時提高。主表同時包含方法與門檻的變動，不能將全部差異歸因於單一組件。

## 一致性與重現

- `delayed3_fast` 對 `delayed3_reference`：切點一致 10080/10080，完整區間表一致 10080/10080。
- `delayed3_fast_exact` 對 `delayed3_reference`：切點一致 10080/10080，完整區間表一致 10080/10080。
- `original_fast` 對 `original`：切點一致 10080/10080，完整區間表一致 10080/10080。

- cutoff 64 整合版與 Delayed3 的最大分數絕對差：`1.33227e-15`。
- 原版及 Delayed3 的主表、逐資料集 level／F1／TP／FP／FN 與保存的同組結果相符；次要指標差異在浮點容許值內。
- 來源分組五折的四項原版／Delayed3 參考結果也已核對相符。

## 來源分組五折驗證

| 方法 | 訓練折選 threshold、測試標註選 level | 訓練折選 threshold 與固定 level |
| --- | ---: | ---: |
| 原線性 SCOTH | 0.741359 | 0.459051 |
| 我們的快速 SCOTH | 0.741359 | 0.459051 |
| 同組 Delayed3 | 0.748985 | 0.476172 |
| 整合版 cutoff 64 | 0.748985 | 0.476172 |
| 整合版 exact / Inf | 0.748985 | 0.476172 |

CV 只搜尋原定 24 個有限門檻（0.03–0.20、0.3–0.7、1），各門檻均含 level 0；不搜尋原 pipeline 額外的 0／Inf 極端控制。
同組保存的 CV 選參皆位於上述有限範圍，此次數值核對相符。
FixedLevel 的 threshold 與 level 只由訓練折決定；OracleLevel 的測試 level 仍使用標註。

## 解讀限制

- 整合版對原版平均 F1 差異 0.035674；來源群組 bootstrap 95% 區間 [-0.006942, 0.080451]。
- 主表是標註選層的重現結果，不能當成自動部署成績。門檻差異另有 `same_threshold_control.csv` 控制比較。
- 同一 benchmark 曾用於開發；CV 仍屬探索性內部驗證，沒有提供未見外部資料的泛化保證。
- cutoff 64 使用等價成本公式，但浮點結果不保證對任意資料逐位元相同；這次逐門檻與逐層驗證的結果列於上方。
- Inf 模式維持 exact replica，但長區間重新掃描，不能同時宣稱最壞情況 O(T log T)。

- 有限 cutoff 的 O(T log T) 指 scoring；完整流程仍含 Delayed3 候選 mask 等步驟，未宣稱整條流程的最壞複雜度相同。

## 來源與產物

Delayed3 固定來源：`paul33818236/DataMining_Project@f0c887c71b0d3ddb189685ebe8707937b24b71b1`。
核心只取必要模組，沒有搬入對方的 runtime、套件二進位檔或資料集。
原始序列、完整分數與分割留在 Git 忽略的 `project5_fast_scoring/integration/output-data/`；公開結果為統計 CSV、圖表與參數／程式雜湊。

![整合比較](comparison.png)
