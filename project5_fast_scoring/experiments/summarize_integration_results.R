# Validate the completed 42-dataset run and write a compact, shareable report.
# Usage from repository root: Rscript project5_fast_scoring/experiments/summarize_integration_results.R
if (.Platform$OS.type == "windows" && !isTRUE(l10n_info()[["UTF-8"]])) {
  locale = Sys.setlocale("LC_CTYPE", "English_United States.utf8")
  if (!nzchar(locale)) stop("A UTF-8 locale is required to write the report.")
}
file_arg = grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(file_arg)) stop("Run this file using Rscript.")
project = normalizePath(file.path(dirname(sub("^--file=", "", file_arg[1])), ".."), winslash = "/")
repo = dirname(project)
results = file.path(project, "results", "integration")
read_result = function(filename) read.csv(file.path(results, filename), stringsAsFactors = FALSE)
summary = read_result("summary.csv")
highres = file.exists(file.path(results, "timing_highres_summary.csv"))
timing = read_result(if (highres) "timing_highres_summary.csv" else "timing_summary.csv")
if (highres) {
  timing_manifest = jsonlite::read_json(file.path(results, "timing_highres_manifest.json"), simplifyVector = TRUE)
  stopifnot(identical(timing_manifest$status, "complete"), timing_manifest$dataset_count == 42L)
}
identity = read_result("identity_summary.csv")
scores = read_result("score_identity.csv")
reproduction = read_result("upstream_reproduction_check.csv")
cv = read_result("grouped_cv_summary.csv")
controlled = read_result("same_threshold_control.csv")
best = read_result("best_by_dataset.csv")
manifest = jsonlite::read_json(file.path(results, "run_manifest.json"), simplifyVector = TRUE)
main_hashes = if (is.null(manifest$relocated_source_md5)) manifest$source_md5 else manifest$relocated_source_md5
for (path in names(main_hashes)) {
  actual = unname(tools::md5sum(file.path(project, path)))
  stopifnot(identical(actual, as.character(main_hashes[[path]])))
}
if (highres) {
  stopifnot(identical(timing_manifest$teammate_commit, manifest$teammate_commit),
            identical(timing_manifest$R, manifest$R),
            identical(as.character(timing_manifest$data_md5), as.character(manifest$data_md5[["kpis.RDS"]])))
  timing_hashes = if (is.null(timing_manifest$relocated_source_md5)) timing_manifest$source_md5 else timing_manifest$relocated_source_md5
  for (path in names(timing_hashes)) {
    actual = unname(tools::md5sum(file.path(repo, path)))
    stopifnot(identical(actual, as.character(timing_hashes[[path]])))
  }
  # The two runs must have used the same integration backend, not merely the same labels.
  stopifnot(identical(as.character(manifest$source_md5[["R/delayed_fast.R"]]),
                      as.character(timing_manifest$source_md5[["project5_fast_scoring/R/delayed_fast.R"]])))
  stopifnot(identical(as.character(main_hashes[["R/delayed_fast.R"]]),
                      as.character(timing_hashes[["project5_fast_scoring/R/delayed_fast.R"]])))
}
relocation_path = file.path(results, "relocation_manifest.json")
relocation = if (file.exists(relocation_path)) jsonlite::read_json(relocation_path, simplifyVector = TRUE) else NULL
relocated_measurement = !is.null(relocation) && identical(relocation$measurement_run_id, manifest$run_id)
if (relocated_measurement) {
  check = read_result("relocation_verification.csv")
  stopifnot(nrow(check) == 42L * 3L, all(check$same_scores), all(check$same_repaired_series),
            all(check$same_initial_cost), all(check$same_cuts == check$settings),
            all(check$same_partitions == check$settings), all(check$same_gains == check$settings))
}
methods = c("original", "original_fast", "delayed3_reference", "delayed3_fast", "delayed3_fast_exact")
stopifnot(identical(summary$method, methods), all(summary$datasets == 42L),
          all(reproduction$matches), all(timing$repeats_per_dataset == manifest$timing_repeats),
          all(identity$settings == 42L * 24L * 10L),
          identity$all_cuts_identical[identity$candidate == "delayed3_fast_exact"])
reference_cv = read.csv(file.path(project, "vendor/delayed3/reference_results/fixed_method_cv_summary.csv"))
cv_checks = list()
for (pair in list(c("original", "Original"), c("delayed3_reference", "Delayed3"))) {
  for (rule in c("OracleLevel", "FixedLevel")) {
    a = cv[cv$method == pair[1] & cv$rule == rule, ]
    b = reference_cv[reference_cv$method == pair[2] & reference_cv$rule == rule, ]
    stopifnot(nrow(a) == 1L, nrow(b) == 1L)
    cv_checks[[length(cv_checks)+1L]] = data.frame(method = pair[1], rule = rule,
      F1_actual = a$F1_mean, F1_saved_reference = b$F1_mean,
      absolute_difference = abs(a$F1_mean-b$F1_mean), matches = abs(a$F1_mean-b$F1_mean) < 1e-10)
  }
}
cv_checks = do.call(rbind, cv_checks)
write.csv(cv_checks, file.path(results, "upstream_cv_reproduction_check.csv"), row.names = FALSE)
stopifnot(all(cv_checks$matches))

# Same descriptive grouped bootstrap as the teammate's report, plus the combined method.
folds = read.csv(file.path(project, "vendor/delayed3/reference_results/data_folds.csv"))
paired = list()
for (method in c("delayed3_reference", "delayed3_fast", "delayed3_fast_exact")) {
  a = best[best$method == "original", c("dataset", "F1")]
  b = best[best$method == method, c("dataset", "F1")]
  joined = merge(merge(a, b, by = "dataset", suffixes = c("_original", "_candidate")), folds, by = "dataset")
  delta = joined$F1_candidate - joined$F1_original
  groups = split(delta, joined$family)
  set.seed(31081)
  ci = quantile(replicate(5000, mean(unlist(groups[sample(seq_along(groups), length(groups), replace = TRUE)], use.names = FALSE))), c(.025, .975))
  paired[[length(paired)+1L]] = data.frame(method = method, mean_delta = mean(delta),
    ci95_lower = unname(ci[1]), ci95_upper = unname(ci[2]),
    wins = sum(delta > 1e-10), ties = sum(abs(delta) <= 1e-10), losses = sum(delta < -1e-10))
}
paired = do.call(rbind, paired)
write.csv(paired, file.path(results, "paired_difference.csv"), row.names = FALSE)

comparison_helpers = new.env(parent = globalenv())
sys.source(file.path(project, "experiments", "compare_existing_methods.R"), envir = comparison_helpers)
method_comparison_section = comparison_helpers$write_method_comparison(
  results, summary, timing, manifest, highres)

local_sources = c(
  paste0("project0_reproduction/R/", c("cost_functions.R", "scoth_scoring_algorithm.R", "scoth_selection_algorithm.R", "load_data.R", "metrics_F1.R", "metrics_TCPD.R", "pipeline_evaluation.R")),
  paste0("project5_fast_scoring/R/", c("cost_functions.R", "scoth_scoring_algorithm.R", "scoth_selection_algorithm.R", "scoth_fast_scoring.R")),
  "project5_fast_scoring/R/delayed_fast.R", "project5_fast_scoring/tests/test_integration.R",
  "project5_fast_scoring/experiments/run_integration_comparison.R", "project5_fast_scoring/experiments/summarize_integration_results.R",
  "project5_fast_scoring/experiments/benchmark_integration_timing.R", "project5_fast_scoring/experiments/validate_delayed3_provenance.ps1",
  "project5_fast_scoring/experiments/compare_existing_methods.R",
  "project5_fast_scoring/run_delayed_fast.ps1")
source_md5 = setNames(as.list(unname(tools::md5sum(file.path(repo, local_sources)))), local_sources)
jsonlite::write_json(list(run_id = manifest$run_id,
  highres_run_id = if (highres) timing_manifest$run_id else NULL,
  local_git_head = system2("git", c("--no-optional-locks", "-C", shQuote(repo), "rev-parse", "HEAD"), stdout = TRUE),
  local_source_md5 = source_md5,
  note = "The working-tree source hashes, rather than Git HEAD alone, identify this uncommitted integration.",
  completed_checks = c("42 datasets per method", "14 saved-main-metric checks", "4 saved CV checks", "exact combined cut identity across 10080 settings", "current/main/high-resolution source and data hashes")),
  file.path(results, "audit_manifest.json"), pretty = TRUE, auto_unbox = TRUE)

labels = c(original = "原線性 SCOTH", original_fast = "我們的快速 SCOTH",
  delayed3_reference = "同組 Delayed3", delayed3_fast = "整合版 cutoff 64", delayed3_fast_exact = "整合版 exact / Inf")
table = c("| 方法 | 平均 F1 | TP | FP | FN | 同機時間（秒） | 相對 Delayed3 加速 |",
          "| --- | ---: | ---: | ---: | ---: | ---: | ---: |")
for (method in methods) {
  s = summary[summary$method == method, ]; t = timing[timing$method == method, ]
  table = c(table, sprintf("| %s | %.6f | %d | %d | %d | %.3f | %.2f 倍 |",
    labels[method], s$F1_mean, s$TP_total, s$FP_total, s$FN_total,
    t$total_median_seconds, t$speedup_vs_delayed3_reference))
}
cv_table = c("| 方法 | 訓練折選 threshold、測試標註選 level | 訓練折選 threshold 與固定 level |",
              "| --- | ---: | ---: |")
for (method in methods) {
  oracle = cv$F1_mean[cv$method == method & cv$rule == "OracleLevel"]
  fixed = cv$F1_mean[cv$method == method & cv$rule == "FixedLevel"]
  cv_table = c(cv_table, sprintf("| %s | %.6f | %.6f |", labels[method], oracle, fixed))
}
identity_text = vapply(seq_len(nrow(identity)), function(i) {
  d = identity[i, ]
  sprintf("- `%s` 對 `%s`：切點一致 %d/%d，完整區間表一致 %d/%d。",
          d$candidate, d$reference, d$same_cuts, d$settings, d$same_partitions, d$settings)
}, character(1))
control_table = c("| 相同 threshold | 原版平均 F1 | Delayed3／整合版平均 F1 |",
                  "| --- | ---: | ---: |")
for (thr in c(.09, .10)) {
  old_f1 = controlled$F1_mean[controlled$method == "original" & abs(controlled$threshold-thr) < 1e-9]
  combined_f1 = controlled$F1_mean[controlled$method == "delayed3_fast" & abs(controlled$threshold-thr) < 1e-9]
  control_table = c(control_table, sprintf("| %.2f | %.6f | %.6f |", thr, old_f1, combined_f1))
}
combined_scores = scores[scores$candidate == "delayed3_fast", ]
combined_paired = paired[paired$method == "delayed3_fast", ]
report = c("# Delayed3 與快速 SCOTH 整合實測", "",
  paste0("執行識別：`", manifest$run_id, "`；", manifest$R, "。"), "",
  if (relocated_measurement) "此表保留先前已完成的同機實測數字。程式已併入 project5；搬移後重新驗證 42 個資料集、三種快速分支的分數及每層分割完全一致。原量測與搬移後的來源雜湊分別保留，沒有重新宣稱計時。" else character(0), "",
  "## 主比較", "",
  "相同 42 個 TCPD 資料集、代表標註、正負 5 樣本配對容忍範圍。",
  "原版與我們的快速版 threshold=0.10；Delayed3 與整合版 threshold=0.09。",
  "主表以正確標註逐資料集選 level 0–10，平手取較小 level。", "", table, "",
  sprintf("時間為同一 process 中，每個資料集重跑 %d 次、取中位數後加總；包含 repair、scoring 與 10 層 selection，排除讀檔、指標、圖表與輸出。", manifest$timing_repeats),
  if (highres) "主表採 Sys.time 高解析自適應批次計時，各批從原始輸入重算，目標至少 0.05 秒，再除以呼叫次數。原 proc.time 計時另存 timing_summary.csv 供對照。" else "目前為 proc.time 計時，Windows 可能以 0.01 秒跳動；短序列的精細倍率應以補充批次計時確認。", "",
  method_comparison_section, "",
  "## 相同門檻的控制比較", "", control_table, "",
  "Delayed3 的品質差異依賴門檻；在 0.10 時平均 F1 略低，在 0.09 時提高。主表同時包含方法與門檻的變動，不能將全部差異歸因於單一組件。", "",
  "## 一致性與重現", "", identity_text, "",
  sprintf("- cutoff 64 整合版與 Delayed3 的最大分數絕對差：`%.6g`。", max(combined_scores$max_abs_score_difference)),
  "- 原版及 Delayed3 的主表、逐資料集 level／F1／TP／FP／FN 與保存的同組結果相符；次要指標差異在浮點容許值內。",
  "- 來源分組五折的四項原版／Delayed3 參考結果也已核對相符。", "",
  "## 來源分組五折驗證", "", cv_table, "",
  "CV 只搜尋原定 24 個有限門檻（0.03–0.20、0.3–0.7、1），各門檻均含 level 0；不搜尋原 pipeline 額外的 0／Inf 極端控制。",
  "同組保存的 CV 選參皆位於上述有限範圍，此次數值核對相符。",
  "FixedLevel 的 threshold 與 level 只由訓練折決定；OracleLevel 的測試 level 仍使用標註。", "",
  "## 解讀限制", "",
  sprintf("- 整合版對原版平均 F1 差異 %.6f；來源群組 bootstrap 95%% 區間 [%.6f, %.6f]。", combined_paired$mean_delta, combined_paired$ci95_lower, combined_paired$ci95_upper),
  "- 主表是標註選層的重現結果，不能當成自動部署成績。門檻差異另有 `same_threshold_control.csv` 控制比較。",
  "- 同一 benchmark 曾用於開發；CV 仍屬探索性內部驗證，沒有提供未見外部資料的泛化保證。",
  "- cutoff 64 使用等價成本公式，但浮點結果不保證對任意資料逐位元相同；這次逐門檻與逐層驗證的結果列於上方。",
  "- Inf 模式維持 exact replica，但長區間重新掃描，不能同時宣稱最壞情況 O(T log T)。", "",
  "- 有限 cutoff 的 O(T log T) 指 scoring；完整流程仍含 Delayed3 候選 mask 等步驟，未宣稱整條流程的最壞複雜度相同。", "",
  "## 來源與產物", "",
  "Delayed3 固定來源：`paul33818236/DataMining_Project@f0c887c71b0d3ddb189685ebe8707937b24b71b1`。",
  "核心只取必要模組，沒有搬入對方的 runtime、套件二進位檔或資料集。",
  "原始序列、完整分數與分割留在 Git 忽略的 `project5_fast_scoring/integration/output-data/`；公開結果為統計 CSV、圖表與參數／程式雜湊。", "",
  "![整合比較](comparison.png)")
writeLines(enc2utf8(report), file.path(results, "report.md"), useBytes = TRUE)
png(file.path(results, "comparison.png"), width = 1600, height = 700, res = 130)
par(mfrow = c(1, 2), mar = c(8, 5, 3, 1))
plot_labels = c("Original", "Fast SCOTH", "Delayed3", "Combined 64", "Combined exact")
colors = c("grey65", "#4C78A8", "#F58518", "#54A24B", "#B279A2")
barplot(summary$F1_mean, names.arg = plot_labels, las = 2, ylim = c(0, 1), col = colors,
        ylab = "Mean F1", main = "TCPD: label-selected level 0-10")
abline(h = summary$F1_mean[1], lty = 2, col = "grey40")
timing = timing[match(methods, timing$method), , drop = FALSE]
barplot(timing$total_median_seconds, names.arg = plot_labels, las = 2, col = colors,
        ylab = "Sum of per-dataset median seconds",
        main = if (highres) "Matched adaptive-batch wall time" else "Matched proc.time timing")
invisible(dev.off())

# Display all five methods on a log time axis so fast methods stay visible.
png(file.path(results, "method_comparison.png"), width = 1700, height = 780, res = 140)
par(oma = c(2, 0, 0, 0))
layout(matrix(1:2, nrow = 1), widths = c(1.15, 1))
y = rev(seq_along(methods))
par(mar = c(6, 11, 5, 2))
plot(summary$F1_mean, y, xlim = c(0, 1), ylim = c(.5, 5.5),
     axes = FALSE, xlab = "Mean F1 (ground-truth-selected level 0-10)", ylab = "",
     pch = 19, col = colors, cex = 1.7, main = "Quality: five methods")
axis(1, at = seq(0, 1, .2))
axis(2, at = y, labels = plot_labels, las = 1, tick = FALSE, cex.axis = .95)
abline(v = summary$F1_mean[1], lty = 3, col = "grey65")
text(summary$F1_mean + .035, y, sprintf("%.6f", summary$F1_mean), adj = 0, cex = .95)
box()
par(mar = c(6, 2, 5, 4))
time_seconds = timing$total_median_seconds
stopifnot(all(is.finite(time_seconds)), all(time_seconds > 0))
time_limits = c(min(time_seconds) / 2, max(time_seconds) * 4)
plot(time_seconds, y, log = "x", xlim = time_limits, ylim = c(.5, 5.5),
     axes = FALSE, xlab = "Sum of per-dataset median seconds (log scale)", ylab = "",
     pch = 19, col = colors, cex = 1.7, main = "Runtime: lower is faster")
axis(1)
axis(2, at = y, labels = FALSE, tick = FALSE)
abline(h = y, col = "grey93", lty = 3)
points(time_seconds, y, pch = 19, col = colors, cex = 1.7)
text(time_seconds * 1.12, y, sprintf("%.3f s", time_seconds), adj = 0, cex = .95)
mtext(sprintf("42 datasets; %d repeats; Original/Fast threshold .10; Delayed3/Combined .09",
              manifest$timing_repeats), side = 1, line = .5, outer = TRUE, cex = .8)
box()
invisible(dev.off())

# Paired times reveal the small, mixed per-dataset differences between cutoffs.
wide_times = read_result("timing_methods_by_dataset.csv")
stopifnot(nrow(wide_times) == 42L)
cutoff_seconds = wide_times$delayed3_fast_seconds
exact_seconds = wide_times$delayed3_fast_exact_seconds
stopifnot(length(cutoff_seconds) == 42L, length(exact_seconds) == 42L,
          all(is.finite(cutoff_seconds)), all(is.finite(exact_seconds)))
png(file.path(results, "cutoff64_vs_exact.png"), width = 1400, height = 1750, res = 140)
par(mar = c(5, 13, 6, 3))
y = rev(seq_len(nrow(wide_times)))
plot(cutoff_seconds * 1000, y, type = "n", axes = FALSE,
     xlim = c(0, max(c(cutoff_seconds, exact_seconds)) * 1100),
     ylim = c(.5, nrow(wide_times) + .5),
     xlab = "Median per-call wall time (milliseconds; lower is faster)", ylab = "")
axis(1)
axis(2, at = y, labels = wide_times$dataset, las = 1, tick = FALSE, cex.axis = .85)
abline(h = y, col = "grey92", lty = 3)
segments(cutoff_seconds * 1000, y, exact_seconds * 1000, y, col = "grey65", lwd = 1.5)
points(cutoff_seconds * 1000, y, pch = 17, col = colors[4], cex = 1.1)
points(exact_seconds * 1000, y, pch = 19, col = colors[5], cex = 1.1)
title("Cutoff 64 vs exact: paired dataset timings", line = 3.7)
mtext(sprintf("Exact faster / slower / equal: %d / %d / %d; observed in this run only",
              sum(exact_seconds < cutoff_seconds), sum(exact_seconds > cutoff_seconds),
              sum(exact_seconds == cutoff_seconds)), side = 3, line = 2, cex = .9)
legend("top", inset = c(0, -.027), legend = c("Combined 64", "Combined exact"),
       pch = c(17, 19), col = colors[4:5], horiz = TRUE, bty = "n", xpd = NA, cex = .95)
box()
invisible(dev.off())
cat("RESULT_VALIDATION_PASSED\n")
print(cv_checks, row.names = FALSE)
cat("REPORT_WRITTEN project5_fast_scoring/results/integration/report.md\n")
