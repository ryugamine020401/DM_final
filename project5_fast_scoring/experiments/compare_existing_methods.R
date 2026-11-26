# Summarize the five measured methods; never rerun an algorithm or alter a manifest.
# Called by summarize_integration_results.R after its measurement validation.
write_method_comparison = function(results, summary, timing, manifest, highres) {
  methods = c("original", "original_fast", "delayed3_reference",
              "delayed3_fast", "delayed3_fast_exact")
  labels = c(original = "Original", original_fast = "Fast SCOTH",
             delayed3_reference = "Delayed3", delayed3_fast = "Combined 64",
             delayed3_fast_exact = "Combined exact")
  fail = function(message) stop(paste0("Method comparison: ", message), call. = FALSE)
  require_columns = function(x, columns, name) {
    missing = setdiff(columns, names(x))
    if (length(missing)) fail(paste(name, "missing columns:", paste(missing, collapse = ", ")))
  }
  finite_columns = function(x, columns, name) {
    for (column in columns) {
      if (!is.numeric(x[[column]]) || any(!is.finite(x[[column]]))) {
        fail(paste(name, "must have finite numeric", column))
      }
    }
  }
  read_result = function(filename) {
    path = file.path(results, filename)
    if (!file.exists(path)) fail(paste("missing input", filename))
    read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
  }
  write_csv = function(x, filename) {
    write.csv(x, file.path(results, filename), row.names = FALSE,
              na = "", fileEncoding = "UTF-8")
  }
  write_markdown = function(lines, filename) {
    writeLines(enc2utf8(lines), file.path(results, filename), useBytes = TRUE)
  }
  close_enough = function(a, b) abs(a - b) <= 1e-10 * pmax(1, abs(a), abs(b))
  bool_column = function(x, name) {
    if (!is.logical(x) || anyNA(x)) fail(paste(name, "must contain TRUE/FALSE without NA"))
    x
  }
  key = function(x, columns) do.call(paste, c(x[columns], sep = "\r"))
  validate_five = function(x, name, columns) {
    require_columns(x, c("method", "datasets", columns), name)
    if (nrow(x) != 5L || anyDuplicated(x$method) ||
        !setequal(x$method, methods) || anyNA(x$datasets) || any(x$datasets != 42L)) {
      fail(paste(name, "must contain exactly five methods with 42 datasets each"))
    }
    x[match(methods, x$method), , drop = FALSE]
  }
  if (!is.logical(highres) || length(highres) != 1L || is.na(highres)) {
    fail("highres must be one logical value")
  }
  if (!identical(as.integer(manifest$dataset_count), 42L) || isTRUE(manifest$smoke)) {
    fail("a completed full 42-dataset run is required")
  }
  summary = validate_five(summary, "summary", c("threshold", "F1_mean"))
  timing = validate_five(timing, "timing", c("threshold", "total_median_seconds", "repeats_per_dataset"))
  finite_columns(summary, c("threshold", "F1_mean"), "summary")
  finite_columns(timing, c("threshold", "total_median_seconds", "repeats_per_dataset"), "timing")
  if (any(timing$total_median_seconds <= 0) ||
      any(!close_enough(summary$threshold, timing$threshold)) ||
      any(!close_enough(summary$threshold, c(.10, .10, .09, .09, .09))) ||
      any(timing$repeats_per_dataset != manifest$timing_repeats)) {
    fail("summary/timing thresholds, repeats, or positive totals do not agree")
  }

  by_dataset = read_result(if (highres) "timing_highres_by_dataset.csv" else "timing_by_dataset.csv")
  seconds_column = if (highres) "median_seconds_per_call" else "seconds"
  require_columns(by_dataset, c("dataset", "method", seconds_column), "timing by dataset")
  finite_columns(by_dataset, seconds_column, "timing by dataset")
  datasets = sort(unique(by_dataset$dataset))
  if (nrow(by_dataset) != 210L || length(datasets) != 42L || anyNA(datasets) ||
      any(!nzchar(datasets)) || !setequal(by_dataset$method, methods) ||
      anyDuplicated(key(by_dataset, c("dataset", "method"))) ||
      any(by_dataset[[seconds_column]] < 0)) {
    fail("timing input must be the complete unique 42-dataset by 5-method grid")
  }
  if (highres) {
    require_columns(by_dataset, c("threshold", "length", "features", "repeats"), "high-resolution timing")
    finite_columns(by_dataset, c("threshold", "length", "features", "repeats"), "high-resolution timing")
    expected_threshold = summary$threshold[match(by_dataset$method, methods)]
    if (any(!close_enough(by_dataset$threshold, expected_threshold)) ||
        any(by_dataset$repeats != manifest$timing_repeats) ||
        any(by_dataset[[seconds_column]] <= 0) ||
        any(by_dataset$length < 2 | by_dataset$length != floor(by_dataset$length)) ||
        any(by_dataset$features < 1 | by_dataset$features != floor(by_dataset$features))) {
      fail("high-resolution per-dataset metadata does not agree with this run")
    }
  }
  wide = data.frame(dataset = datasets, length = NA_integer_, features = NA_integer_)
  if (all(c("length", "features") %in% names(by_dataset))) {
    for (i in seq_along(datasets)) {
      metadata = unique(by_dataset[by_dataset$dataset == datasets[i], c("length", "features")])
      if (nrow(metadata) != 1L || anyNA(metadata)) fail("dataset length/features must agree across methods")
      wide$length[i] = metadata$length
      wide$features[i] = metadata$features
    }
  }
  for (method in methods) {
    d = by_dataset[by_dataset$method == method, , drop = FALSE]
    if (nrow(d) != 42L || !setequal(d$dataset, datasets)) fail("method dataset sets differ")
    wide[[paste0(method, "_seconds")]] = d[[seconds_column]][match(datasets, d$dataset)]
    total = sum(wide[[paste0(method, "_seconds")]])
    if (!close_enough(total, timing$total_median_seconds[timing$method == method])) {
      fail(paste(method, "per-dataset times do not sum to the supplied timing summary"))
    }
  }
  ratio = function(a, b) ifelse(b == 0, ifelse(a == 0, NA_real_, Inf), a / b)
  wide$original_over_original_fast = ratio(wide$original_seconds, wide$original_fast_seconds)
  wide$delayed3_reference_over_delayed3_fast = ratio(wide$delayed3_reference_seconds, wide$delayed3_fast_seconds)
  wide$delayed3_reference_over_delayed3_fast_exact = ratio(wide$delayed3_reference_seconds, wide$delayed3_fast_exact_seconds)
  wide$delayed3_fast_over_delayed3_fast_exact = ratio(wide$delayed3_fast_seconds, wide$delayed3_fast_exact_seconds)

  scores = read_result("score_identity.csv")
  selection = read_result("selection_identity.csv")
  identities = read_result("identity_summary.csv")
  controlled = read_result("same_threshold_control.csv")
  cv = read_result("grouped_cv_summary.csv")
  require_columns(scores, c("dataset", "reference", "candidate", "score_identical", "max_abs_score_difference"), "score identity")
  require_columns(selection, c("dataset", "reference", "candidate", "threshold", "level", "same_cuts", "same_partition"), "selection identity")
  require_columns(identities, c("reference", "candidate", "settings", "same_cuts", "same_partitions"), "identity summary")
  require_columns(controlled, c("threshold", "method", "datasets", "F1_mean"), "same-threshold control")
  require_columns(cv, c("method", "rule", "datasets", "F1_mean"), "grouped CV")
  finite_columns(scores, "max_abs_score_difference", "score identity")
  finite_columns(controlled, c("threshold", "F1_mean"), "same-threshold control")
  finite_columns(cv, "F1_mean", "grouped CV")
  bool_column(scores$score_identical, "score_identical")
  bool_column(selection$same_cuts, "same_cuts")
  bool_column(selection$same_partition, "same_partition")
  expected_settings = 42L * length(manifest$thresholds) * length(setdiff(manifest$levels, 0L))
  if (expected_settings != 10080L) fail("expected the measured 24-threshold by 10-level grid")
  evidence = function(reference, candidate) {
    s = scores[scores$reference == reference & scores$candidate == candidate, , drop = FALSE]
    d = selection[selection$reference == reference & selection$candidate == candidate, , drop = FALSE]
    aggregate = identities[identities$reference == reference & identities$candidate == candidate, , drop = FALSE]
    if (nrow(s) != 42L || anyDuplicated(s$dataset) || !setequal(s$dataset, datasets) ||
        nrow(d) != expected_settings || anyDuplicated(key(d, c("dataset", "threshold", "level"))) ||
        any(!d$threshold %in% manifest$thresholds) || any(!d$level %in% setdiff(manifest$levels, 0L)) ||
        !setequal(d$dataset, datasets) || nrow(aggregate) != 1L ||
        aggregate$settings != nrow(d) || aggregate$same_cuts != sum(d$same_cuts) ||
        aggregate$same_partitions != sum(d$same_partition)) {
      fail(paste("incomplete or inconsistent identity evidence for", reference, candidate))
    }
    list(scores = s, selection = d)
  }
  original_evidence = evidence("original", "original_fast")
  hybrid_evidence = evidence("delayed3_reference", "delayed3_fast")
  exact_evidence = evidence("delayed3_reference", "delayed3_fast_exact")
  pairs = list(c("original", "original_fast"), c("delayed3_reference", "delayed3_fast"),
               c("delayed3_reference", "delayed3_fast_exact"), c("delayed3_fast", "delayed3_fast_exact"))
  direct_evidence = list(original_evidence, hybrid_evidence, exact_evidence)
  pair_rows = lapply(seq_along(pairs), function(i) {
    baseline = pairs[[i]][1L]; candidate = pairs[[i]][2L]
    b = match(baseline, methods); c = match(candidate, methods)
    if (i <= 3L) {
      e = direct_evidence[[i]]
      score_basis = "direct_saved_comparison"
      score_exact = sum(e$scores$score_identical)
      max_difference = max(e$scores$max_abs_score_difference)
      difference_kind = "observed_max_abs_difference"
      identity_basis = "direct_saved_comparison"
      same_cuts = sum(e$selection$same_cuts)
      same_partitions = sum(e$selection$same_partition)
    } else {
      h = hybrid_evidence$scores
      e = exact_evidence$scores[match(h$dataset, exact_evidence$scores$dataset), , drop = FALSE]
      exact_equals_reference = all(e$score_identical) && all(e$max_abs_score_difference == 0)
      score_basis = "derived_via_delayed3_reference"
      score_exact = if (exact_equals_reference) sum(h$score_identical) else NA_integer_
      max_difference = if (exact_equals_reference) max(h$max_abs_score_difference) else
        max(h$max_abs_score_difference + e$max_abs_score_difference)
      difference_kind = if (exact_equals_reference) "derived_max_abs_difference" else "triangle_inequality_upper_bound"
      hs = hybrid_evidence$selection
      es = exact_evidence$selection[match(key(hs, c("dataset", "threshold", "level")),
                                        key(exact_evidence$selection, c("dataset", "threshold", "level"))), , drop = FALSE]
      if (anyNA(es$dataset)) fail("hybrid and exact selection grids differ")
      identity_basis = "transitive_via_delayed3_reference"
      # Only shared equality to the reference proves equality between these two.
      same_cuts = if (all(hs$same_cuts & es$same_cuts)) nrow(hs) else NA_integer_
      same_partitions = if (all(hs$same_partition & es$same_partition)) nrow(hs) else NA_integer_
    }
    bt = timing$total_median_seconds[b]; ct = timing$total_median_seconds[c]
    data.frame(baseline = baseline, candidate = candidate,
      baseline_threshold = summary$threshold[b], candidate_threshold = summary$threshold[c],
      same_threshold = close_enough(summary$threshold[b], summary$threshold[c]),
      baseline_F1 = summary$F1_mean[b], candidate_F1 = summary$F1_mean[c],
      F1_delta = summary$F1_mean[c] - summary$F1_mean[b],
      baseline_seconds = bt, candidate_seconds = ct, speedup = bt / ct,
      time_reduction_percent = 100 * (1 - ct / bt),
      candidate_faster_datasets = sum(wide[[paste0(candidate, "_seconds")]] < wide[[paste0(baseline, "_seconds")]]),
      candidate_slower_datasets = sum(wide[[paste0(candidate, "_seconds")]] > wide[[paste0(baseline, "_seconds")]]),
      tied_datasets = sum(wide[[paste0(candidate, "_seconds")]] == wide[[paste0(baseline, "_seconds")]]),
      score_comparison_basis = score_basis, score_identical_datasets = score_exact,
      max_abs_score_difference = max_difference, score_difference_kind = difference_kind,
      identity_basis = identity_basis, identity_settings = expected_settings,
      same_cuts = same_cuts, same_partitions = same_partitions,
      stringsAsFactors = FALSE)
  })
  pairwise = do.call(rbind, pair_rows)
  if (any(!pairwise$same_threshold)) fail("the four direct speed comparisons require matched thresholds")
  control_value = function(method, threshold) {
    rows = controlled[controlled$method == method & abs(controlled$threshold - threshold) < 1e-9, , drop = FALSE]
    if (nrow(rows) != 1L || is.na(rows$datasets) || rows$datasets != 42L) fail("missing same-threshold control")
    rows$F1_mean
  }
  control_table = c("| 相同 threshold | Original F1 | Combined 64 F1 | F1 差（整合−原版） |",
                    "| --- | ---: | ---: | ---: |")
  for (threshold in c(.09, .10)) {
    original = control_value("original", threshold)
    combined = control_value("delayed3_fast", threshold)
    control_table = c(control_table, sprintf("| %.2f | %.6f | %.6f | %+.6f |", threshold, original, combined, combined-original))
  }
  if (nrow(cv) != 10L || anyDuplicated(key(cv, c("method", "rule"))) ||
      !setequal(cv$method, methods) || !setequal(cv$rule, c("FixedLevel", "OracleLevel")) ||
      anyNA(cv$datasets) || any(cv$datasets != 42L)) fail("expected ten complete grouped CV rows")

  feature_table = c(
    "| 方法 | 孤立脈衝修復 | 粗層候選限制，第 3 層釋放 | 評分資料結構／區間成本 | 快速 selection | threshold |",
    "| --- | --- | --- | --- | --- | ---: |",
    "| Original | 無 | 無 | 原版迴圈／原版成本 | 無 | 0.10 |",
    "| Fast SCOTH | 無 | 無 | heap＋鏈結串列／cutoff 64 混合成本 | 有 | 0.10 |",
    "| Delayed3 | 有 | 有 | 原版迴圈／原版成本 | 無 | 0.09 |",
    "| Combined 64 | 有 | 有 | heap＋鏈結串列／cutoff 64 混合成本 | 有 | 0.09 |",
    "| Combined exact | 有 | 有 | heap＋鏈結串列／全部使用原版成本算式（Inf） | 有 | 0.09 |")
  main_table = c("| 方法 | 平均 F1 | threshold | 42 資料集總秒數 |",
                 "| --- | ---: | ---: | ---: |")
  cv_table = c("| 方法 | FixedLevel F1 | OracleLevel F1 |", "| --- | ---: | ---: |")
  for (method in methods) {
    i = match(method, methods)
    main_table = c(main_table, sprintf("| %s | %.6f | %.2f | %.3f |", labels[method],
      summary$F1_mean[i], summary$threshold[i], timing$total_median_seconds[i]))
    cv_table = c(cv_table, sprintf("| %s | %.6f | %.6f |", labels[method],
      cv$F1_mean[cv$method == method & cv$rule == "FixedLevel"],
      cv$F1_mean[cv$method == method & cv$rule == "OracleLevel"]))
  }
  pair_table = c("| 基準 → 候選 | F1 差 | 加速倍數 | 耗時下降 | 候選快／慢／同 |",
                 "| --- | ---: | ---: | ---: | ---: |")
  for (i in seq_len(nrow(pairwise))) {
    d = pairwise[i, ]
    pair_table = c(pair_table, sprintf("| %s → %s | %+.6f | %.3f× | %.3f%% | %d／%d／%d |",
      labels[d$baseline], labels[d$candidate], d$F1_delta, d$speedup, d$time_reduction_percent,
      d$candidate_faster_datasets, d$candidate_slower_datasets, d$tied_datasets))
  }
  cutoff = pairwise[4L, ]
  exact_text = sprintf(paste0("Combined exact 相對 Combined 64 在本次總耗時下降 %.3f%%，",
    "42 個資料集中 %d 個較快、%d 個較慢、%d 個相同；按未四捨五入秒數比較。",
    "這是本次同機量測，沒有計時顯著性檢定，也不能推論 exact 對所有資料都較快。"),
    cutoff$time_reduction_percent, cutoff$candidate_faster_datasets,
    cutoff$candidate_slower_datasets, cutoff$tied_datasets)
  score_text = sprintf(paste0("Combined 64 與 Delayed3 的最大分數絕對差為 %.6g；",
    "Combined exact 與 Delayed3 的最大差為 %.6g。",
    "64 與 exact 的分數差由共同 reference 的分數證據推得（%s），",
    "不是新增一次演算法測量。"), pairwise$max_abs_score_difference[2L],
    pairwise$max_abs_score_difference[3L], cutoff$score_difference_kind)
  identity_text = sprintf(paste0("64 與 exact 的斷點及完整分割一致性，",
    "由兩者分別與 Delayed3 相同推得：斷點 %s/%d、完整分割 %s/%d。",
    "CSV 將此依據標為 transitive_via_delayed3_reference。"),
    ifelse(is.na(cutoff$same_cuts), "未能證明", cutoff$same_cuts), expected_settings,
    ifelse(is.na(cutoff$same_partitions), "未能證明", cutoff$same_partitions), expected_settings)
  threshold_text = paste0("Original／Fast SCOTH 主表使用 threshold=0.10；Delayed3 與兩個整合版使用 0.09。",
    "同門檻比較在 0.09 與 0.10 的 F1 差方向相反，主表跨方法的 F1 差不能全部歸因於演算法。",
    "上面四組直接加速比較各自維持相同門檻。")
  timing_text = sprintf(paste0("秒數為每資料集 %d 次重複的單次執行時間中位數，再加總 42 個資料集；",
    "不是三次量測總和。範圍包含修復（若有）、scoring 與 10 層 selection，排除讀檔與評估。%s"),
    manifest$timing_repeats, if (highres) "使用自適應批次的 wall time。" else "使用 proc.time elapsed；短時間可能受計時解析度影響。")
  level_text = paste0("主表 F1 使用每個資料集的真實標註挑選 level 0–10，不能當作未知標註的部署表現。",
    "FixedLevel 的 threshold 與 level 均由訓練折選擇；OracleLevel 的測試 level 仍使用標註。")
  numeric_text = paste0("cutoff 64 對長區間使用前綴和，浮點運算次序可能造成微小分數差。",
    "Inf 全長使用原版成本算式；不能將其 scoring 宣稱為最壞情況 O(T log T)。",
    "本次分割相同不保證所有輸入與門檻均相同。")
  dataset_table = c("| 資料集 | 長度 | 維度 | Original 秒 | Fast SCOTH 秒 | Delayed3 秒 | Combined 64 秒 | Combined exact 秒 |",
                    "| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |")
  for (i in seq_len(nrow(wide))) {
    d = wide[i, ]
    dataset_table = c(dataset_table, sprintf("| %s | %s | %s | %.3f | %.3f | %.3f | %.3f | %.3f |",
      d$dataset, ifelse(is.na(d$length), "—", format(d$length, scientific = FALSE, trim = TRUE)),
      ifelse(is.na(d$features), "—", d$features), d$original_seconds, d$original_fast_seconds,
      d$delayed3_reference_seconds, d$delayed3_fast_seconds, d$delayed3_fast_exact_seconds))
  }
  links = c("[五方法比較圖](method_comparison.png) · [cutoff 64 與 exact 逐資料比較圖](cutoff64_vs_exact.png)",
    "[直接比較原始 CSV](method_pairwise_comparison.csv) · [逐資料秒數與加速比 CSV](timing_methods_by_dataset.csv)")
  report_section = c("## 五個既有方法的直接比較", "", feature_table, "", pair_table, "",
    exact_text, "", threshold_text, "", "![五方法 F1 與耗時比較](method_comparison.png)", "", links, "",
    "[完整比較、數值一致性、CV 與 42 個資料集秒數表](method_comparison.md)")
  full_report = c("# 五個既有方法比較", "", paste0("執行識別：`", manifest$run_id,
      "`。此頁僅彙整已完成的量測，不新增方法或重跑演算法。"), "",
    "## 方法差異", "", feature_table, "",
    "修復為整段序列先處理一次；Delayed3 在第 1、2 層限制候選位置，第 3 層起釋放。", "",
    "## 主結果", "", main_table, "", timing_text, "", level_text, "",
    "![五方法 F1 與耗時比較](method_comparison.png)", "",
    "## 相同門檻的直接比較", "", pair_table, "",
    "加速倍數＝基準總秒數／候選總秒數；耗時下降＝1−候選總秒數／基準總秒數。F1 差＝候選−基準。", "",
    exact_text, "", "![cutoff 64 與 exact 逐資料耗時](cutoff64_vs_exact.png)", "",
    "## 同門檻控制", "", control_table, "", threshold_text, "",
    "## 分數與分割一致性", "", score_text, "", identity_text, "", numeric_text, "",
    "## 依來源群組的交叉驗證", "", cv_table, "", level_text, "",
    "完整驗證與設定見 [主報告](report.md) 及 grouped_cv_summary.csv。", "",
    "## 每個資料集的單次執行秒數", "", timing_text, "",
    "下表僅顯示三位小數；加總、加速比與快慢判定均使用 CSV 原始精度。", "",
    if (all(is.na(wide$length))) "此計時表未保存長度與維度，因此以 — 顯示；沒有借用其他量測的欄位。" else character(0), "",
    dataset_table, "", links)
  write_csv(pairwise, "method_pairwise_comparison.csv")
  write_csv(wide, "timing_methods_by_dataset.csv")
  write_markdown(full_report, "method_comparison.md")
  report_section
}
