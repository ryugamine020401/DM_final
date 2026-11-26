# Combined SCOTH experiment. Run from the repository root:
# Rscript project5_fast_scoring/experiments/run_integration_comparison.R
# Optional: --smoke, --timing-repeats=3, --skip-timing
# Raw predictions stay in integration/output-data; public CSVs contain statistics.
suppressPackageStartupMessages(library(dplyr))
if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Install the project's existing dependencies first.")

find_repo = function() {
  args = commandArgs(FALSE)
  arg = grep("^--file=", args, value = TRUE)
  candidates = c(getwd(), if (length(arg)) dirname(sub("^--file=", "", arg[1])))
  for (candidate in candidates) {
    p = normalizePath(candidate, winslash = "/", mustWork = TRUE)
    for (i in 1:5) {
      if (file.exists(file.path(p, "project0_reproduction", "DESCRIPTION")) &&
          dir.exists(file.path(p, "project5_fast_scoring"))) return(p)
      parent = dirname(p)
      if (identical(parent, p)) break
      p = parent
    }
  }
  stop("Cannot locate repository root.")
}
repo = find_repo()
project = file.path(repo, "project5_fast_scoring")
source(file.path(project, "R", "delayed_fast.R"))
components = load_delayed_fast_components(repo)
args = commandArgs(TRUE)
smoke = "--smoke" %in% args
skip_timing = "--skip-timing" %in% args
repeat_arg = grep("^--timing-repeats=", args, value = TRUE)
timing_repeats = if (length(repeat_arg)) as.integer(sub("^--timing-repeats=", "", repeat_arg[1])) else 3L
stopifnot(length(timing_repeats) == 1L, is.finite(timing_repeats), timing_repeats >= 1L)
if (smoke) timing_repeats = 1L

results = file.path(project, "results", "integration", if (smoke) "smoke" else "")
run_id = format(Sys.time(), "%Y%m%d_%H%M%S", tz = "Asia/Taipei")
raw_root = file.path(project, "integration", "output-data", paste0(if (smoke) "smoke_" else "run_", run_id))
dir.create(results, recursive = TRUE, showWarnings = FALSE)
dir.create(raw_root, recursive = TRUE, showWarnings = FALSE)
write_csv = function(x, filename) write.csv(x, file.path(results, filename), row.names = FALSE, na = "")

# Load the original metric and annotation helpers without changing their code.
evaluation = new.env(parent = globalenv())
for (name in c("load_data.R", "metrics_F1.R", "metrics_TCPD.R", "pipeline_evaluation.R"))
  sys.source(file.path(repo, "project0_reproduction", "R", name), envir = evaluation)
data_folder = file.path(repo, "project0_reproduction", "public-data")
if (!all(file.exists(file.path(data_folder, c("kpis.RDS", "annotations.json")))))
  stop("Missing local TCPD data. Follow the root README to obtain public-data.")
data = evaluation$load_kpis(data_folder)
truths = evaluation$load_groundtruths(data_folder)
stopifnot(nrow(data) == 42L)
if (smoke) data = data[data$dataset_name %in% c("apple", "nile"), , drop = FALSE]
data = data[order(data$dataset_name), , drop = FALSE]
thresholds = c(seq(.03, .20, .01), .3, .4, .5, .6, .7, 1)
levels = 10L
methods = c("original", "original_fast", "delayed3_reference", "delayed3_fast", "delayed3_fast_exact")
main_threshold = setNames(c(.10, .10, .09, .09, .09), methods)
pairs = list(c("original", "original_fast"), c("delayed3_reference", "delayed3_fast"),
             c("delayed3_reference", "delayed3_fast_exact"))
folds = read.csv(file.path(project, "vendor", "delayed3", "reference_results", "data_folds.csv"))

cuts = function(partition) as.integer(partition$s[-1])
make_selection = function(predictions, T) {
  data.frame(index = seq.int(2L, T), predictions = as.integer(seq.int(2L, T) %in% predictions))
}
f1_for = function(predictions, T, gt) {
  b = make_selection(predictions, T)
  b$groundtruth = as.integer(b$index %in% gt)
  m = evaluation$metrics_F1_func(b)
  c(F1 = m$F1, TP = m$TP, FP = m$nb_pred - m$TP, FN = m$nb_gt - m$TP,
    predictions = m$nb_pred, truth_count = m$nb_gt)
}
pick_best = function(rows) rows[order(-rows$F1, rows$level)[1L], , drop = FALSE]
all_rows = list(); chosen_rows = list(); identity_rows = list(); score_rows = list()
reference_checks = list(); repair_rows = list(); selected_by_dataset = list()
cat(sprintf("RUN_START datasets=%d methods=%d thresholds=%d levels=0:%d\n",
            nrow(data), length(methods), length(thresholds), levels))
started = proc.time()[["elapsed"]]

for (dataset_i in seq_len(nrow(data))) {
  name = data$dataset_name[dataset_i]
  frame = data$kpis[[dataset_i]]
  x = if (ncol(frame) == 1L) frame[, 1L] else frame
  T = nrow(frame)
  truth_i = which(rownames(truths) == name)
  stopifnot(length(truth_i) == 1L)
  gt_row = truths[truth_i, , drop = FALSE]
  gt = gt_row$groundtruth[[1L]]
  scored = list(); selected = list()
  for (method in methods) {
    scored[[method]] = components$score(x, method)
    selected[[method]] = lapply(thresholds, function(thr) components$select(scored[[method]], thr, levels))
    rows = list()
    for (j in seq_along(thresholds)) {
      predictions = c(list(integer(0)), lapply(selected[[method]][[j]]$partitions, cuts))
      vals = t(vapply(predictions, f1_for, numeric(6), T = T, gt = gt))
      rows[[j]] = data.frame(dataset = name, method = method, threshold = thresholds[j],
                            level = 0:levels, vals, row.names = NULL)
    }
    rows = do.call(rbind, rows)
    all_rows[[length(all_rows) + 1L]] = rows
    main_rows = rows[abs(rows$threshold - main_threshold[method]) < 1e-9, , drop = FALSE]
    best = pick_best(main_rows)
    j = which.min(abs(thresholds - best$threshold))
    pred = if (best$level == 0L) integer(0) else cuts(selected[[method]][[j]]$partitions[[best$level]])
    input = data.frame(selection_threshold_included = best$threshold, selection_level = best$level)
    input$selection = list(make_selection(pred, T))
    tcpd = evaluation$pipeline_evaluation_single_selection(input, gt_row, "TCPD")$evaluation[[1L]]$TCPD$groundtruth
    best$F1_biased = tcpd$F1
    best$covering = tcpd$covering
    chosen_rows[[length(chosen_rows) + 1L]] = best
    repair_rows[[length(repair_rows) + 1L]] = data.frame(dataset = name, method = method,
      changed_values = scored[[method]]$repaired_count, preparation_seconds = scored[[method]]$preparation_seconds,
      scoring_seconds = scored[[method]]$scoring_seconds)
    cat(sprintf("DATASET %02d/%02d %-22s %-22s F1=%.4f level=%d\n",
                dataset_i, nrow(data), name, method, best$F1, best$level))
    flush.console()
  }
  for (pair in pairs) {
    a = scored[[pair[1L]]]$changepoint_gain; b = scored[[pair[2L]]]$changepoint_gain
    score_rows[[length(score_rows) + 1L]] = data.frame(dataset = name, reference = pair[1L],
      candidate = pair[2L], score_identical = identical(a, b), max_abs_score_difference = max(abs(a-b)))
    for (j in seq_along(thresholds)) {
      for (level in seq_len(levels)) {
        pa = selected[[pair[1L]]][[j]]$partitions[[level]]
        pb = selected[[pair[2L]]][[j]]$partitions[[level]]
        identity_rows[[length(identity_rows) + 1L]] = data.frame(dataset = name,
          reference = pair[1L], candidate = pair[2L], threshold = thresholds[j], level = level,
          same_cuts = identical(cuts(pa), cuts(pb)), same_partition = identical(pa, pb))
      }
    }
  }
  # Raw sequences, scores and full predictions are not public result artifacts.
  saveRDS(list(dataset = name, scoring = scored, selections = selected), file.path(raw_root, paste0(name, ".RDS")))
  selected_by_dataset[[name]] = NULL
}
all_settings = do.call(rbind, all_rows)
best = do.call(rbind, chosen_rows)
score_cmp = do.call(rbind, score_rows)
identity_cmp = do.call(rbind, identity_rows)
repair_stats = do.call(rbind, repair_rows)
saveRDS(all_settings, file.path(raw_root, "all_settings.RDS"))
write_csv(best, "best_by_dataset.csv")
write_csv(score_cmp, "score_identity.csv")
write_csv(identity_cmp, "selection_identity.csv")
write_csv(repair_stats, "repair_and_scoring.csv")
summarize_best = function(rows) {
  do.call(rbind, lapply(split(rows, rows$method), function(d) data.frame(method = d$method[1L],
    datasets = nrow(d), threshold = d$threshold[1L], F1_mean = mean(d$F1), F1_sd = sd(d$F1),
    F1_biased_mean = mean(d$F1_biased), covering_mean = mean(d$covering),
    TP_total = sum(d$TP), FP_total = sum(d$FP), FN_total = sum(d$FN),
    micro_precision = sum(d$TP) / sum(d$predictions), micro_recall = sum(d$TP) / sum(d$truth_count))))
}
summary = summarize_best(best)
summary = summary[match(methods, summary$method), , drop = FALSE]
write_csv(summary, "summary.csv")

# Controlled threshold comparison: keep the threshold equal across methods.
controlled = do.call(rbind, lapply(c(.09, .10), function(thr) {
  rows = all_settings[abs(all_settings$threshold-thr) < 1e-9, , drop = FALSE]
  picked = do.call(rbind, lapply(split(rows, interaction(rows$dataset, rows$method, drop = TRUE)), pick_best))
  do.call(rbind, lapply(split(picked, picked$method), function(d) data.frame(threshold = thr,
    method = d$method[1L], datasets = nrow(d), F1_mean = mean(d$F1), TP_total = sum(d$TP),
    FP_total = sum(d$FP), FN_total = sum(d$FN))))
}))
write_csv(controlled, "same_threshold_control.csv")

# Reproduce the teammate's saved metrics instead of silently assuming success.
reference = read.csv(file.path(project, "vendor", "delayed3", "reference_results", "per_dataset.csv"))
for (pair in list(c("original", "Original"), c("delayed3_reference", "Delayed3"))) {
  actual = best[best$method == pair[1L], , drop = FALSE]
  expected = reference[reference$pipeline == pair[2L], , drop = FALSE]
  expected = expected[match(actual$dataset, expected$dataset), , drop = FALSE]
  for (column in c("F1", "TP", "FP", "FN", "level", "F1_biased", "covering")) {
    delta = abs(actual[[column]] - expected[[column]])
    reference_checks[[length(reference_checks) + 1L]] = data.frame(method = pair[1L],
      column = column, datasets = nrow(actual), max_abs_difference = max(delta), matches = all(delta < 1e-10))
  }
}
reference_check = do.call(rbind, reference_checks)
write_csv(reference_check, "upstream_reproduction_check.csv")

if (!smoke) {
  # Fixed source-group folds. Parameter choices use training datasets only.
  cv_data = merge(all_settings, folds, by = "dataset", all.x = TRUE, sort = FALSE)
  stopifnot(!anyNA(cv_data$fold))
  cv_rows = list(); cv_choices = list()
  for (method in methods) for (rule in c("OracleLevel", "FixedLevel")) for (fold in 0:4) {
    rows = cv_data[cv_data$method == method, , drop = FALSE]
    if (rule == "OracleLevel") {
      rows = do.call(rbind, lapply(split(rows, interaction(rows$dataset, rows$threshold, drop = TRUE)), pick_best))
      train = aggregate(F1 ~ threshold, rows[rows$fold != fold, ], mean)
      train = train[order(-train$F1, -train$threshold)[1L], , drop = FALSE]
      test = rows[rows$fold == fold & abs(rows$threshold-train$threshold) < 1e-9, , drop = FALSE]
      chosen_level = NA_integer_
    } else {
      train = aggregate(F1 ~ threshold + level, rows[rows$fold != fold, ], mean)
      train = train[order(-train$F1, train$level, -train$threshold)[1L], , drop = FALSE]
      test = rows[rows$fold == fold & abs(rows$threshold-train$threshold) < 1e-9 & rows$level == train$level, , drop = FALSE]
      chosen_level = train$level
    }
    test$rule = rule
    cv_rows[[length(cv_rows) + 1L]] = test
    cv_choices[[length(cv_choices) + 1L]] = data.frame(method = method, rule = rule, test_fold = fold,
      threshold = train$threshold, level = chosen_level, training_F1 = train$F1)
  }
  cv = do.call(rbind, cv_rows)
  cv_summary = do.call(rbind, lapply(split(cv, interaction(cv$method, cv$rule, drop = TRUE)), function(d)
    data.frame(method = d$method[1L], rule = d$rule[1L], datasets = nrow(d), F1_mean = mean(d$F1), F1_sd = sd(d$F1))))
  write_csv(cv_summary, "grouped_cv_summary.csv")
  write_csv(do.call(rbind, cv_choices), "grouped_cv_settings.csv")
  write_csv(cv[, c("dataset", "family", "fold", "method", "rule", "threshold", "level", "F1")], "grouped_cv_by_dataset.csv")
}

# Matched process timing. Every timed run starts from raw data, without reuse.
timings = list()
if (!skip_timing) {
  warm = c(seq_len(30), seq_len(30)+5)
  for (method in methods) invisible(components$run(warm, method, main_threshold[method], levels))
  for (dataset_i in seq_len(nrow(data))) {
    name = data$dataset_name[dataset_i]; frame = data$kpis[[dataset_i]]
    x = if (ncol(frame) == 1L) frame[, 1L] else frame
    for (rep_i in seq_len(timing_repeats)) {
      rotated = methods[((seq_along(methods) + dataset_i + rep_i - 2L) %% length(methods)) + 1L]
      for (method in rotated) {
        invisible(gc())
        t0 = proc.time()[["elapsed"]]
        invisible(components$run(x, method, main_threshold[method], levels))
        elapsed = proc.time()[["elapsed"]] - t0
        timings[[length(timings) + 1L]] = data.frame(dataset = name, method = method,
          repetition = rep_i, seconds = elapsed)
      }
    }
    cat(sprintf("TIMING %02d/%02d %s\n", dataset_i, nrow(data), name)); flush.console()
  }
  timing_raw = do.call(rbind, timings)
  timing_median = aggregate(seconds ~ dataset + method, timing_raw, median)
  timing_summary = do.call(rbind, lapply(split(timing_median, timing_median$method), function(d)
    data.frame(method = d$method[1L], datasets = nrow(d), repeats_per_dataset = timing_repeats,
      total_median_seconds = sum(d$seconds), mean_dataset_seconds = mean(d$seconds),
      median_dataset_seconds = median(d$seconds))))
  timing_summary = timing_summary[match(methods, timing_summary$method), , drop = FALSE]
  ref_seconds = timing_summary$total_median_seconds[timing_summary$method == "delayed3_reference"]
  timing_summary$speedup_vs_delayed3_reference = ref_seconds/timing_summary$total_median_seconds
  write_csv(timing_raw, "timing_raw.csv")
  write_csv(timing_median, "timing_by_dataset.csv")
  write_csv(timing_summary, "timing_summary.csv")
}

identity_summary = do.call(rbind, lapply(split(identity_cmp, identity_cmp$candidate), function(d)
  data.frame(reference = d$reference[1L], candidate = d$candidate[1L], settings = nrow(d),
    same_cuts = sum(d$same_cuts), same_partitions = sum(d$same_partition),
    all_cuts_identical = all(d$same_cuts))))
write_csv(identity_summary, "identity_summary.csv")
source_paths = c("R/delayed_fast.R", "experiments/run_integration_comparison.R", "tests/test_integration.R",
  paste0("vendor/delayed3/", c("refined_costs.R", "score_refinements.R", "delayed_thresholds.R")))
source_hashes = setNames(as.list(unname(tools::md5sum(file.path(project, source_paths)))), source_paths)
jsonlite::write_json(list(run_id = run_id, smoke = smoke, dataset_count = nrow(data), methods = methods,
  thresholds = thresholds, levels = 0:levels, timing_repeats = if(skip_timing) 0L else timing_repeats,
  teammate_commit = "f0c887c71b0d3ddb189685ebe8707937b24b71b1", R = R.version.string,
  data_md5 = as.list(setNames(unname(tools::md5sum(file.path(data_folder, c("kpis.RDS", "annotations.json")))),
                             c("kpis.RDS", "annotations.json"))),
  source_md5 = source_hashes,
  protocol = "Main table: fixed method thresholds; ground-truth-selected best level 0:10. FixedLevel CV learns threshold and level on training source groups only. Previously inspected benchmark: exploratory internal validation.",
  timing_scope = "Same process, 3 repeats by default, rotated method order, per-dataset medians; raw input through repair/scoring/10-level selection; excludes metrics/loading/output and cost memoization."),
  file.path(results, "run_manifest.json"), pretty = TRUE, auto_unbox = TRUE)
capture.output(sessionInfo(), file = file.path(raw_root, "sessionInfo.txt"))

# A compact static artifact for the report; measurements, not extrapolations.
png(file.path(results, "comparison.png"), width = 1600, height = 700, res = 130)
par(mfrow = c(1, 2), mar = c(8, 5, 3, 1))
labels = c("Original", "Fast SCOTH", "Delayed3", "Combined 64", "Combined exact")
barplot(summary$F1_mean, names.arg = labels, las = 2, ylim = c(0, 1), col = c("grey65", "#4C78A8", "#F58518", "#54A24B", "#B279A2"),
        ylab = "Mean F1", main = "TCPD: label-selected level 0-10")
abline(h = summary$F1_mean[1], lty = 2, col = "grey40")
if (length(timings)) {
  barplot(timing_summary$total_median_seconds, names.arg = labels, las = 2,
          col = c("grey65", "#4C78A8", "#F58518", "#54A24B", "#B279A2"),
          ylab = "Sum of per-dataset median seconds", main = "Matched end-to-end timing")
} else plot.new()
invisible(dev.off())
cat("\nSUMMARY\n"); print(summary, row.names = FALSE)
cat("\nIDENTITY\n"); print(identity_summary, row.names = FALSE)
if (length(timings)) { cat("\nTIMING\n"); print(timing_summary, row.names = FALSE) }
cat("\nUPSTREAM_REPRODUCTION\n"); print(reference_check, row.names = FALSE)
cat(sprintf("TOTAL_WALL_SECONDS %.2f\n", proc.time()[["elapsed"]]-started))
if (!all(reference_check$matches)) stop("Saved upstream metrics did not reproduce; inspect upstream_reproduction_check.csv.")
if (!all(identity_cmp$same_cuts[identity_cmp$candidate == "delayed3_fast_exact"]))
  stop("Exact combined method changed Delayed3 predictions.")
cat("DELAYED_FAST_COMPARISON_FINISHED\n")
