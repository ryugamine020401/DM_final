# High-resolution, adaptive-batch timing of the five fixed SCOTH methods.
# Run from the repository root or project5_fast_scoring:
#   Rscript project5_fast_scoring/experiments/benchmark_integration_timing.R
#   Rscript experiments/benchmark_integration_timing.R --smoke --timing-repeats=1
# Every measured call starts from raw x. No saved scoring or cost cache is used.
# This script is independent of run_integration_comparison.R and writes timing_highres_* only.

main = function() {
  suppressPackageStartupMessages(library(dplyr))
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Install the project's existing dependencies first.")
  }

  find_repo = function() {
    file_arg = grep("^--file=", commandArgs(FALSE), value = TRUE)
    candidates = c(getwd(), if (length(file_arg)) dirname(sub("^--file=", "", file_arg[1L])))
    for (candidate in candidates) {
      p = normalizePath(candidate, winslash = "/", mustWork = TRUE)
      for (i in seq_len(6L)) {
        if (file.exists(file.path(p, "project0_reproduction", "DESCRIPTION")) &&
            file.exists(file.path(p, "project5_fast_scoring", "R", "delayed_fast.R"))) return(p)
        parent = dirname(p)
        if (identical(parent, p)) break
        p = parent
      }
    }
    stop("Cannot locate repository root.")
  }

  args = commandArgs(TRUE)
  known = args == "--smoke" | grepl("^--timing-repeats=[0-9]+$", args)
  if (any(!known)) stop("Unknown argument: ", paste(args[!known], collapse = ", "))
  smoke = "--smoke" %in% args
  repeat_arg = grep("^--timing-repeats=", args, value = TRUE)
  if (length(repeat_arg) > 1L) stop("Specify --timing-repeats only once.")
  timing_repeats = if (length(repeat_arg)) {
    as.integer(sub("^--timing-repeats=", "", repeat_arg))
  } else if (smoke) 1L else 3L
  if (length(timing_repeats) != 1L || is.na(timing_repeats) || timing_repeats < 1L) {
    stop("--timing-repeats must be a positive integer.")
  }

  repo = find_repo()
  project = file.path(repo, "project5_fast_scoring")
  component_env = new.env(parent = globalenv())
  sys.source(file.path(project, "R", "delayed_fast.R"), envir = component_env)
  components = component_env$load_delayed_fast_components(repo)
  data_path = file.path(repo, "project0_reproduction", "public-data", "kpis.RDS")
  if (!file.exists(data_path)) stop("Missing local TCPD kpis.RDS; follow the root README.")
  data = readRDS(data_path)
  stopifnot(nrow(data) == 42L)
  if (smoke) data = data[data$dataset_name %in% c("apple", "nile"), , drop = FALSE]
  data = data[order(data$dataset_name), , drop = FALSE]

  methods = c("original", "original_fast", "delayed3_reference", "delayed3_fast", "delayed3_fast_exact")
  thresholds = setNames(c(.10, .10, .09, .09, .09), methods)
  levels = 10L
  min_batch_seconds = .05
  max_batch_calls = 256L
  results = file.path(project, "results", "integration", if (smoke) "smoke" else "")
  dir.create(results, recursive = TRUE, showWarnings = FALSE)
  write_csv = function(x, filename) {
    write.csv(x, file.path(results, filename), row.names = FALSE, na = "")
  }

  # Observed timestamp spacing is a diagnostic, not a claim of clock accuracy.
  # Adaptive batching keeps retained measurements above this spacing where possible.
  probe_samples = 2048L
  stamps = numeric(probe_samples)
  for (i in seq_len(probe_samples)) stamps[i] = as.numeric(Sys.time())
  steps = diff(stamps)
  positive_steps = steps[is.finite(steps) & steps > 0]
  clock_probe = list(samples = probe_samples,
    observed_min_positive_step_seconds = if (length(positive_steps)) min(positive_steps) else NA_real_,
    observed_median_positive_step_seconds = if (length(positive_steps)) median(positive_steps) else NA_real_,
    positive_steps = length(positive_steps),
    note = "Observed spacing of consecutive Sys.time timestamps; not an estimate of absolute timing accuracy.")

  source_paths = c("project5_fast_scoring/experiments/benchmark_integration_timing.R",
    "project5_fast_scoring/R/delayed_fast.R",
    file.path("project0_reproduction/R", c("cost_functions.R", "scoth_scoring_algorithm.R", "scoth_selection_algorithm.R")),
    file.path("project5_fast_scoring/R", c("cost_functions.R", "scoth_scoring_algorithm.R", "scoth_selection_algorithm.R", "scoth_fast_scoring.R")),
    file.path("project5_fast_scoring/vendor/delayed3", c("refined_costs.R", "score_refinements.R")))
  source_paths = gsub("\\", "/", source_paths, fixed = TRUE)
  source_hashes = setNames(as.list(unname(tools::md5sum(file.path(repo, source_paths)))), source_paths)
  run_id = format(Sys.time(), "%Y%m%d_%H%M%S", tz = "Asia/Taipei")
  started_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  status = "running"
  completed_datasets = 0L
  manifest = function(state) {
    jsonlite::write_json(list(run_id = run_id, status = state, smoke = smoke,
      started_at_utc = started_at,
      updated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      dataset_count = nrow(data), completed_datasets = completed_datasets,
      methods = methods, method_thresholds = as.list(thresholds), levels = levels,
      timing_repeats = timing_repeats, timer = "Sys.time() with difftime(..., units = 'secs')",
      min_batch_seconds = min_batch_seconds, max_batch_calls = max_batch_calls,
      clock_probe = clock_probe,
      adaptive_rule = "Each repeat starts with one call. Discard pilot batches shorter than the target and double calls up to 256. Retain the final batch elapsed/calls. Slow methods normally retain one call.",
      scope = "Every call reconstructs validation, optional whole-series repair, scoring and 10-level selection from raw input. No result/cost cache across calls. Includes function-call and small loop overhead; excludes data loading, metrics, explicit gc, output and plotting.",
      aggregation = "Median seconds_per_call over repeats within dataset/method; sum those dataset medians. This is per-call wall time, not CPU time.",
      clock_caveat = "Wall clock is not monotonic. Negative/non-finite intervals fail. Batch duration and call count are saved so sub-target retained measurements remain visible.",
      R = R.version.string, platform = R.version$platform,
      teammate_commit = "f0c887c71b0d3ddb189685ebe8707937b24b71b1",
      data_md5 = unname(tools::md5sum(data_path)), source_md5 = source_hashes),
      file.path(results, "timing_highres_manifest.json"),
      pretty = TRUE, auto_unbox = TRUE, na = "null")
  }
  on.exit({ if (status != "complete") manifest("incomplete") }, add = TRUE)
  manifest(status)

  # Compilation/first-use work is outside retained measurements for every method.
  warm = c(seq_len(30), seq_len(30) + 5)
  for (method in methods) invisible(components$run(warm, method, thresholds[[method]], levels))

  measure = function(x, method) {
    calls = 1L
    attempts = 0L
    discarded_calls = 0L
    discarded_seconds = 0
    repeat {
      invisible(gc())
      attempts = attempts + 1L
      started = Sys.time()
      for (call_i in seq_len(calls)) {
        # The original x is passed afresh; components$run prepares and scores it anew.
        last = components$run(x, method, thresholds[[method]], levels)
      }
      batch_seconds = as.numeric(difftime(Sys.time(), started, units = "secs"))
      if (!is.finite(batch_seconds) || batch_seconds < 0) {
        stop("Invalid wall-clock interval; retry without system clock adjustment.")
      }
      stopifnot(length(last$selection$partitions) == levels)
      if (batch_seconds >= min_batch_seconds || calls >= max_batch_calls) break
      discarded_calls = discarded_calls + calls
      discarded_seconds = discarded_seconds + batch_seconds
      calls = min(2L * calls, max_batch_calls)
    }
    if (batch_seconds <= 0) stop("No measurable wall time even at the batch-call cap.")
    list(batch_calls = calls, batch_seconds = batch_seconds,
         seconds_per_call = batch_seconds / calls,
         target_reached = batch_seconds >= min_batch_seconds,
         adaptive_attempts = attempts, discarded_pilot_calls = discarded_calls,
         discarded_pilot_seconds = discarded_seconds)
  }

  rows = list()
  cat(sprintf("HIGHRES_START datasets=%d methods=%d repeats=%d target=%.3fs max_calls=%d\n",
              nrow(data), length(methods), timing_repeats, min_batch_seconds, max_batch_calls))
  for (dataset_i in seq_len(nrow(data))) {
    name = data$dataset_name[dataset_i]
    frame = data$kpis[[dataset_i]]
    x = if (ncol(frame) == 1L) frame[, 1L] else frame
    for (rep_i in seq_len(timing_repeats)) {
      rotated = methods[((seq_along(methods) + dataset_i + rep_i - 2L) %% length(methods)) + 1L]
      for (method in rotated) {
        measured = measure(x, method)
        rows[[length(rows) + 1L]] = data.frame(run_id = run_id, dataset = name,
          length = nrow(frame), features = ncol(frame), method = method,
          threshold = thresholds[[method]], levels = levels, repetition = rep_i,
          batch_calls = measured$batch_calls, batch_seconds = measured$batch_seconds,
          seconds_per_call = measured$seconds_per_call,
          target_reached = measured$target_reached,
          adaptive_attempts = measured$adaptive_attempts,
          discarded_pilot_calls = measured$discarded_pilot_calls,
          discarded_pilot_seconds = measured$discarded_pilot_seconds)
      }
    }
    completed_datasets = dataset_i
    write_csv(do.call(rbind, rows), "timing_highres_raw.csv")
    manifest(status)
    cat(sprintf("HIGHRES %02d/%02d %s\n", dataset_i, nrow(data), name))
    flush.console()
  }

  raw = do.call(rbind, rows)
  stopifnot(nrow(raw) == nrow(data) * length(methods) * timing_repeats)
  by_dataset = do.call(rbind, lapply(split(raw, interaction(raw$dataset, raw$method, drop = TRUE)), function(d) {
    data.frame(dataset = d$dataset[1L], method = d$method[1L], threshold = d$threshold[1L],
      length = d$length[1L], features = d$features[1L], repeats = nrow(d),
      median_seconds_per_call = median(d$seconds_per_call),
      min_seconds_per_call = min(d$seconds_per_call), max_seconds_per_call = max(d$seconds_per_call),
      min_batch_calls = min(d$batch_calls), max_batch_calls = max(d$batch_calls),
      all_batches_reached_target = all(d$target_reached))
  }))
  by_dataset = by_dataset[order(by_dataset$dataset, match(by_dataset$method, methods)), , drop = FALSE]
  summary = do.call(rbind, lapply(methods, function(method) {
    d = by_dataset[by_dataset$method == method, , drop = FALSE]
    data.frame(method = method, datasets = nrow(d), threshold = thresholds[[method]],
      repeats_per_dataset = timing_repeats,
      total_median_seconds = sum(d$median_seconds_per_call),
      mean_dataset_seconds = mean(d$median_seconds_per_call),
      median_dataset_seconds = median(d$median_seconds_per_call),
      max_retained_batch_calls = max(d$max_batch_calls),
      datasets_with_subtarget_batches = sum(!d$all_batches_reached_target))
  }))
  ref_seconds = summary$total_median_seconds[summary$method == "delayed3_reference"]
  summary$speedup_vs_delayed3_reference = ref_seconds / summary$total_median_seconds
  write_csv(by_dataset, "timing_highres_by_dataset.csv")
  write_csv(summary, "timing_highres_summary.csv")
  status = "complete"
  manifest(status)
  print(summary, row.names = FALSE)
  cat("HIGHRES_TIMING_FINISHED\n")
  invisible(summary)
}

main()
