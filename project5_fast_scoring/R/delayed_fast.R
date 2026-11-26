# Delayed3 + the project's fast SCOTH engine.
#
# The original and fast implementations are loaded into separate environments.
# Delayed3 repairs the complete series once, then scores that fixed series with
# the ordinary linear cost. This keeps the fast engine on its supported cost
# path instead of passing an unrecognised repair/cache closure to it.
#
# No files are written here. Timings cover only the computations named below;
# dataset loading, metrics, plotting and result serialization belong to runners.

load_delayed_fast_components = function(repo_root = ".") {
  repo_root = normalizePath(repo_root, winslash = "/", mustWork = TRUE)
  new_component_env = function() new.env(parent = asNamespace("stats"))
  original_env = new_component_env()
  fast_env = new_component_env()
  repair_env = new_component_env()

  load_files = function(folder, files, env) {
    for (filename in files) {
      path = file.path(repo_root, folder, filename)
      if (!file.exists(path)) stop("Required component is missing: ", path)
      sys.source(path, envir = env, keep.source = FALSE)
    }
  }
  core_files = c("cost_functions.R", "scoth_scoring_algorithm.R",
                 "scoth_selection_algorithm.R")
  load_files("project0_reproduction/R", core_files, original_env)
  load_files("project5_fast_scoring/R", core_files, fast_env)
  load_files("project5_fast_scoring/R", "scoth_fast_scoring.R", fast_env)
  # These two vendored modules have no top-level source() calls. The upstream
  # delayed recursion is ported below so its helpers can use either engine.
  load_files("project5_fast_scoring/vendor/delayed3",
             c("refined_costs.R", "score_refinements.R"), repair_env)

  methods = c("original", "original_fast", "delayed3_reference",
              "delayed3_fast", "delayed3_fast_exact")
  elapsed = function() unname(proc.time()[["elapsed"]])
  with_options = function(values, expr) {
    previous = options(values)
    on.exit(options(previous), add = TRUE)
    force(expr)
  }

  validate_x = function(x) {
    if (is.data.frame(x)) {
      x = as.data.frame(x)
      valid = nrow(x) >= 2L && ncol(x) >= 1L &&
        all(vapply(x, is.numeric, logical(1))) &&
        all(vapply(x, function(z) all(is.finite(z)), logical(1)))
    } else {
      valid = is.numeric(x) && is.null(dim(x)) && length(x) >= 2L &&
        all(is.finite(x))
    }
    if (!valid) stop("x must be a finite numeric vector or numeric data.frame with at least two rows.")
    x
  }

  resolve_cost_name = function(x, cost_name) {
    if (!is.character(cost_name) || length(cost_name) != 1L || is.na(cost_name)) {
      stop("cost_name must name one supported SCOTH cost.")
    }
    if (is.data.frame(x) && !grepl("_multivariate$", cost_name)) {
      cost_name = paste0(cost_name, "_multivariate")
    }
    if (!cost_name %in% names(original_env$all_cost_functions())) {
      stop("Unsupported cost_name: ", cost_name)
    }
    if (!is.data.frame(x) && grepl("_multivariate$", cost_name)) {
      stop("A multivariate cost requires a data.frame input.")
    }
    cost_name
  }

  repair_counts = function(original, processed) {
    if (is.data.frame(original)) {
      counts = vapply(seq_len(ncol(original)), function(j) {
        sum(original[[j]] != processed[[j]])
      }, numeric(1))
      features = names(original)
      n = nrow(original)
    } else {
      counts = sum(original != processed)
      features = "series"
      n = length(original)
    }
    data.frame(feature = features, n_repaired = unname(counts),
               fraction = unname(counts) / n, stringsAsFactors = FALSE)
  }

  # Prepare and score once; reuse the returned object for a threshold grid.
  # preparation_seconds: validation, optional whole-series repair, cost lookup.
  # scoring_seconds: the selected SCOTH scoring entry point, including its
  # initial full-series cost. There is no memoization in either reference path.
  score = function(x, method, cost_name = "reg_cusum_L2",
                   exact_max_len = NULL, repair_k = 4) {
    t0 = elapsed()
    method = match.arg(method, methods)
    x = validate_x(x)
    original_x = x
    delayed = startsWith(method, "delayed3_")
    fast = method %in% c("original_fast", "delayed3_fast", "delayed3_fast_exact")
    if (!is.numeric(repair_k) || length(repair_k) != 1L ||
        !is.finite(repair_k) || repair_k <= 0) stop("repair_k must be positive.")
    cost_name = resolve_cost_name(x, cost_name)
    if (delayed && !startsWith(cost_name, "reg_")) {
      stop("Delayed3 is defined here for the linear reg_cusum_L2 cost.")
    }
    if (delayed) x = repair_env$repair_isolated_impulses(x, k = repair_k)
    counts = repair_counts(original_x, x)
    backend = if (fast) fast_env else original_env
    cost_func = backend$all_cost_functions()[[cost_name]]
    cutoff = if (identical(method, "delayed3_fast_exact")) Inf else {
      if (is.null(exact_max_len)) 64 else exact_max_len
    }
    if (fast && (!is.numeric(cutoff) || length(cutoff) != 1L ||
                 is.na(cutoff) || cutoff < 0)) {
      stop("exact_max_len must be a nonnegative number or Inf.")
    }
    preparation_seconds = elapsed() - t0
    t0 = elapsed()
    if (fast) {
      value = with_options(list(scoth.fast_exact_max_len = cutoff),
        fast_env$scoth_scoring_func(x, cost_func, verbose = FALSE,
                                    algorithm = "fast"))
    } else {
      value = original_env$scoth_scoring_func(x, cost_func, verbose = FALSE)
    }
    scoring_seconds = elapsed() - t0
    list(method = method, x = x, original_x = original_x, cost_name = cost_name,
         cost_func = cost_func, cost_initial = value$cost_initial,
         changepoint_gain = value$changepoint_gain,
         repair_counts = counts, repaired_count = sum(counts$n_repaired),
         exact_max_len = if (fast) cutoff else NA_real_,
         preparation_seconds = preparation_seconds,
         scoring_seconds = scoring_seconds)
  }

  # Same delayed-release rules as the pinned Delayed3 implementation, with an
  # explicit helper backend. The original score vector is reused at every zoom.
  # This function deliberately has no level-0 row; runners add that no-cut
  # control when evaluating levels 0:nb_levels, matching upstream postprocessing.
  delayed_partitions = function(changepoint_gain, cost_initial, x, cost_func,
                                threshold, nb_levels = 10L, fast = FALSE,
                                release_level = 3L, min_distance = 3L) {
    if (length(threshold) != 1L || !is.finite(threshold) ||
        threshold <= 0 || threshold > 1 || length(nb_levels) != 1L ||
        !is.finite(nb_levels) || nb_levels < 1 || nb_levels != as.integer(nb_levels) ||
        length(release_level) != 1L || !is.finite(release_level) ||
        release_level < 1 || release_level != as.integer(release_level) ||
        length(min_distance) != 1L || !is.finite(min_distance) ||
        min_distance < 1 || min_distance != as.integer(min_distance)) {
      stop("threshold must be in (0,1]; levels, release_level and min_distance must be positive integers.")
    }
    if (!is.logical(fast) || length(fast) != 1L || is.na(fast)) {
      stop("fast must be TRUE or FALSE.")
    }
    n = length(changepoint_gain) + 1L
    if (n != if (is.data.frame(x)) nrow(x) else length(x)) {
      stop("changepoint_gain must have one fewer element than the series.")
    }
    if (any(!is.finite(changepoint_gain)) || any(changepoint_gain < 0)) {
      stop("Initial changepoint gains must be finite and nonnegative.")
    }
    if (max(changepoint_gain) < threshold) {
      partition = data.frame(s = 1, e = n + 1, cost = cost_initial)
      return(list(partitions = rep(list(partition), nb_levels),
                  changepoint_gains = rep(list(changepoint_gain), nb_levels)))
    }
    backend = if (fast) fast_env else original_env
    compute = function() {
      mask = repair_env$thin_change_scores(changepoint_gain, min_distance) > 0
      gains = list()
      partitions = list()
      gains[[1L]] = changepoint_gain
      if (release_level > 1L) gains[[1L]][!mask] = 0
      partitions[[1L]] = backend$get_partition_from_changepoint_gain(
        gains[[1L]], x, cost_func, 1, n + 1, threshold)
      if (nb_levels > 1L) for (level in 2:nb_levels) {
        gains[[level]] = backend$iterate_changepoint_gain_from_partition(
          partitions[[level - 1L]], changepoint_gain, cost_initial)
        if (level < release_level) {
          blocked = !mask & !is.na(gains[[level]])
          gains[[level]][blocked] = 0
        }
        partitions[[level]] = backend$get_partition_from_changepoint_gain(
          gains[[level]], x, cost_func, 1, n + 1, threshold)
      }
      list(partitions = partitions, changepoint_gains = gains)
    }
    if (fast) with_options(list(scoth.fast_selection = TRUE), compute()) else compute()
  }

  # selection_seconds includes mask construction, level recursion and exact
  # per-partition costs. It excludes repair, scoring and metric computation.
  select = function(scored, threshold, nb_levels = 10L,
                    release_level = 3L, min_distance = 3L) {
    method = match.arg(scored$method, methods)
    delayed = startsWith(method, "delayed3_")
    fast = method %in% c("original_fast", "delayed3_fast", "delayed3_fast_exact")
    t0 = elapsed()
    if (delayed) {
      value = delayed_partitions(scored$changepoint_gain, scored$cost_initial,
        scored$x, scored$cost_func, threshold, nb_levels, fast,
        release_level, min_distance)
    } else {
      if (length(threshold) != 1L || !is.finite(threshold) || threshold <= 0 ||
          threshold > 1 || length(nb_levels) != 1L || !is.finite(nb_levels) ||
          nb_levels < 1 || nb_levels != as.integer(nb_levels)) {
        stop("threshold must be in (0,1] and nb_levels must be a positive integer.")
      }
      # The authors' full pipeline skips recursive partition construction when
      # no initial score reaches the threshold. Calling the bare helper here
      # would unnecessarily build an empty df2 (and can fail on multivariate
      # inputs), so reproduce the pipeline's no-cut control explicitly.
      if (max(scored$changepoint_gain) < threshold) {
        partition = data.frame(s = 1, e = length(scored$changepoint_gain) + 2,
                               cost = scored$cost_initial)
        value = list(partitions = rep(list(partition), nb_levels),
                     changepoint_gains = rep(list(scored$changepoint_gain), nb_levels))
      } else {
        backend = if (fast) fast_env else original_env
        compute = function() backend$scoth_recursive_partitions(
          threshold, nb_levels, scored$changepoint_gain, scored$cost_initial,
          scored$x, scored$cost_func)
        value = if (fast) with_options(list(scoth.fast_selection = TRUE), compute()) else compute()
      }
    }
    value$selection_seconds = elapsed() - t0
    value
  }

  run = function(x, method, threshold, nb_levels = 10L,
                 cost_name = "reg_cusum_L2", exact_max_len = NULL,
                 repair_k = 4, release_level = 3L, min_distance = 3L) {
    scored = score(x, method, cost_name, exact_max_len, repair_k)
    selected = select(scored, threshold, nb_levels, release_level, min_distance)
    list(scoring = scored, selection = selected,
         total_seconds = scored$preparation_seconds + scored$scoring_seconds +
           selected$selection_seconds)
  }

  list(methods = methods, score = score, select = select, run = run,
       delayed_partitions = delayed_partitions,
       original_env = original_env, fast_env = fast_env, repair_env = repair_env,
       repo_root = repo_root)
}
