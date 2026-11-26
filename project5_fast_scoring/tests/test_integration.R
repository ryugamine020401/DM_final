# Integration checks for Delayed3 + the local fast SCOTH implementation.
# Run from the repository root:
#   Rscript project5_fast_scoring/tests/test_integration.R
# Or from project5_fast_scoring:
#   Rscript tests/test_integration.R
# No datasets, result files, or installed packages are modified by these tests.

run_integration_tests = function(repo_root = NULL) {
  if (is.null(repo_root)) {
    file_arg = grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(file_arg)) {
      script = sub("^--file=", "", file_arg[1])
      repo_root = normalizePath(file.path(dirname(script), "../.."), mustWork = TRUE)
    } else {
      repo_root = normalizePath(getwd(), mustWork = TRUE)
      if (basename(repo_root) == "project5_fast_scoring") repo_root = dirname(repo_root)
    }
  }
  core_file = file.path(repo_root, "project5_fast_scoring/R/delayed_fast.R")
  vendor_dir = file.path(repo_root, "project5_fast_scoring/vendor/delayed3")
  stopifnot(file.exists(core_file))
  if (!requireNamespace("scoth", quietly = TRUE)) {
    stop("The original scoth package is required for the independent vendor-reference tests.")
  }

  checks = 0L
  groups = 0L
  check = function(ok, label) {
    if (!isTRUE(ok)) stop("FAIL: ", label, call. = FALSE)
    checks <<- checks + 1L
    invisible(TRUE)
  }
  group = function(label) {
    groups <<- groups + 1L
    cat(sprintf("TEST %02d: %s\n", groups, label))
  }
  close_scores = function(a, b, label, tolerance = 1e-12) {
    check(length(a) == length(b) && all(is.finite(a)) && all(is.finite(b)) &&
            max(abs(a - b)) < tolerance, label)
  }
  points = function(selection) {
    lapply(selection$partitions, function(p) as.integer(head(p$e, -1L) - 1))
  }
  observable = function(selection) {
    selection[c("partitions", "changepoint_gains")]
  }
  nested = function(selection) {
    pp = points(selection)
    if (length(pp) < 2L) return(TRUE)
    all(vapply(2:length(pp), function(i) all(pp[[i - 1L]] %in% pp[[i]]), TRUE))
  }
  rejects = function(expr) inherits(tryCatch(force(expr), error = identity), "error")

  # Nondefault caller settings expose accidental global-option dependencies.
  old_options = options(scoth.scoring_algorithm = "original", scoth.fast_selection = FALSE,
                        scoth.fast_exact_max_len = 11)
  on.exit(options(old_options), add = TRUE)
  before_source = options()
  module = new.env(parent = globalenv())
  sys.source(core_file, envir = module)
  components = module$load_delayed_fast_components(repo_root)
  group("loading components preserves the caller's options")
  check(identical(options(), before_source), "source and loader must preserve options")

  # Evaluate the unmodified teammate function definitions in dependency order.
  # Skip only top-level source() calls, whose project-relative paths would point
  # outside this integration folder. Function bodies, including scoth::: calls,
  # are evaluated unchanged and supply an independent reference implementation.
  vendor = new.env(parent = globalenv())
  for (filename in c("refined_costs.R", "impulse_linear_cost.R",
                     "score_refinements.R", "delayed_thresholds.R", "cached_cost.R")) {
    for (expr in parse(file.path(vendor_dir, filename))) {
      if (is.call(expr) && identical(expr[[1L]], as.name("source"))) next
      eval(expr, envir = vendor)
    }
  }

  set.seed(104)
  random = c(rnorm(60, 0, 0.25), rnorm(60, 2, 0.25))
  spike = c(rep(c(-0.1, 0.1), 40), 3 + rep(c(-0.1, 0.1), 40))
  spike[40] = 20
  nearby = rep(c(-0.1, 0.1), 60)
  nearby[40:43] = nearby[40:43] + 3
  nearby[46:50] = nearby[46:50] + 2
  cases = list(
    random = random,
    isolated_spike = spike,
    nearby_events = nearby,
    constant = rep(2.5, 24),
    piecewise_linear = c(1:30, 30 - 0.5 * (1:30), rep(15, 20)) + 0,
    multivariate = data.frame(signal = random,
      volume = as.integer(rep(c(1000, 1001, 1000, 1002), 30)))
  )

  group("the fixed repair changes the intended isolated point once")
  repaired = components$score(spike, "delayed3_reference")
  check(repaired$repaired_count == 1L, "exactly one spike is repaired")
  check(identical(repaired$x[40], mean(spike[c(39, 41)])), "repair uses neighbor mean")
  check(identical(repaired$x[-40], spike[-40]), "other observations stay intact")
  check(identical(spike[40], 20), "input series remains unchanged")

  group("original fast scoring agrees with the original linear scoring")
  for (nm in names(cases)) {
    x = cases[[nm]]
    original = components$score(x, "original")
    exact = components$score(x, "original_fast", exact_max_len = Inf)
    check(identical(exact$changepoint_gain, original$changepoint_gain),
          paste(nm, "original fast exact scores"))
    check(identical(exact$cost_initial, original$cost_initial),
          paste(nm, "original initial cost"))
  }

  group("Delayed3 reference exactly follows the unmodified teammate modules")
  for (nm in names(cases)) {
    x = cases[[nm]]
    original_cost = vendor$make_impulse_linear_cost(x, k = 4)
    vendor_scoring = scoth::scoth_scoring_func(x, original_cost, verbose = FALSE)
    reference = components$score(x, "delayed3_reference")
    check(identical(reference$x, attr(original_cost, "repaired_series")),
          paste(nm, "fixed repaired observations"))
    check(identical(reference$cost_initial, vendor_scoring$cost_initial),
          paste(nm, "vendor initial cost"))
    check(identical(reference$changepoint_gain, vendor_scoring$changepoint_gain),
          paste(nm, "vendor reference scores"))
    for (threshold in c(0.05, 0.09)) {
      expected = vendor$scoth_delayed_partitions(threshold, 5,
        vendor_scoring$changepoint_gain, vendor_scoring$cost_initial, x, original_cost)
      actual = components$select(reference, threshold, nb_levels = 5)
      check(identical(observable(actual), expected),
            paste(nm, threshold, "vendor partitions and gains"))
    }
  }

  group("Delayed3 fast-exact preserves full scores, partitions, and gains")
  for (nm in names(cases)) {
    reference = components$score(cases[[nm]], "delayed3_reference")
    exact = components$score(cases[[nm]], "delayed3_fast_exact")
    check(identical(exact$changepoint_gain, reference$changepoint_gain),
          paste(nm, "Delayed3 exact scores"))
    for (threshold in c(0.05, 0.09)) {
      a = components$select(reference, threshold, nb_levels = 5)
      b = components$select(exact, threshold, nb_levels = 5)
      check(identical(observable(b), observable(a)),
            paste(nm, threshold, "Delayed3 exact selection"))
      check(nested(b), paste(nm, threshold, "nested partitions"))
    }
  }

  group("default cutoff 64 has close scores and the same cuts on noisy fixtures")
  # Degenerate constant/linear data are intentionally excluded from this hybrid
  # assertion: tiny roundoff can be amplified by the original recursion's zoom.
  for (nm in c("random", "isolated_spike", "nearby_events", "multivariate")) {
    reference = components$score(cases[[nm]], "delayed3_reference")
    hybrid = components$score(cases[[nm]], "delayed3_fast", exact_max_len = 64)
    close_scores(hybrid$changepoint_gain, reference$changepoint_gain,
                 paste(nm, "hybrid score tolerance"))
    for (threshold in c(0.05, 0.09)) {
      a = components$select(reference, threshold, nb_levels = 5)
      b = components$select(hybrid, threshold, nb_levels = 5)
      check(identical(points(a), points(b)), paste(nm, threshold, "hybrid cut identity"))
    }
  }

  group("fast gain updates preserve zero-cost segments and selected-cut NA markers")
  partition = data.frame(s = c(1, 4, 7), e = c(4, 7, 8), cost = c(10, 0, 0))
  gain = c(0.01, 0.02, 0.5, 0.03, 0.04, 0.6)
  options(scoth.fast_selection = TRUE)
  actual = components$fast_env$iterate_changepoint_gain_from_partition(partition, gain, 100)
  expected = components$original_env$iterate_changepoint_gain_from_partition(partition, gain, 100)
  check(identical(actual, expected), "fast gain update equals original")
  check(identical(actual, c(0.1, 0.2, NA_real_, 0, 0, NA_real_)),
        "zero costs and prior cut markers have the expected positions")
  options(scoth.fast_selection = FALSE)

  group("level 3 releases a close candidate while preserving earlier cuts")
  x = c(2, 0, 1, 3, -1, 2, 4, -2, 3, 0, 1, 4, -2, 1, 3, -1, 2, 4, 1, 0)
  scored = components$score(x, "delayed3_reference")
  gain = numeric(length(x) - 1L)
  gain[c(8, 9)] = c(0.9, 0.8)
  a = components$delayed_partitions(gain, scored$cost_initial, scored$x,
    scored$cost_func, threshold = 0.1, nb_levels = 4, fast = FALSE)
  b = components$delayed_partitions(gain, scored$cost_initial, scored$x,
    scored$cost_func, threshold = 0.1, nb_levels = 4, fast = TRUE)
  check(identical(observable(a), observable(b)), "release path equality")
  pp = points(b)
  check(identical(pp[[1]], 8L) && identical(pp[[2]], 8L), "close candidate suppressed in levels 1 and 2")
  check(identical(pp[[3]], c(8L, 9L)), "close candidate is eligible from level 3")
  check(nested(b), "released candidates do not remove an existing cut")

  group("release at level 1 recovers the author's selection rule")
  scored = components$score(random, "delayed3_reference")
  expected = components$original_env$scoth_recursive_partitions(0.05, 5,
    scored$changepoint_gain, scored$cost_initial, scored$x, scored$cost_func)
  actual = components$delayed_partitions(scored$changepoint_gain, scored$cost_initial,
    scored$x, scored$cost_func, threshold = 0.05, nb_levels = 5,
    fast = TRUE, release_level = 1L)
  check(identical(observable(actual), expected), "release=1 original recursion")

  group("no qualifying initial score returns valid repeated whole-series partitions")
  scored = components$score(random, "delayed3_reference")
  gain = rep(0, length(random) - 1L)
  actual = components$delayed_partitions(gain, scored$cost_initial, scored$x,
    scored$cost_func, threshold = 0.1, nb_levels = 5, fast = TRUE)
  check(all(vapply(actual$partitions, nrow, 0L) == 1L), "empty selection keeps whole series")
  check(all(vapply(actual$partitions, function(p) p$s == 1 && p$e == length(random) + 1, TRUE)),
        "whole-series boundaries are valid")

  group("original and original-fast handle a multivariate no-cut threshold")
  set.seed(317)
  no_cut_x = data.frame(a = rnorm(100), b = rnorm(100, 2))
  no_cut_original = components$score(no_cut_x, "original")
  no_cut_fast = components$score(no_cut_x, "original_fast")
  check(max(no_cut_original$changepoint_gain) < 1 && max(no_cut_fast$changepoint_gain) < 1,
        "threshold 1 is above every actual multivariate score")
  no_cut_a = components$select(no_cut_original, threshold = 1, nb_levels = 10)
  no_cut_b = components$select(no_cut_fast, threshold = 1, nb_levels = 10)
  for (selection in list(no_cut_a, no_cut_b)) {
    check(length(selection$partitions) == 10L &&
            all(vapply(selection$partitions, nrow, 0L) == 1L),
          "all ten levels contain one complete interval")
    check(all(lengths(points(selection)) == 0L), "all ten levels have no internal cuts")
    check(all(vapply(selection$partitions, function(p) {
      p$s == 1 && p$e == nrow(no_cut_x) + 1 &&
        identical(p$cost, no_cut_original$cost_initial)
    }, TRUE)), "no-cut intervals retain the complete-series cost")
  }
  check(identical(no_cut_a$partitions, no_cut_b$partitions),
        "original-fast has the same no-cut predictions and costs")

  group("input validation rejects short, nonfinite, and nonnumeric series")
  for (method in c("original", "original_fast", "delayed3_reference", "delayed3_fast", "delayed3_fast_exact")) {
    check(rejects(components$score(1, method)), paste(method, "one-point rejection"))
    check(rejects(components$score(c(1, NA_real_, 3), method)), paste(method, "NA rejection"))
    check(rejects(components$score(c(1, Inf, 3), method)), paste(method, "Inf rejection"))
    check(rejects(components$score(data.frame(a = 1:3, b = c("a", "b", "c")), method)),
          paste(method, "text-column rejection"))
  }

  group("all public paths restore caller options after success and rejection")
  options(scoth.scoring_algorithm = "original", scoth.fast_selection = FALSE,
          scoth.fast_exact_max_len = 11)
  before = options()
  for (method in c("original", "original_fast", "delayed3_reference", "delayed3_fast", "delayed3_fast_exact")) {
    s = components$score(random, method)
    components$select(s, 0.09, nb_levels = 4)
    check(identical(options(), before), paste(method, "option restoration"))
  }
  invisible(try(components$score(c(1, NA_real_), "delayed3_fast"), silent = TRUE))
  check(identical(options(), before), "option restoration after input error")

  cat(sprintf("INTEGRATION_TESTS_PASSED groups=%d checks=%d\n", groups, checks))
  invisible(list(groups = groups, checks = checks))
}

if (sys.nframe() == 0L) run_integration_tests()
