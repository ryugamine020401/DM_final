# One-time path-refactor check against the locally retained complete experiment.
# This does not rerun timing or change any saved numerical comparison tables.
# Usage: Rscript project5_fast_scoring/experiments/verify_integration_relocation.R
args = grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(args)) stop("Run using Rscript.")
project = normalizePath(file.path(dirname(sub("^--file=", "", args[1])), ".."), winslash = "/")
repo = dirname(project)
snapshot = file.path(project, "integration", "output-data", "relocation_metadata")
if (!file.exists(file.path(snapshot, "run_manifest.json")))
  stop("This optional relocation check needs the local, ignored pre-relocation experiment snapshot.")
manifest = jsonlite::read_json(file.path(snapshot, "run_manifest.json"), simplifyVector = TRUE)
raw = file.path(project, "integration", "output-data", paste0("run_", manifest$run_id))
module = new.env(parent = globalenv())
sys.source(file.path(project, "R", "delayed_fast.R"), envir = module)
components = module$load_delayed_fast_components(repo)
methods = c("original_fast", "delayed3_fast", "delayed3_fast_exact")
files = list.files(raw, pattern = "\\.RDS$", full.names = TRUE)
files = files[basename(files) != "all_settings.RDS"]
stopifnot(length(files) == 42L)
rows = list()
for (i in seq_along(files)) {
  saved = readRDS(files[i])
  x = saved$scoring$original$original_x
  for (method in methods) {
    before = saved$scoring[[method]]
    after = components$score(x, method)
    same_cuts = 0L; same_partitions = 0L; same_gains = 0L
    for (j in seq_along(manifest$thresholds)) {
      current = components$select(after, manifest$thresholds[j], 10L)
      previous = saved$selections[[method]][[j]]
      for (level in 1:10) {
        same_cuts = same_cuts + identical(as.integer(current$partitions[[level]]$s[-1]),
                                         as.integer(previous$partitions[[level]]$s[-1]))
        same_partitions = same_partitions + identical(current$partitions[[level]], previous$partitions[[level]])
        same_gains = same_gains + identical(current$changepoint_gains[[level]], previous$changepoint_gains[[level]])
      }
    }
    row = data.frame(dataset = saved$dataset, method = method,
      same_repaired_series = identical(after$x, before$x),
      same_initial_cost = identical(after$cost_initial, before$cost_initial),
      same_scores = identical(after$changepoint_gain, before$changepoint_gain),
      settings = length(manifest$thresholds) * 10L,
      same_cuts = same_cuts, same_partitions = same_partitions, same_gains = same_gains)
    stopifnot(row$same_repaired_series, row$same_initial_cost, row$same_scores,
              row$same_cuts == row$settings, row$same_partitions == row$settings,
              row$same_gains == row$settings)
    rows[[length(rows)+1L]] = row
  }
  cat(sprintf("RELOCATION %02d/42 %s\n", i, saved$dataset)); flush.console()
}
results = file.path(project, "results", "integration")
write.csv(do.call(rbind, rows), file.path(results, "relocation_verification.csv"), row.names = FALSE)
cat(sprintf("RELOCATION_VERIFIED datasets=42 methods=3 settings_per_method=%d\n", 42L*24L*10L))
