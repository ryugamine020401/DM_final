# Author-style recursion with coarse-to-fine release of suppressed candidates.
# This extends Algorithm 2; it is not claimed to be the unchanged Algorithm 2.

source("r_extension/score_refinements.R")

## Delayed selection of changepoints using a grid of thresholds and levels.
scoth_delayed_partitions = function(threshold, nb_levels=10, changepoint_gain,
                                   cost_initial, x, cost_func,
                                   release_level=3L, min_distance=3L) {
  
  # The delayed selection algorithm works by iteratively refining the selection of changepoints across 
  # multiple levels. At each level, it computes the gains for potential changepoints and selects those 
  # that exceed the specified threshold. The release_level parameter controls how many levels of refinement 
  # are performed before releasing suppressed candidates. The min_distance parameter ensures that selected 
  # changepoints are sufficiently spaced apart.

  # The function returns a list containing the partitions and the changepoint gains for each level
  stopifnot(release_level>=1, nb_levels>=1, threshold>0, threshold<=1)
  n=length(changepoint_gain)+1L
  
  # If the maximum changepoint gain is below the threshold, no changepoints are selected, 
  # and the function returns a single partition covering the entire series with the initial cost.
  if (max(changepoint_gain)<threshold) {
    partition=data.frame(s=1,e=n+1,cost=cost_initial)
    return(list(partitions=rep(list(partition),nb_levels),
                changepoint_gains=rep(list(changepoint_gain),nb_levels)))
  }

  # The function uses a mask to identify which changepoints are valid based on the minimum distance constraint. 
  # It then iteratively computes the gains and partitions for each level, applying the threshold and release level logic to determine which 
  # changepoints to include in the final selection.
  mask=thin_change_scores(changepoint_gain,min_distance)>0
  gains=list(); partitions=list()
 
  # The first level of gains is computed directly from the changepoint_gain,
  # and the corresponding partition is generated. For subsequent levels, 
  # the gains are iteratively refined based on the previous level's partition, 
  # and the release_level parameter is used to control which changepoints are blocked from being selected.
  
  gains[[1]]=changepoint_gain
  if (release_level>1) gains[[1]][!mask]=0


  # The first partition is generated from the initial gains, and for each subsequent level, 
  # the gains are computed based on the previous level's partition. If the current level is below the 
  # release_level, blocked changepoints (those that do not meet the minimum distance requirement) are set to zero 
  # to prevent their selection. The final output is a list containing the partitions and changepoint gains for each level.
  partitions[[1]]=scoth:::get_partition_from_changepoint_gain(gains[[1]],x,cost_func,1,n+1,threshold)
  if (nb_levels>1) for (level in 2:nb_levels) {
    gains[[level]]=scoth:::iterate_changepoint_gain_from_partition(
                       partitions[[level-1]],changepoint_gain,cost_initial)
    if (level<release_level) {
      # NA marks already selected cuts; those are always preserved.
      blocked=!mask & !is.na(gains[[level]])
      gains[[level]][blocked]=0
    }
    partitions[[level]]=scoth:::get_partition_from_changepoint_gain(
                     gains[[level]],x,cost_func,1,n+1,threshold)
  }
  list(partitions=partitions,changepoint_gains=gains)
}

# The delayed_selection_grid function applies the delayed selection algorithm across a grid of thresholds and levels.
delayed_selection_grid = function(scoring,thresholds,nb_levels,cost_initial,cost_func,x,release_level) {
  output=list()
  for (threshold in thresholds) {
    raw=scoth_delayed_partitions(threshold,nb_levels,scoring$score,cost_initial,x,cost_func,release_level)
    output[[length(output)+1]]=scoth:::convert_partitions_to_data_frame(threshold,raw,scoring)
  }
  scoth:::pipeline_selection_single_post_process(output,scoring,nb_levels,cost_initial,0,x)
}
