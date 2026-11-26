# Fixed candidate suppression used in Delayed3's coarse levels.
thin_change_scores = function(scores, min_distance = 2L) {
  #檢查輸入是否有效
  stopifnot(all(is.finite(scores)), all(scores >= 0), min_distance >= 1)
  if (min_distance == 1 || length(scores) < 2) return(scores)

  # Initialize output vector and retained indices
  output = rep(0, length(scores))
  retained = integer(0)

  # Sort indices by descending score, breaking ties by original order
  for (i in order(-scores, seq_along(scores))) {
    # If the score is non-positive, 
    #we can stop early since all remaining scores are zero or negative.
    if (scores[i] <= 0) break
    if (!length(retained) || all(abs(retained-i) >= min_distance)) {
      output[i] = scores[i]
      retained = c(retained, i)
    }
  }
  output
}

