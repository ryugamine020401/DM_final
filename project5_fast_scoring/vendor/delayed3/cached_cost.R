# Pure interval memoization for a single bound series. No cost approximation.


cache_segment_cost = function(x, cost) {

  # The cost function is expected to have the signature cost(x, s, e) where x is the series and s and e are the start and end indices of the segment. The returned function will cache the results of cost for each unique (s, e) pair.
  force(cost)
  original = x
  cache = new.env(hash = TRUE, parent = emptyenv())

  # The returned function takes the same arguments as the original cost function, but it checks if the result for the given (s, e) pair is already cached. If it is, it returns the cached value; otherwise, it computes the cost, caches it, and then returns it.
  function(x, s = 1, e = if (is.data.frame(x)) nrow(x)+1 else length(x)+1) {
    stopifnot(identical(x, original))
    key = paste(s, e, sep = ":")
    if (exists(key, envir = cache, inherits = FALSE)) return(cache[[key]])
    value = cost(x, s, e)
    cache[[key]] = value
    value
  }
}
