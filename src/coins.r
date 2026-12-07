library(dplyr)

coins_set <- c(rep(+1, 10), rep(-1, 16))


gen_groups <- function(set, n = 0) {
  if (n > 0) {
    idx <- sample(1:length(set), size = n)
  } else {
    idx <- sample(
      1:length(set),
      size = runif(n = 1, min = 1, max = length(set))
    )
  }
  v1 <- set[idx]
  v2 <- set[-idx]
  return(list(v1, v2))
}

coins_win <- function(v1, v2) {
  t_v1 <- table(as.factor(v1))
  t_v2 <- table(as.factor(v2))

  return(all(t_v1["1"] == t_v2["1"]))
}

random_flip <- function(v, n) {
  if (n > length(v)) {
    stop("To much coins to flip !")
  }

  idx <- sample(length(v), n)
  v[idx] <- -v[idx]
  return(v)
}

is_success_one_randil_trial <- function(set, n = 0, k, p) {
  grps <- gen_groups(set, n)

  grps[[1]] <- random_flip(grps[[1]], p)
  grps[[2]] <- random_flip(grps[[2]], k)

  return(grps)
}
