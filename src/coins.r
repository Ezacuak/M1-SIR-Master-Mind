library(dplyr)

set.seed(42)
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
  # t_v1 <- table(as.factor(v1))
  # t_v2 <- table(as.factor(v2))
  n_1_v1 <- sum(v1 == 1)
  n_1_v2 <- sum(v2 == 1)

  return(n_1_v1 == n_1_v2)
}

random_flip <- function(v, n) {
  if (n > length(v)) {
    stop("To much coins to flip !")
  }

  idx <- sample(length(v), n)
  v[idx] <- -v[idx]
  return(v)
}

is_success_one_random_trial <- function(set, n = 0, p, k) {
  grps <- gen_groups(set, n)

  grps[[1]] <- random_flip(grps[[1]], p)
  grps[[2]] <- random_flip(grps[[2]], k)

  return(grps)
}

brut_force <- function(set) {
  winning_combination <- list()
  for (i in seq_along(set)) {
    for (j in seq_len(i)) {
      for (k in seq_len(length(set) - i)) {
        grps <- is_success_one_random_trial(set, i, j, k)
        if (coins_win(grps[[1]], grps[[2]])) {
          # cat(
          #   "Win with following combination: n =",
          #   i,
          #   "p =",
          #   j,
          #   "k =",
          #   k,
          #   "\n"
          # )
          winning_combination[[length(winning_combination) + 1]] <- c(
            n = i,
            p = j,
            k = k
          )
        }
      }
    }
  }
  winning_combination
}
y <- brut_force(coins_set)


brut_force_x10 <- function(set, n_trials = 10) {
  df_win <- as.data.frame(do.call(rbind, brut_force(set)))

  df_win$win <- mapply(
    function(n, p, k) {
      sum(replicate(n_trials, {
        grps <- is_success_one_random_trial(set, n, p, k)
        coins_win(grps[[1]], grps[[2]])
      }))
    },
    df_win$n,
    df_win$p,
    df_win$k
  )

  df_win
}

win_10 <- brut_force_x10(coins_set)
