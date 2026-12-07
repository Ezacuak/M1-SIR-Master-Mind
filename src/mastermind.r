## SIR Mastermind
library(tidyverse)

pawns <- c(a = "red", b = "blue", c = "yellow", d = "white", e = "green")

set.seed(42)

clear_console <- function() {
  cat("\033[2J\033[H") # ANSI clear: works in terminals; RStudio console needs cat("\014")
}

draw_pawns <- function(n = 5) {
  sample(rep(pawns, 3), n)
}

is_valid_guess <- function(guess) {
  return(
    length(guess) == 5 &&
      all(unique(guess) %in% names(pawns)) &&
      all(table(guess) <= 3)
  )
}

check_guess <- function(guess, secret) {
  if (!is_valid_guess(guess)) {
    print("Your entry is not valid.")
    return(TRUE)
  }

  n_correct <- table(factor((secret == guess), levels = c(T, F)))["TRUE"]
  if (n_correct[[1]] == 5) {
    print("Well done, You win !!")
    return(FALSE)
  } else {
    cat("Your score is", n_correct, "\n")
    return(TRUE)
  }
}

play_bot_turn <- function(secret) {
  guess <- names(draw_pawns())
  cat("Secret:", secret, "\n")
  cat("Bot guess:", guess, "\n")
  check_guess(guess, secret)
}

play_guesser <- function() {
  secret <- names(draw_pawns())
  keep_playing <- TRUE
  while (keep_playing) {
    guess <- str_split_1(readline("Enter your proposal:"), pattern = "")
    clear_console()
    cat("Your guess:", guess, "\n")
    keep_playing <- check_guess(guess, secret)
  }
}


play_master <- function() {
  secret <- str_split_1(
    readline("Enter your master sequence:"),
    pattern = ""
  )
  keep_playing <- TRUE
  step <- 1

  while (keep_playing) {
    clear_console()
    cat("step", step, "\n\n")
    keep_playing <- play_bot_turn(secret)
    step <- step + 1
    # Sys.sleep(0.2)
  }
}


main <- function() {
  repeat {
    clear_console()
    cat("=== Mastermind ===\n",
        "1. Guess the secret\n",
        "2. Be the master (the bot guesses)\n",
        "q. Quit\n", sep = "")
    choice <- readline("Your choice: ")
    if (choice == "q") break
    if (choice == "1") play_guesser()
    if (choice == "2") play_master()
    if (choice %in% c("1", "2")) readline("Press Enter to return to the menu...")
  }
}

main()
