file_name <- "akinator_database.csv"

if (!file.exists(file_name)) {
  stop("CRITICAL ERROR: 'akinator_database.csv' not found. Check your working directory using getwd().")
}

db <- read.csv(file_name, stringsAsFactors = FALSE)

db <- as.data.frame(lapply(db, trimws), stringsAsFactors = FALSE)


play_bayesian_akinator <- function(db) {
  cat("\n*** Welcome to the Probabilistic Akinator! ***\n")
  cat(sprintf("Database loaded: %d characters and %d traits.\n", nrow(db), ncol(db) - 1))
  
  num_chars <- nrow(db)
  questions <- colnames(db)[-1] 
  
  probabilities <- rep(1 / num_chars, num_chars)
  names(probabilities) <- db$Name
  
  prob_correct <- 0.90 
  prob_incorrect <- 0.10
  confidence_threshold <- 0.85 
  
  for (q in questions) {
    if (max(probabilities) >= confidence_threshold) break
    
    clean_q <- gsub("_", " ", q)
    cat(sprintf("\nDoes your character have this trait: %s? (Yes/No): ", clean_q))
    
    user_answer <- tools::toTitleCase(tolower(trimws(readline())))
    
    if (!user_answer %in% c("Yes", "No")) {
      cat("Invalid input. Please type 'Yes' or 'No'. Skipping question...\n")
      next
    }
    
    for (i in 1:num_chars) {
      actual_trait <- tools::toTitleCase(tolower(db[[q]][i]))
      
      if (user_answer == actual_trait) {
        likelihood <- prob_correct 
      } else {
        likelihood <- prob_incorrect 
      }
      
      probabilities[i] <- probabilities[i] * likelihood
    }
    
    probabilities <- probabilities / sum(probabilities)
    
    cat("  [System] Current Top Guesses:\n")
    top_guesses <- head(sort(probabilities, decreasing = TRUE), 3)
    print(round(top_guesses * 100, 1)) 
  }
  
  best_guess <- names(which.max(probabilities))
  confidence <- max(probabilities) * 100
  
  cat("\n=================================\n")
  if (confidence >= confidence_threshold * 100) {
    cat(sprintf("I am %.1f%% confident you are thinking of: %s!\n", confidence, best_guess))
  } else {
    cat(sprintf("I ran out of questions. My best guess is %s (%.1f%% confidence).\n", best_guess, confidence))
  }
}

play_bayesian_akinator(db)