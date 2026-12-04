return_combinations_of_filters = function(filters){
    filter_names <- names(filters)
    combinations <- list(character(0))
    for (k in seq_along(filter_names)) {
    
      combinations <- c(
        combinations,
        combn(filter_names, k, simplify = FALSE)
      )
    }
    return (combinations)
    }

# 2. Define the logistic regression separation test

check_separation <- function(data, initial_model, contrasts) {

  model <- tryCatch({

    stats::glm(
      formula=initial_model,
      data = data,
      family = stats::binomial(link = "logit"),
      contrasts = contrasts,
      method = detectseparation::detect_separation
    )

  }, error = function(e) {
    message("Separation test error: ", e$message)
    return(NULL)
  })

  if (is.null(model)) return(NA)

  # TRUE = separation detected
  # FALSE = no separation detected

  any(is.infinite(coef(model)))
}

# 3. Generate all possible combinations of filters

return_combinations_of_filters = function(filters){
    filter_names <- names(filters)
    combinations <- list(character(0))
    for (k in seq_along(filter_names)) {
    
      combinations <- c(
        combinations,
        combn(filter_names, k, simplify = FALSE)
      )
    }
    return (combinations)
    }

# 4. Test every combination

loop_thru_combinations = function(combinations, filters, df_original, contrasts){
    results <- list()
    keep_masks <- list()
    
    for (i in seq_along(combinations)) {    
      selected_filters <- combinations[[i]]
        
      # Start with all observations retained    
      keep <- rep(TRUE, nrow(df_original))
    
      # Apply the selected filters    
      for (f in selected_filters) {
          keep <- keep & filters[[f]](df_original)    
      }
    
      # Create the filtered dataset    
      df_test <- df_original[keep, , drop = FALSE]
    
      # Check separation    
      separation <- check_separation(df_test, initial_model, contrasts)
    
      # Store results    
      results[[i]] <- data.frame(
        filters = if (length(selected_filters) == 0) {
          "None"
        } else {
          paste(selected_filters, collapse = " + ")
        },    
        n_filters = length(selected_filters),    
        n_removed = sum(!keep),    
        n_remaining = sum(keep),    
        separation = separation    
      )
    
      keep_masks[[i]] <- keep
    
    }
    
    results_df <- dplyr::bind_rows(results)
    
    # Keep combinations where separation has disappeared
    
    successful <- results_df |>
      dplyr::filter(!is.na(separation), separation == FALSE) |>
      dplyr::arrange(n_removed, n_filters)
    
    # Display the best solutions
    return (successful)
}