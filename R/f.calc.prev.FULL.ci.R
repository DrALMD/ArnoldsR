#Function to calculate the prevalence of iron inadequacy with Beaton's Full Probability Approach
#Using the full requirement distribution from EFSA
#Using SPADE habitual intake data with 1 age category and 200 bootstraps
#Result: prevalence of inadequacy with 95% CI

f.calc.prev.FULL.ci <- function(data_array, final_df_name = "result", 
                                    prevalence_array_name = "prevalence_array", 
                                    probability_array_name = "probability_array") {
  
  # Switch rows and columns within each matrix
  matrix_data <- lapply(seq(dim(data_array)[2]), function(i) t(data_array[,,i]))
  
  # Combine the transformed matrices into a new array
  transformed_array <- array(data = unlist(matrix_data),
                             dim = c(dim(data_array)[2], 1, dim(data_array)[3]),
                             dimnames = list(names(data_array)[2], NULL, names(data_array)[3]))
  
  # Extract the original row and column names from the 'data_array'
  original_row_names <- rownames(data_array)
  original_col_names <- colnames(data_array)
  
  # Set the row and column names for the 'transformed_array' using the original names
  colnames(transformed_array) <- original_row_names
  rownames(transformed_array) <- original_col_names
  
  # Let's first extract the names of the rows in your array
  row_names <- rownames(transformed_array)
  
  # Extract the indices of the rows that start with "P" followed by numbers 1 to 99
  index.p <- match(paste0("P", 1:99), row_names) 
  
  # Extract the indices of the rows that are "P0.25" and "P99.75"
  index.p.extra <- match(paste0("P", c(0.25, 99.75)), row_names, nomatch = 0)
  index.p.extra <- index.p.extra[index.p.extra > 0]
  if (length(index.p.extra) > 0)
    index.p <- c(index.p, index.p.extra)
  
  # Use the indices to extract the desired rows from the original array
  filtered_array <- transformed_array[index.p, , ]
  
  # Find the index of the "P0.25" row
  index_p0.25 <- which(grepl("^P0.25$", rownames(filtered_array)))
  
  if (length(index_p0.25) > 0) {
    # Create a new matrix with "P0.25" at the first row and the rest of the rows shifted one position below
    new_filtered_array <- rbind(filtered_array[index_p0.25, ], filtered_array[-index_p0.25, ])
    
    # Update the row names to reflect the new order
    rownames(new_filtered_array) <- c("P0.25", rownames(new_filtered_array)[-1])
    
    # Update the 'filtered_array' with the new matrix
    filtered_array <- new_filtered_array
  }
  
  #kolomnamen veranderen in HI_puntschatting of HI_nrbootstrap
  new_column_names <- c("HI", paste0("HI_boot", 1:(dim(filtered_array)[2] - 1)))
  
  # Update the column names in the 'filtered_array'
  colnames(filtered_array) <- new_column_names
  
  # Define the function calculateprob
  calculateprob <- function(x) {
    ifelse(x <= 25.228375541, approx(EFSA_requirement$iron_req, EFSA_requirement$probability, xout = x)$y, 0)
  }
  
  # Apply calculateprob to all columns and create probability_array
  probability_array <- apply(filtered_array, 2, calculateprob)
  
  # Set the column names for the probability_array
  colnames(probability_array) <- c("prob", paste0("prob_boot", 1:(ncol(probability_array) - 1)))
  
  ## Divide the probability by to if percentile is 0.25 or 99.75
  # first create a copy
  probability_array_half <- probability_array
  # then select the rows
  row_p025 <- which(rownames(probability_array_half) == "P0.25")
  row_p9975 <- which(rownames(probability_array_half) == "P99.75")
  # divide by 2
  probability_array_half[c(row_p025, row_p9975), ] <- probability_array_half[c(row_p025, row_p9975), ]/2
  
  # Calculate the prevalence_array
  prevalence_array <- matrix(0, nrow = 1, ncol = ncol(probability_array_half))
  for (i in 1:ncol(probability_array_half)) {
#    col_sum <- sum(probability_array_half[, i])
    prevalence_array[1, i] <- sum(probability_array_half[, i])
  }

  # Set the column names for the prevalence_array
  names(prevalence_array) <- c("prev", paste0("prev_boot", 1:(ncol(prevalence_array) - 1)))
  
  # Calculate the 95% confidence interval for the point estimate
  point_estimate <- prevalence_array[1, 1]
  bootstrapped_samples <- prevalence_array[1, -1]
  # conf_interval <- quantile(bootstrapped_samples, probs = c(0.025, 0.975))
  conf_interval <- 
			c(mean(bootstrapped_samples) - qnorm(0.975) * sd(bootstrapped_samples),
				mean(bootstrapped_samples) + qnorm(0.975)* sd(bootstrapped_samples))
  
  # Create the final data frame with prevalence, LB, and UB
  final_df <- data.frame(
    prevalence = point_estimate,
    LB = conf_interval[1],
    UB = conf_interval[2]
  )
  
  # Assign the resulting data frames to the provided names
  assign(final_df_name, final_df, envir = .GlobalEnv)
  assign(prevalence_array_name, prevalence_array, envir = .GlobalEnv)
  assign(probability_array_name, probability_array, envir = .GlobalEnv)
  
  # Return the final data frame
  return(final_df)
}
         