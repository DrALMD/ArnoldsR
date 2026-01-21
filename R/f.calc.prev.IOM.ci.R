f.calc.prev.IOM.ci <- function(data_array, final_df_name = "result", prevalence_array_name = "prevalence_array", probability_array_name = "probability_array")
  {
  # Switch rows and columns within each matrix
  matrix_data <- lapply(seq(dim(data_array)[2]), function(i) t(data_array[,,i]))
  
  # Combine the transformed matrices into a new array
  transformed_array <- array(data = unlist(matrix_data),
                      dim = c(dim(data_array)[2], 1, dim(data_array)[3]),
                      dimnames = list(names(data_array)[2], NULL, names(data_array)[3]))
  
  # Extract the original row and column names from the 'data_array'
  original_row_names <- rownames(data_array)
  original_col_names <- colnames(data_array)
  
  # Set the row and column names for the 'data_array' using the original names
  colnames(transformed_array) <- original_row_names
  rownames(transformed_array) <- original_col_names
  
  # Let's first extract the names of the rows in the array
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
  
  # Update the column names in the 'filtered_array'
  new_column_names <- c("HI", paste0("HI_boot", 1:200))
  colnames(filtered_array) <- new_column_names
  
  # Calculate the probability array using the provided function
  # Based on table I-7 from: 'Institute of Medicine Panel on Micronutrients, 
  # Dietary Reference Intakes for Vitamin A, Vitamin K, Arsenic, Boron, Chromium, 
  # Copper, Iodine, Iron, Manganese, Molybdenum, Nickel, Silicon, Vanadium, and 
  # Zinc. 2001, Washington (DC): National Academies Press (US).'
  calculateprobIOM <- function(x) {
    x <- as.numeric(x)
    # Perform the IOM probability calculations
    x[x < 4.18] <- 1
    x[x >= 4.18 & x < 4.64] <- 0.96
    x[x >= 4.64 & x < 5.20] <- 0.93
    x[x >= 5.20 & x < 5.95] <- 0.85
    x[x >= 5.95 & x < 6.56] <- 0.75
    x[x >= 6.56 & x < 7.14] <- 0.65
    x[x >= 7.14 & x < 7.74] <- 0.55
    x[x >= 7.74 & x < 8.40] <- 0.45
    x[x >= 8.40 & x < 9.22] <- 0.35
    x[x >= 9.22 & x < 10.37] <- 0.25
    x[x >= 10.37 & x < 12.50] <- 0.15
    x[x >= 12.50 & x < 14.86] <- 0.08
    x[x >= 14.86 & x < 17.51] <- 0.04
    x[x >= 17.51] <- 0
    return(x)
  }
  
  probability_array <- apply(filtered_array, 2, calculateprobIOM)
  
  # Set the column names for the probability_array
  colnames(probability_array) <- c("prob", paste0("prob_boot", 1:(ncol(probability_array) - 1)))
  
  ## Divide the probability by to if percentile is 0.25 or 99.75
  # first create a copy
  probability_array_half <- probability_array
  # Select the first and last rows (=P0.25 en P99.75)
  row_first <- 1
  row_last <- nrow(probability_array_half)
  # Divide by 2
  probability_array_half[c(row_first, row_last), ] <- probability_array_half[c(row_first, row_last), ] / 2
  
  # Calculate the prevalence_array
  prevalence_array <- matrix(0, nrow = 1, ncol = ncol(probability_array_half))
  for (i in 1:ncol(probability_array_half)) {
    col_sum <- sum(probability_array_half[, i])
  prevalence_array[1, i] <- col_sum
  }
  
  # Set the column names for the prevalence_array
  colnames(prevalence_array) <- c("prev", paste0("prev_boot", 1:(ncol(prevalence_array) - 1)))
  
  # Calculate the 95% confidence interval for the point estimate
  point_estimate <- prevalence_array[1, 1]
  bootstrapped_samples <- prevalence_array[1, -1]
  #conf_interval <- quantile(bootstrapped_samples, probs = c(0.025, 0.975))
		conf_interval <- 
			c(mean(bootstrapped_samples) - 1.96 * sd(bootstrapped_samples),
				mean(bootstrapped_samples) + 1.96 * sd(bootstrapped_samples))
  
  # Create the final data frame with prevalence, LB, and UB
  final_df <- data.frame(
    prevalence = point_estimate,
    LB = conf_interval[1],
    UB = conf_interval[2]
  )
  
  # Assign the resulting data frames to the provided names
  assign(final_df_name, final_df, envir = .GlobalEnv)
  assign(prevalence_array_name, prevalence_array, envir = .GlobalEnv)
  assign(probability_array_name, probability_array_half, envir = .GlobalEnv)
  
  # Return the final data frame
  return(final_df)
}
