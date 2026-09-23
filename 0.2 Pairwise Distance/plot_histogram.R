#!/home/public/PublicSoftware/Rscript

args <- commandArgs(trailingOnly = TRUE);
if (length(args) < 1){
  print ("Usage: histogram -i input [options]")
  print ("")
  print ("Required arguments:")
  print ("  -i input                Input file path")
  print ("")
  print ("Optional arguments (defaults in parentheses):")
  print ("  -c column_to_plot       Column name to plot (default: last column)")
  print ("  -b breaks               Number of breaks for histogram (default: 10)")
  print ("  -min min_value          Minimum value to include (default: no filtering)")
  print ("  -max max_value          Maximum value to include (default: no filtering)")
  print ("  -o output.pdf           Output PDF file name (default: input.pdf)")
  q();
}

library(dplyr)
library(tidyr)
library(stringr)
library(data.table)

# Parse command line arguments
input_file <- NULL
column_name <- NULL
breaks_num <- 10
min_value <- NULL
max_value <- NULL
output_file <- NULL

# Check if using flag format
if (args[1] == "-i") {
  i <- 1
  while (i <= length(args)) {
    if (args[i] == "-i") {
      input_file <- args[i+1]
      i <- i + 2
    } else if (args[i] == "-c") {
      column_name <- args[i+1]
      i <- i + 2
    } else if (args[i] == "-b") {
      breaks_num <- as.numeric(args[i+1])
      i <- i + 2
    } else if (args[i] == "-min") {
      min_value <- as.numeric(args[i+1])
      i <- i + 2
    } else if (args[i] == "-max") {
      max_value <- as.numeric(args[i+1])
      i <- i + 2
    } else if (args[i] == "-o") {
      output_file <- args[i+1]
      i <- i + 2
    } else {
      i <- i + 1
    }
  }
} else {
  input_file <- args[1]
  
  if (length(args) >= 2) {
    for (j in 2:length(args)) {
      if (args[j] == "-c" && j < length(args)) {
        column_name <- args[j+1]
      } else if (args[j] == "-b" && j < length(args)) {
        breaks_num <- as.numeric(args[j+1])
      } else if (args[j] == "-min" && j < length(args)) {
        min_value <- as.numeric(args[j+1])
      } else if (args[j] == "-max" && j < length(args)) {
        max_value <- as.numeric(args[j+1])
      } else if (args[j] == "-o" && j < length(args)) {
        output_file <- args[j+1]
      }
    }
  }
}

if (is.null(output_file)) {
  output_file <- paste0(input_file, ".pdf")
}

df <- fread(input_file, header = T, check.names = F)

if (is.null(column_name)) {
  plot_col <- df[[ncol(df)]]
  col_name <- names(df)[ncol(df)]
} else {
  if (column_name %in% names(df)) {
    plot_col <- df[[column_name]]
    col_name <- column_name
  } else {
    stop(paste("Column", column_name, "not found. Available columns:", 
               paste(names(df), collapse=", ")))
  }
}

if (!is.numeric(plot_col)) {
  stop(paste("Column", col_name, "contains non-numeric data and cannot be plotted"))
}

filtered_col <- plot_col

if (!is.null(min_value) || !is.null(max_value)) {
  filter_condition <- rep(TRUE, length(plot_col))
  
  if (!is.null(min_value)) {
    filter_condition <- filter_condition & (plot_col >= min_value)
  }
  
  if (!is.null(max_value)) {
    filter_condition <- filter_condition & (plot_col <= max_value)
  }
  
  filtered_col <- plot_col[filter_condition]
  
  if (length(filtered_col) == 0) {
    stop("No data left after filtering. Please check min and max values.")
  }
}

pdf(output_file, width = 10, height = 7)

par(mar = c(5, 4, 4, 2) + 0.1)

hist(filtered_col, breaks = breaks_num, 
     main = paste("Histogram of", col_name),
     xlab = col_name,
    col = "grey40",
     border = "black",
     probability = FALSE)

dev.off()
