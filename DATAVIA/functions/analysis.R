

library(readr)
library(readxl)
library(ggplot2)


# 1. DATASET UPLOAD & READING

read_dataset <- function(file_path) {
  
  extension <- tolower(tools::file_ext(file_path))
  
  if (extension == "csv") {
    
    df <- read_csv(
      file_path,
      show_col_types = FALSE
    )
    
  } else if (extension %in% c("xlsx", "xls")) {
    
    df <- read_excel(file_path)
    
  } else {
    
    stop("Unsupported file format.")
    
  }
  
  df <- as.data.frame(df)
  
  if (nrow(df) == 0 || ncol(df) == 0) {
    stop("The dataset is empty.")
  }
  
  if (anyDuplicated(names(df))) {
    stop("Duplicate column names detected.")
  }
  
  return(df)
}


# 2. DATA OVERVIEW

data_overview <- function(df) {
  
  data_types <- data.frame(
    Column = names(df),
    Data_Type = sapply(df, function(x) class(x)[1]),
    row.names = NULL
  )
  
  return(
    list(
      rows = nrow(df),
      columns = ncol(df),
      column_names = names(df),
      data_types = data_types,
      preview = head(df)
    )
  )
}


# 3. MISSING VALUES & DUPLICATES

missing_duplicates <- function(df) {
  
  missing_table <- data.frame(
    
    Column = names(df),
    
    Missing_Count = sapply(
      df,
      function(x) sum(is.na(x))
    ),
    
    Missing_Percentage = round(
      sapply(
        df,
        function(x) mean(is.na(x)) * 100
      ),
      2
    ),
    
    row.names = NULL
  )
  
  missing_table <- missing_table[
    order(-missing_table$Missing_Count),
    ,
    drop = FALSE
  ]
  
  duplicate_count <- sum(duplicated(df))
  
  duplicate_percentage <- mean(duplicated(df)) * 100
  
  return(
    list(
      missing = missing_table,
      total_missing = sum(is.na(df)),
      duplicate_count = duplicate_count,
      duplicate_percentage = round(duplicate_percentage, 2)
    )
  )
}


# 4. STATISTICAL SUMMARY

statistical_summary <- function(df) {
  
  numeric_df <- df[
    ,
    sapply(df, is.numeric),
    drop = FALSE
  ]
  
  if (ncol(numeric_df) == 0) {
    return(NULL)
  }
  
  result <- do.call(
    rbind,
    
    lapply(names(numeric_df), function(column) {
      
      x <- numeric_df[[column]]
      
      x <- x[is.finite(x)]
      
      if (length(x) == 0) {
        
        return(data.frame(
          Feature = column,
          Count = 0,
          Mean = NA_real_,
          Median = NA_real_,
          SD = NA_real_,
          Min = NA_real_,
          Max = NA_real_
        ))
        
      }
      
      data.frame(
        Feature = column,
        Count = length(x),
        Mean = mean(x),
        Median = median(x),
        SD = if (length(x) > 1) sd(x) else NA_real_,
        Min = min(x),
        Max = max(x)
      )
      
    })
  )
  
  return(result)
}


# 5. HISTOGRAMS

plot_histogram <- function(df, column, bins = 30) {
  
  if (!column %in% names(df)) {
    stop("Column not found.")
  }
  
  x <- df[[column]]
  
  if (!is.numeric(x)) {
    stop("Histogram requires a numerical column.")
  }
  
  plot_data <- data.frame(
    Value = x[is.finite(x)]
  )
  
  if (nrow(plot_data) == 0) {
    stop("No valid numerical values.")
  }
  
  p <- ggplot(plot_data, aes(x = Value)) +
    
    geom_histogram(
      bins = bins,
      fill = "#A8D83A",
      color = "white"
    ) +
    
    labs(
      title = paste("Distribution of", column),
      x = column,
      y = "Frequency"
    ) +
    
    theme_minimal()
  
  return(p)
}


# 6. CORRELATION

plot_correlation <- function(df) {
  
  numeric_df <- df[
    ,
    sapply(df, is.numeric),
    drop = FALSE
  ]
  
  numeric_df[] <- lapply(
    numeric_df,
    function(x) {
      x[!is.finite(x)] <- NA_real_
      x
    }
  )
  
  valid_columns <- sapply(
    numeric_df,
    function(x) {
      length(unique(x[!is.na(x)])) > 1
    }
  )
  
  numeric_df <- numeric_df[
    ,
    valid_columns,
    drop = FALSE
  ]
  
  if (ncol(numeric_df) < 2) {
    return(NULL)
  }
  
  correlation_matrix <- cor(
    numeric_df,
    use = "pairwise.complete.obs"
  )
  
  correlation_data <- as.data.frame(
    as.table(correlation_matrix)
  )
  
  names(correlation_data) <- c(
    "Variable1",
    "Variable2",
    "Correlation"
  )
  
  correlation_data <- correlation_data[
    is.finite(correlation_data$Correlation),
    ,
    drop = FALSE
  ]
  
  if (nrow(correlation_data) == 0) {
    return(NULL)
  }
  
  p <- ggplot(
    correlation_data,
    aes(
      x = Variable1,
      y = Variable2,
      fill = Correlation
    )
  ) +
    
    geom_tile(color = "white") +
    
    scale_fill_gradient2(
      low = "#E76F51",
      mid = "white",
      high = "#2A9D8F",
      midpoint = 0,
      limits = c(-1, 1)
    ) +
    
    labs(
      title = "Correlation Heatmap",
      x = NULL,
      y = NULL
    ) +
    
    theme_minimal()
  
  if (ncol(numeric_df) <= 20) {
    
    p <- p +
      geom_text(
        aes(label = round(Correlation, 2)),
        size = 3
      )
    
  }
  
  return(
    list(
      matrix = correlation_matrix,
      plot = p
    )
  )
}


# 7. DATA VISUALIZATION

plot_variable <- function(df, column, bins = 30) {
  
  if (!column %in% names(df)) {
    stop("Column not found.")
  }
  
  x <- df[[column]]
  
  if (is.numeric(x)) {
    
    return(
      plot_histogram(
        df,
        column,
        bins
      )
    )
    
  }
  
  plot_data <- data.frame(
    Category = as.character(x)
  )
  
  plot_data <- plot_data[
    !is.na(plot_data$Category),
    ,
    drop = FALSE
  ]
  
  plot_data <- as.data.frame(
    table(plot_data$Category)
  )
  
  names(plot_data) <- c(
    "Category",
    "Frequency"
  )
  
  plot_data <- plot_data[
    order(-plot_data$Frequency),
    ,
    drop = FALSE
  ]
  
  plot_data <- head(plot_data, 15)
  
  if (nrow(plot_data) == 0) {
    stop("No valid categorical values.")
  }
  
  p <- ggplot(
    plot_data,
    aes(
      x = reorder(Category, Frequency),
      y = Frequency
    )
  ) +
    
    geom_col(fill = "#A8D83A") +
    
    coord_flip() +
    
    labs(
      title = paste("Distribution of", column),
      x = column,
      y = "Frequency"
    ) +
    
    theme_minimal()
  
  return(p)
}


