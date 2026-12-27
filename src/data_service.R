load_data <- function(path, sep = ";", dec = ",") {
  if (!file.exists(path)) {
    stop(paste("File does not exist:", path))
  }
  
  return(read.csv(
    file = path,
    sep = sep,
    dec = dec,
    header = TRUE,
    strip.white = TRUE,
    na.strings = c("", "NA")
  ))
}

validate_data <- function(data) {
  required_columns <- c(
    "y",
    "plec",
    "zamieszkanie",
    "stan.cywilny",
    "wiek",
    "lojalnosc"
  )
  
  missing_columns <- setdiff(
    required_columns,
    names(data)
  )
  
  if (length(missing_columns) > 0) {
    stop(paste(
      "Missing columns:",
      paste(missing_columns, collapse = ", ")
    ))
  }
  
  if (nrow(data) == 0) {
    stop("Dataset is empty.")
  }
  
  if (anyNA(data[required_columns])) {
    stop("Dataset contains missing values.")
  }
  
  if (!all(data$y %in% c(0, 1))) {
    stop("Column y must contain only 0 or 1.")
  }
  
  if (!all(data$plec %in% c("K", "M"))) {
    stop("Invalid gender values.")
  }
  
  if (!all(data$zamieszkanie %in% c("Miasto", "Wies"))) {
    stop("Invalid residence values.")
  }
  
  if (!all(data$stan.cywilny %in% c("C", "S", "O"))) {
    stop("Invalid marital status values.")
  }
  
  if (!is.numeric(data$wiek) ||
      !is.numeric(data$lojalnosc)) {
    stop("Age and loyalty must be numeric.")
  }
  
  return(invisible(TRUE))
}

prepare_data <- function(data) {
  validate_data(data)
  
  data$y <- as.integer(data$y)
  
  data$plec <- factor(
    data$plec,
    levels = c("K", "M")
  )
  
  data$zamieszkanie <- factor(
    data$zamieszkanie,
    levels = c("Wies", "Miasto")
  )
  
  data$stan.cywilny <- factor(
    data$stan.cywilny,
    levels = c("C", "S", "O")
  )
  
  data$wiek <- as.numeric(data$wiek)
  data$lojalnosc <- as.numeric(data$lojalnosc)
  
  return(data)
}

split_data <- function(data, train_ratio = 0.8, seed = 42) {
  if (train_ratio <= 0 || train_ratio >= 1) {
    stop("Train ratio must be between 0 and 1.")
  }
  
  set.seed(seed)
  
  positive <- which(data$y == 1)
  negative <- which(data$y == 0)
  
  if (length(positive) < 2 || length(negative) < 2) {
    stop("Insufficient observations in each class.")
  }
  
  sample_indices <- function(indices) {
    n <- length(indices)
    
    size <- max(
      1,
      min(n - 1, floor(n * train_ratio))
    )
    
    return(indices[sample.int(n, size)])
  }
  
  train_indices <- c(
    sample_indices(positive),
    sample_indices(negative)
  )
  
  train_indices <- sort(train_indices)
  
  return(list(
    train = data[train_indices, ],
    test = data[-train_indices, ]
  ))
}