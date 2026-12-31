load_data <- function(path) {
  if (!file.exists(path)) {
    stop("Nie znaleziono pliku: ", path)
  }

  read.csv(
    file = path,
    sep = ";",
    dec = ",",
    header = TRUE,
    strip.white = TRUE,
    na.strings = c("", "NA")
  )
}

prepare_data <- function(data) {
  required <- c(
    "y", "wiek", "lojalnosc", "plec", "zamieszkanie",
    "stan.cywilny", "uzytkowanie"
  )

  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    stop("Brak kolumn: ", paste(missing, collapse = ", "))
  }

  data <- data[required]

  if (nrow(data) == 0 || anyNA(data)) {
    stop("Dane są puste lub zawierają brakujące wartości.")
  }

  if (!all(data$y %in% c(0, 1))) {
    stop("Zmienna y musi mieć wartości 0 lub 1.")
  }

  if (!is.numeric(data$wiek) || !is.numeric(data$lojalnosc) ||
      !all(is.finite(data$wiek)) || !all(is.finite(data$lojalnosc))) {
    stop("Wiek i lojalność muszą być liczbami skończonymi.")
  }

  # Pierwszy poziom każdego czynnika jest kategorią referencyjną.
  data$y <- as.integer(data$y)
  data$plec <- factor(data$plec, levels = c("K", "M"))
  data$zamieszkanie <- factor(data$zamieszkanie, levels = c("Wies", "Miasto"))
  data$stan.cywilny <- factor(data$stan.cywilny, levels = c("C", "S", "O"))
  data$uzytkowanie <- factor(data$uzytkowanie, levels = c("Pryw", "Sluzb"))

  if (anyNA(data)) {
    stop("Nieprawidłowa wartość zmiennej jakościowej.")
  }

  data
}

split_data <- function(data, train_ratio = 0.8, seed = 42) {
  if (train_ratio <= 0 || train_ratio >= 1) {
    stop("Proporcja zbioru uczącego musi być między 0 i 1.")
  }

  set.seed(seed, kind = "Mersenne-Twister", sample.kind = "Rejection")

  # Losowanie osobno w każdej klasie y zachowuje proporcje klas.
  sample_indices <- function(indices) {
    n <- length(indices)
    if (n < 2) stop("Za mało obserwacji w jednej z klas y.")

    size <- max(1, min(n - 1, floor(n * train_ratio)))
    indices[sample.int(n, size)]
  }

  train_indices <- sort(c(
    sample_indices(which(data$y == 1)),
    sample_indices(which(data$y == 0))
  ))

  list(
    train = data[train_indices, , drop = FALSE],
    test = data[-train_indices, , drop = FALSE]
  )
}
