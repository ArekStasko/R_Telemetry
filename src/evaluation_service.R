compare_models <- function(model1, model2) {
  # Test ilorazu wiarygodności dla modeli zagnieżdżonych.
  likelihood_ratio_test <- anova(model1, model2, test = "Chisq")

  list(
    likelihood_ratio_test = likelihood_ratio_test,
    p_value = likelihood_ratio_test[["Pr(>Chi)"]][2],
    aic = AIC(model1, model2)
  )
}

select_model <- function(comparison, alpha = 0.05) {
  if (is.na(comparison$p_value)) {
    stop("Nie udało się porównać modeli.")
  }

  # Test rozstrzyga, czy uzasadnione jest rozszerzenie modelu.
  if (comparison$p_value < alpha) 2L else 1L
}

calculate_roc <- function(actual, probabilities) {
  # Progi od największego do najmniejszego prawdopodobieństwa.
  indices <- order(probabilities, decreasing = TRUE)
  actual <- actual[indices]
  probabilities <- probabilities[indices]

  # Obserwacje z identycznym prawdopodobieństwem tworzą jeden próg.
  last_in_group <- !duplicated(probabilities, fromLast = TRUE)

  tpr <- c(0, cumsum(actual == 1)[last_in_group] / sum(actual == 1))
  fpr <- c(0, cumsum(actual == 0)[last_in_group] / sum(actual == 0))

  # Pole pod empiryczną krzywą ROC (metoda trapezów).
  auc <- sum(diff(fpr) * (head(tpr, -1) + tail(tpr, -1)) / 2)

  list(fpr = fpr, tpr = tpr, auc = auc)
}

calculate_confusion_matrix <- function(actual, predicted) {
  table(
    Actual = factor(actual, levels = c(0, 1)),
    Predicted = factor(predicted, levels = c(0, 1))
  )
}

calculate_metrics <- function(confusion_matrix) {
  tn <- confusion_matrix["0", "0"]
  fp <- confusion_matrix["0", "1"]
  fn <- confusion_matrix["1", "0"]
  tp <- confusion_matrix["1", "1"]

  list(
    npv = tn / (tn + fn),
    ppv = tp / (tp + fp),
    specificity = tn / (tn + fp),
    sensitivity = tp / (tp + fn),
    odds_ratio = (tp * tn) / (fp * fn),
    accuracy = (tp + tn) / sum(confusion_matrix)
  )
}
