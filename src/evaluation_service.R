compare_models <- function(model1, model2) {
  likelihood_ratio_test <- anova(
    model1,
    model2,
    test = "Chisq"
  )
  
  p_value <- likelihood_ratio_test[["Pr(>Chi)"]][2]
  
  return(list(
    likelihood_ratio_test = likelihood_ratio_test,
    p_value = p_value,
    aic = AIC(model1, model2)
  ))
}

select_model <- function(
    model1,
    model2,
    comparison,
    alpha = 0.05
) {
  if (is.na(comparison$p_value)) {
    stop("Model comparison failed.")
  }
  
  if (comparison$p_value < alpha) {
    return(model2)
  }
  
  return(model1)
}

calculate_odds_ratios <- function(model) {
  coefficients <- coef(model)
  
  return(data.frame(
    variable = names(coefficients),
    coefficient = unname(coefficients),
    odds_ratio = unname(exp(coefficients))
  ))
}

calculate_aic <- function(model) {}

calculate_roc <- function(actual, probabilities) {
  return(pROC::roc(
    response = actual,
    predictor = probabilities,
    levels = c(0, 1),
    direction = "<",
    quiet = TRUE
  ))
}

calculate_auc <- function(roc_result) {
  return(as.numeric(pROC::auc(roc_result)))
}

calculate_confusion_matrix <- function(actual, predicted) {
  return(table(
    Actual = factor(actual, levels = c(0, 1)),
    Predicted = factor(predicted, levels = c(0, 1))
  ))
}

calculate_metrics <- function(confusion_matrix) {
  tn <- confusion_matrix["0", "0"]
  fp <- confusion_matrix["0", "1"]
  fn <- confusion_matrix["1", "0"]
  tp <- confusion_matrix["1", "1"]
  
  npv <- tn / (tn + fn)
  ppv <- tp / (tp + fp)
  
  specificity <- tn / (tn + fp)
  sensitivity <- tp / (tp + fn)
  
  odds_ratio <- (tp * tn) / (fp * fn)
  
  accuracy <- (tp + tn) / (tp + tn + fp + fn)
  
  return(list(
    npv = npv,
    ppv = ppv,
    specificity = specificity,
    sensitivity = sensitivity,
    odds_ratio = odds_ratio,
    accuracy = accuracy
  ))
}