create_model <- function(data, formula) {
  glm(
    formula = formula,
    data = data,
    family = binomial(link = "logit"),
    na.action = na.fail
  )
}

predict_probabilities <- function(model, data) {
  predict(model, newdata = data, type = "response")
}

predict_classes <- function(probabilities, threshold = 0.5) {
  as.integer(probabilities >= threshold)
}
