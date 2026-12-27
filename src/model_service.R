create_model <- function(data, formula) {
  model <- glm(
    formula = formula,
    data = data,
    family = binomial(link = "logit"),
    na.action = na.fail
  )
  
  return(model)
}

predict_probabilities <- function(model, data) {
  return(predict(
    object = model,
    newdata = data,
    type = "response"
  ))
}

predict_classes <- function(probabilities, threshold = 0.5) {
  if (threshold < 0 || threshold > 1) {
    stop("Invalid classification threshold.")
  }
  
  return(ifelse(
    probabilities >= threshold,
    1L,
    0L
  ))
}