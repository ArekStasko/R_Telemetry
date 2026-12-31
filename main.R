source("src/data_service.R", encoding = "UTF-8")
source("src/model_service.R", encoding = "UTF-8")
source("src/evaluation_service.R", encoding = "UTF-8")
source("src/report_service.R", encoding = "UTF-8")

main <- function(data_path = "dane_D.csv") {
  data <- prepare_data(load_data(data_path))
  sets <- split_data(data, train_ratio = 0.8, seed = 42)

  model1 <- create_model(
    sets$train,
    y ~ wiek + lojalnosc
  )

  model2 <- create_model(
    sets$train,
    y ~ wiek + lojalnosc + plec + zamieszkanie +
      stan.cywilny + uzytkowanie
  )

  alpha <- 0.05
  comparison <- compare_models(model1, model2)
  selection <- select_model(comparison, alpha)
  best_model <- if (selection == 2L) model2 else model1

  threshold <- 0.5
  probabilities <- predict_probabilities(best_model, sets$test)
  predicted <- predict_classes(probabilities, threshold)
  roc_result <- calculate_roc(sets$test$y, probabilities)
  confusion_matrix <- calculate_confusion_matrix(sets$test$y, predicted)
  metrics <- calculate_metrics(confusion_matrix)

  save_roc_plot(
    roc_result, metrics, threshold,
    "output/plots/roc_curve.png"
  )

  save_text_report(
    data_path, sets, model1, model2, comparison, selection,
    alpha, threshold, roc_result, confusion_matrix, metrics,
    "output/report.txt"
  )
}

args <- commandArgs(trailingOnly = TRUE)
main(if (length(args) > 0) args[1] else "dane_D.csv")
