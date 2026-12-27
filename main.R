source("config.R")
source("src/data_service.R")
source("src/model_service.R")
source("src/evaluation_service.R")
source("src/report_service.R")

main <- function() {
  data <- load_data(config$data_path)
  data <- prepare_data(data)
  
  sets <- split_data(
    data,
    config$train_ratio,
    config$seed
  )
  
  model1 <- create_model(
    sets$train,
    y ~ wiek + lojalnosc
  )
  
  model2 <- create_model(
    sets$train,
    y ~ wiek + lojalnosc + plec +
      zamieszkanie + stan.cywilny
  )
  
  print("Model 1:")
  print(summary(model1))
  
  print("Model 2:")
  print(summary(model2))
  
  comparison <- compare_models(model1, model2)
  
  print(comparison$likelihood_ratio_test)
  print(comparison$aic)
  
  best_model <- select_model(
    model1,
    model2,
    comparison,
    config$significance_level
  )
  
  print(summary(best_model))
  print(calculate_odds_ratios(best_model))
  
  probabilities <- predict_probabilities(
    best_model,
    sets$test
  )
  
  predicted <- predict_classes(
    probabilities,
    config$classification_threshold
  )
  
  roc_result <- calculate_roc(
    sets$test$y,
    probabilities
  )
  
  auc <- calculate_auc(roc_result)
  
  confusion_matrix <- calculate_confusion_matrix(
    sets$test$y,
    predicted
  )
  
  metrics <- calculate_metrics(confusion_matrix)
  
  print(confusion_matrix)
  print(metrics)
  print(paste("AUC:", auc))
  
  roc_plot <- plot_roc(
    roc_result,
    auc,
    metrics,
    config$classification_threshold
  )
  
  confusion_plot <- plot_confusion_matrix(
    confusion_matrix
  )
  
  save_plot(
    roc_plot,
    file.path(config$output_path, "plots/roc_curve.png")
  )
  
  save_plot(
    confusion_plot,
    file.path(config$output_path, "plots/confusion_matrix.png")
  )
  
  save_table(
    create_coefficients_table(model1),
    file.path(config$output_path, "tables/model_1_coefficients.csv")
  )
  
  save_table(
    create_coefficients_table(model2),
    file.path(config$output_path, "tables/model_2_coefficients.csv")
  )
  
  save_table(
    calculate_odds_ratios(model1),
    file.path(config$output_path, "tables/model_1_odds_ratios.csv")
  )
  
  save_table(
    calculate_odds_ratios(model2),
    file.path(config$output_path, "tables/model_2_odds_ratios.csv")
  )
  
  save_table(
    create_comparison_table(comparison),
    file.path(config$output_path, "tables/model_comparison.csv")
  )
  
  save_table(
    as.data.frame(comparison$likelihood_ratio_test),
    file.path(config$output_path, "tables/likelihood_ratio_test.csv")
  )
  
  save_table(
    create_confusion_table(confusion_matrix),
    file.path(config$output_path, "tables/confusion_matrix.csv")
  )
  
  save_table(
    create_metrics_table(metrics),
    file.path(config$output_path, "tables/classification_metrics.csv")
  )
  
  save_text_report(
    model1,
    model2,
    best_model,
    comparison,
    confusion_matrix,
    metrics,
    auc,
    config$classification_threshold,
    file.path(config$output_path, "report.txt")
  )
  
  print(roc_plot)
  print(confusion_plot)
}

main()
