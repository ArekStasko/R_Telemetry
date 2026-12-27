plot_roc <- function(roc_result, auc, metrics, threshold) {
  roc_data <- data.frame(
    false_positive_rate = 1 - roc_result$specificities,
    true_positive_rate = roc_result$sensitivities
  )
  
  plot <- ggplot2::ggplot(
    roc_data,
    ggplot2::aes(
      x = false_positive_rate,
      y = true_positive_rate
    )
  ) +
    ggplot2::geom_path(
      color = "steelblue",
      linewidth = 1.2
    ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      color = "gray"
    ) +
    ggplot2::annotate(
      "point",
      x = 1 - metrics$specificity,
      y = metrics$sensitivity,
      color = "red",
      size = 3
    ) +
    ggplot2::labs(
      title = "Krzywa ROC",
      subtitle = sprintf(
        "AUC = %.3f | Punkt odcięcia = %.2f",
        auc,
        threshold
      ),
      x = "1 - Specyficzność",
      y = "Czułość"
    ) +
    ggplot2::coord_equal(
      xlim = c(0, 1),
      ylim = c(0, 1)
    ) +
    ggplot2::theme_minimal()
  
  return(plot)
}

plot_confusion_matrix <- function(confusion_matrix) {
  data <- as.data.frame(confusion_matrix)
  
  data$correct <- data$Actual == data$Predicted
  
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = Predicted,
      y = Actual,
      fill = correct
    )
  ) +
    ggplot2::geom_tile(
      color = "white",
      linewidth = 1
    ) +
    ggplot2::geom_text(
      ggplot2::aes(label = Freq),
      size = 10
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        "TRUE" = "#A5D6A7",
        "FALSE" = "#EF9A9A"
      ),
      guide = "none"
    ) +
    ggplot2::scale_y_discrete(
      limits = c("1", "0")
    ) +
    ggplot2::labs(
      title = "Macierz pomyłek",
      x = "Prognozowana klasa",
      y = "Rzeczywista klasa"
    ) +
    ggplot2::coord_equal() +
    ggplot2::theme_minimal()
  
  return(plot)
}

create_coefficients_table <- function(model) {
  coefficients <- summary(model)$coefficients
  
  return(data.frame(
    variable = rownames(coefficients),
    coefficients,
    row.names = NULL,
    check.names = FALSE
  ))
}

create_metrics_table <- function(metrics) {
  result <- data.frame(
    metric = names(metrics),
    value = unlist(metrics, use.names = FALSE)
  )
  
  percentage_metrics <- c(
    "npv",
    "ppv",
    "specificity",
    "sensitivity",
    "accuracy"
  )
  
  result$percentage <- ifelse(
    result$metric %in% percentage_metrics,
    result$value * 100,
    NA_real_
  )
  
  return(result)
}

create_confusion_table <- function(confusion_matrix) {
  return(data.frame(
    actual = c(0, 1),
    predicted_0 = as.numeric(
      confusion_matrix[, "0"]
    ),
    predicted_1 = as.numeric(
      confusion_matrix[, "1"]
    )
  ))
}

create_comparison_table <- function(comparison) {
  return(data.frame(
    model = rownames(comparison$aic),
    comparison$aic,
    row.names = NULL
  ))
}

save_text_report <- function(
    model1,
    model2,
    best_model,
    comparison,
    confusion_matrix,
    metrics,
    auc,
    threshold,
    path
) {
  content <- capture.output({
    cat("=== RAPORT ANALIZY STATYSTYCZNEJ ===\n\n")
    
    cat("=== MODEL 1 ===\n")
    print(summary(model1))
    
    cat("\n=== MODEL 2 ===\n")
    print(summary(model2))
    
    cat("\n=== TEST ILORAZU WIARYGODNOSCI ===\n")
    print(comparison$likelihood_ratio_test)
    
    cat("\n=== POROWNANIE AIC ===\n")
    print(comparison$aic)
    
    cat("\n=== WYBRANY MODEL ===\n")
    print(formula(best_model))
    
    cat("\n=== KONFIGURACJA KLASYFIKACJI ===\n")
    cat("Threshold:", threshold, "\n")
    cat("AUC:", auc, "\n")
    
    cat("\n=== MACIERZ POMYLEK ===\n")
    print(confusion_matrix)
    
    cat("\n=== METRYKI ===\n")
    print(create_metrics_table(metrics))
  })
  
  dir.create(
    dirname(path),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  writeLines(content, path)
}

save_table <- function(data, path) {
  dir.create(
    dirname(path),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  write.csv2(
    data,
    file = path,
    row.names = FALSE
  )
}

save_plot <- function(plot, path) {
  dir.create(
    dirname(path),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  ggplot2::ggsave(
    filename = path,
    plot = plot,
    width = 8,
    height = 6,
    dpi = 300
  )
}