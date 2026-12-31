interpret_coefficient <- function(model, variable, description, constant, alpha) {
  beta <- coef(model)[variable]
  odds_ratio <- exp(beta)
  p_value <- summary(model)$coefficients[variable, "Pr(>|z|)"]
  change <- 100 * abs(odds_ratio - 1)
  direction <- if (beta >= 0) "wzrastają" else "maleją"

  cat(sprintf(
    "%s: szanse przedłużenia umowy %s o %.2f%% (OR = %.4f), %s.\n",
    description, direction, change, odds_ratio, constant
  ))
  cat(sprintf(
    "p = %s; parametr %s przy poziomie istotności %.2f.\n",
    format.pval(p_value, digits = 4),
    if (p_value < alpha) "istotny statystycznie" else "nieistotny statystycznie",
    alpha
  ))
}

save_roc_plot <- function(roc_result, metrics, threshold, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  png(path, width = 900, height = 900, res = 120)
  on.exit(dev.off(), add = TRUE)

  plot(
    roc_result$fpr, roc_result$tpr,
    type = "l", lwd = 2, col = "steelblue",
    xlim = c(0, 1), ylim = c(0, 1), asp = 1,
    xlab = "1 - Specyficzność", ylab = "Czułość",
    main = sprintf("Krzywa ROC (AUC = %.4f)", roc_result$auc)
  )
  abline(a = 0, b = 1, lty = 2, col = "gray")
  points(1 - metrics$specificity, metrics$sensitivity, pch = 19, col = "red")
  legend(
    "bottomright", legend = sprintf("Próg = %.2f", threshold),
    pch = 19, col = "red", bty = "n"
  )
}

save_text_report <- function(
    data_path, sets, model1, model2, comparison, selection,
    alpha, threshold, roc_result, confusion_matrix, metrics, path
) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  percent <- function(x) {
    if (is.na(x)) "nieokreślona" else sprintf("%.2f%%", 100 * x)
  }

  counts <- function(data) {
    c(
      n = nrow(data),
      y0 = sum(data$y == 0),
      y1 = sum(data$y == 1)
    )
  }

  train_counts <- counts(sets$train)
  test_counts <- counts(sets$test)

  content <- capture.output({
    cat("TEMAT 8 - ANALIZA PORTFELA UBEZPIECZEŃ AC\n\n")
    cat("1. PODZIAŁ NA ZBIÓR UCZĄCY I TESTOWY\n")
    cat("Plik:", normalizePath(data_path), "\n")
    cat("Stratyfikowany podział 80/20 (seed = 42).\n")
    print(rbind(
      Ogolem = train_counts + test_counts,
      Uczacy = train_counts,
      Testowy = test_counts
    ))
    cat("y0 - klient nie przedłużył umowy; y1 - klient przedłużył umowę.\n")

    cat("\n2. MODEL LOGITOWY - ZMIENNE ILOŚCIOWE\n")
    print(summary(model1))

    b <- coef(model1)
    cat(sprintf(
      "\nlogit(p) = %.6f %+.6f * wiek %+.6f * lojalnosc\n",
      b["(Intercept)"], b["wiek"], b["lojalnosc"]
    ))
    cat("p = prawdopodobieństwo przedłużenia umowy.\n")
    cat(sprintf(
      "Wyraz wolny: %.6f to logarytm szans dla wieku i lojalności równych zero.\n",
      b["(Intercept)"]
    ))
    cat("Ten punkt nie leży w obserwowanym zakresie wieku i lojalności,\n")
    cat("więc wyraz wolny nie ma bezpośredniej interpretacji praktycznej.\n")
    interpret_coefficient(
      model1, "wiek", "Przy wzroście wieku o jeden rok",
      "przy stałej lojalności", alpha
    )
    interpret_coefficient(
      model1, "lojalnosc", "Przy wzroście lojalności o jeden rok",
      "przy stałym wieku", alpha
    )
    cat("Zmiany procentowe dotyczą szans, a nie prawdopodobieństwa.\n")

    cat("\n3. MODEL LOGITOWY - WSZYSTKIE ZMIENNE OBJAŚNIAJĄCE\n")
    cat("Uwzględniono także uzytkowanie, dodatkową zmienną jakościową w CSV.\n")
    cat("Kategorie referencyjne: K, Wies, C, Pryw.\n")
    cat("Formuła:", paste(deparse(formula(model2)), collapse = " "), "\n")
    print(summary(model2))

    cat("\nTEST ILORAZU WIARYGODNOŚCI\n")
    cat("H0: wszystkie dodatkowe współczynniki modelu 2 są równe zero.\n")
    cat("H1: co najmniej jeden z tych współczynników nie jest równy zero.\n")
    print(comparison$likelihood_ratio_test)
    cat(sprintf("Poziom istotności = %.2f; p = %s.\n",
                alpha, format.pval(comparison$p_value, digits = 4)))
    if (selection == 2L) {
      cat("Odrzucamy H0: model 2 istotnie poprawia dopasowanie do danych uczących.\n")
    } else {
      cat("Brak podstaw do odrzucenia H0: nie wykazano istotnej poprawy dopasowania.\n")
    }
    cat("Test dotyczy dopasowania modeli, a nie bezpośrednio trafności na nowych danych.\n")

    cat("\n4. WYBÓR LEPSZEGO MODELU\n")
    print(comparison$aic)
    aic_values <- comparison$aic$AIC
    if (aic_values[1] == aic_values[2]) {
      cat("Oba modele mają identyczne AIC.\n")
    } else {
      cat(sprintf("Niższe AIC ma model %d (różnica AIC = %.4f).\n",
                  which.min(aic_values), abs(diff(aic_values))))
    }
    cat(sprintf("Na podstawie testu ilorazu wiarygodności wybrano model %d.\n",
                selection))
    if (selection == 2L) {
      cat("Dodatkowe zmienne są łącznie istotne statystycznie.\n")
    } else {
      cat("Nie wykazano istotnej poprawy, więc wybrano prostszy model.\n")
    }
    if (which.min(aic_values) != selection && aic_values[1] != aic_values[2]) {
      cat("Kryterium AIC i test dają różne wskazania; pierwszeństwo ma test.\n")
    }

    cat("\n5a. KRZYWA ROC - ZBIÓR TESTOWY\n")
    cat(sprintf("AUC = %.6f\n", roc_result$auc))
    cat(sprintf(
      "AUC: %.2f%% to udział poprawnie uporządkowanych par (klient y=1, klient y=0), z połową remisów.\n",
      100 * roc_result$auc
    ))
    cat("Wykres: output/plots/roc_curve.png\n")

    cat("\n5b. TABELA TRAFNOŚCI PROGNOZ\n")
    cat(sprintf("Standardowy punkt odcięcia: %.2f (p >= próg: y = 1).\n", threshold))
    print(confusion_matrix)

    cat("\n5c. METRYKI I ICH INTERPRETACJA\n")
    cat("i. Precyzja wskazania negatywnego (NPV):", percent(metrics$npv), "\n")
    cat("Udział osób, które nie przedłużyły umowy, wśród prognoz y = 0.\n\n")

    cat("ii. Precyzja wskazania pozytywnego (PPV):", percent(metrics$ppv), "\n")
    cat("Udział osób, które przedłużyły umowę, wśród prognoz y = 1.\n\n")

    cat("iii. Specyficzność (swoistość):", percent(metrics$specificity), "\n")
    cat("Udział poprawnie rozpoznanych osób wśród tych, które nie przedłużyły umowy.\n\n")

    cat("iv. Czułość:", percent(metrics$sensitivity), "\n")
    cat("Udział poprawnie rozpoznanych osób wśród tych, które przedłużyły umowę.\n\n")

    cat(sprintf("v. Iloraz szans: %.4f\n", metrics$odds_ratio))
    cat("Stosunek szans rzeczywistego przedłużenia w grupie prognoz y = 1\n")
    cat("do szans rzeczywistego przedłużenia w grupie prognoz y = 0.\n\n")

    cat("vi. Skuteczność (accuracy):", percent(metrics$accuracy), "\n")
    cat("Udział poprawnych prognoz wśród wszystkich obserwacji testowych.\n")
  })

  writeLines(content, path)
  cat(paste(content, collapse = "\n"), "\n")
}
