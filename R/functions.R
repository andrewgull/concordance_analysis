# Build gt table for the confusion matrix itself
gt_confusion_table <- function(cm, dataset_label = "") {
  cm_table <- as.data.frame.matrix(cm$table) |>
    rownames_to_column("Predicted")

  cm_table |>
    gt(rowname_col = "Predicted") |>
    tab_header(title = paste("Confusion Matrix:", dataset_label)) |>
    tab_stubhead(label = "Predicted") |>
    tab_spanner(label = "Reference", columns = -Predicted) |>
    tab_style(
      style = cell_fill(color = "#e8f0fe"),
      locations = cells_stub()
    ) |>
    tab_options(table.width = pct(60))
}

# Build gt table for overall stats (accuracy, CI, kappa, McNemar)
gt_overall_table <- function(cm, dataset_label = "") {
  overall_df <- tibble(
    Metric = names(cm$overall),
    Value  = unname(cm$overall)
  ) |>
    mutate(Metric = case_match(Metric,
      "AccuracyLower" ~ "Accuracy (95% CI lower)",
      "AccuracyUpper" ~ "Accuracy (95% CI upper)",
      "AccuracyNull" ~ "No Information Rate",
      "AccuracyPValue" ~ "Accuracy P-value",
      "McnemarPValue" ~ "McNemar's Test P-value",
      .default = Metric
    ))

  overall_df |>
    gt() |>
    tab_header(title = paste("Overall Agreement Statistics:", dataset_label)) |>
    fmt_number(columns = Value, decimals = 3) |>
    cols_align(align = "right", columns = Value)
}

# Build gt table for by-class metrics (sensitivity, specificity, etc.)
gt_byclass_table <- function(cm, dataset_label = "") {
  byclass_df <- tibble(
    Metric = names(cm$byClass),
    Value  = unname(cm$byClass)
  )

  byclass_df |>
    gt() |>
    tab_header(title = paste("Sensitivity / Specificity:", dataset_label)) |>
    fmt_number(columns = Value, decimals = 3) |>
    cols_align(align = "right", columns = Value)
}


# Single dataset: build factors + confusionMatrix + all three gt tables
build_concordance_from_df <- function(df, dataset_label = "", positive = "Agree") {
  fish_f <- factor(df$FISH, levels = c(0, 1), labels = c("Disagree", "Agree"))
  longread_f <- factor(df$TwiMM, levels = c(0, 1), labels = c("Disagree", "Agree"))

  cm <- confusionMatrix(longread_f, fish_f, positive = positive)

  list(
    confusion = gt_confusion_table(cm, dataset_label),
    overall   = gt_overall_table(cm, dataset_label),
    byclass   = gt_byclass_table(cm, dataset_label),
    cm_object = cm
  )
}

# Apply across every dataset in a named list, e.g. list(optimistic = optimistic, conservative = conservative)
build_concordance_all <- function(dataset_list, positive = "Agree") {
  imap(dataset_list, \(df, label) build_concordance_from_df(df, label, positive))
}

# Plots
plot_agreement_grid <- function(fish, longread, sample_ids = NULL, dataset_label = "") {
  n <- length(fish)
  if (length(longread) != n) stop("fish and longread must be the same length")
  if (is.null(sample_ids)) sample_ids <- seq_len(n)

  df <- tibble(
    sample = rep(sample_ids, times = 2),
    method = rep(c("FISH", "Long-read"), each = n),
    call   = c(fish, longread)
  ) |>
    mutate(
      sample     = factor(sample, levels = sample_ids),
      method     = factor(method, levels = c("Long-read", "FISH")), # FISH on top
      call_label = ifelse(call == 1, "Positive", "Negative")
    )

  ggplot(df, aes(x = sample, y = method, fill = call_label)) +
    geom_tile(color = "white", linewidth = 0.5) +
    scale_fill_manual(
      values = c("Positive" = "darkgreen", "Negative" = "darkred"),
      name = "Call"
    ) +
    labs(
      title = paste("FISH vs. Long-read Calls:", dataset_label),
      x = "Sample", y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      # axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 7),
      axis.text.x = element_blank(),
      panel.grid = element_blank(),
      legend.position = "bottom"
    ) +
    coord_fixed(ratio = 1)
}

plot_agreement_from_df <- function(df, dataset_label = "", sample_ids = NULL) {
  plot_agreement_grid(
    fish = df$FISH,
    longread = df$TwiMM,
    sample_ids = sample_ids %||% seq_len(nrow(df)),
    dataset_label = dataset_label
  )
}

plot_agreement_all <- function(dataset_list) {
  purrr::imap(dataset_list, \(df, label) plot_agreement_from_df(df, label))
}
