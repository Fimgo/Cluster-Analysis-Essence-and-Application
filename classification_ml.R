options(warn = 1)

# Classification of economic sectors using k-means clustering.
# The script:
# 1. Loads sector data from CSV.
# 2. Standardizes numeric indicators.
# 3. Selects the number of clusters using the elbow method.
# 4. Runs k-means clustering.
# 5. Builds a 2D PCA visualization of clusters.
# 6. Saves tables and charts for the coursework.

required_packages <- c("ggplot2")

configure_user_library <- function() {
  user_library <- file.path(getwd(), "r_libs")

  if (!dir.exists(user_library)) {
    dir.create(user_library, recursive = TRUE, showWarnings = FALSE)
  }

  .libPaths(c(user_library, .libPaths()))
}

install_if_missing <- function(packages) {
  missing_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
  if (length(missing_packages) > 0) {
    stop(
      paste0(
        "Missing packages: ",
        paste(missing_packages, collapse = ", "),
        ".\nRun install_packages_ml.R first."
      )
    )
  }
}

load_data <- function(csv_path) {
  if (!file.exists(csv_path)) {
    stop(paste("File not found:", csv_path))
  }

  df <- read.csv(csv_path, stringsAsFactors = FALSE, check.names = FALSE)

  if (ncol(df) < 3) {
    stop("The file must contain one object column and at least two numeric indicators.")
  }

  object_names <- df[[1]]
  numeric_df <- df[, -1, drop = FALSE]

  for (column_name in names(numeric_df)) {
    numeric_df[[column_name]] <- as.numeric(numeric_df[[column_name]])
  }

  complete_rows <- complete.cases(numeric_df)
  if (!all(complete_rows)) {
    cat("Warning: rows with missing or non-numeric values were removed.\n")
    numeric_df <- numeric_df[complete_rows, , drop = FALSE]
    object_names <- object_names[complete_rows]
  }

  if (nrow(numeric_df) < 4) {
    stop("Too few observations remain after cleaning.")
  }

  rownames(numeric_df) <- object_names
  numeric_df
}

compute_elbow <- function(scaled_df, max_clusters = 6) {
  max_clusters <- min(max_clusters, nrow(scaled_df) - 1)
  if (max_clusters < 2) {
    stop("Too few observations to build the elbow chart.")
  }

  wss <- numeric(max_clusters)

  for (k in 1:max_clusters) {
    model <- kmeans(scaled_df, centers = k, nstart = 25, iter.max = 100)
    wss[k] <- model$tot.withinss
  }

  list(
    k_values = 1:max_clusters,
    wss = wss
  )
}

plot_elbow <- function(elbow_info, output_path) {
  elbow_df <- data.frame(
    Clusters = elbow_info$k_values,
    WSS = elbow_info$wss
  )

  plot <- ggplot2::ggplot(elbow_df, ggplot2::aes(x = Clusters, y = WSS)) +
    ggplot2::geom_line(color = "#1f5aa6", linewidth = 1) +
    ggplot2::geom_point(color = "#c0392b", size = 2.5) +
    ggplot2::scale_x_continuous(breaks = elbow_df$Clusters) +
    ggplot2::labs(
      title = "Elbow Method for k-means",
      x = "Number of clusters",
      y = "Within-cluster sum of squares"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  ggplot2::ggsave(output_path, plot = plot, width = 8, height = 5, dpi = 300)
  print(plot)
  cat(sprintf("\nElbow plot saved to: %s\n", output_path))
}

run_kmeans <- function(scaled_df, centers) {
  model <- kmeans(scaled_df, centers = centers, nstart = 50, iter.max = 100)
  model
}

cluster_summary <- function(original_df, cluster_labels) {
  result_df <- data.frame(
    Sector = rownames(original_df),
    Cluster = paste0("Cluster_", cluster_labels),
    original_df,
    row.names = NULL,
    check.names = FALSE
  )

  summary_df <- aggregate(. ~ Cluster, data = result_df[, -1, drop = FALSE], FUN = mean)
  list(assignments = result_df, summary = summary_df)
}

plot_clusters_pca <- function(scaled_df, cluster_labels, output_path) {
  pca_model <- prcomp(scaled_df, center = FALSE, scale. = FALSE)

  pca_df <- data.frame(
    Sector = rownames(scaled_df),
    PC1 = pca_model$x[, 1],
    PC2 = pca_model$x[, 2],
    Cluster = paste0("Cluster_", cluster_labels)
  )

  plot <- ggplot2::ggplot(
    pca_df,
    ggplot2::aes(x = PC1, y = PC2, color = Cluster, label = Sector)
  ) +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_text(vjust = -0.7, size = 3.2, show.legend = FALSE) +
    ggplot2::labs(
      title = "Economic sectors clustered with k-means",
      x = "Principal component 1",
      y = "Principal component 2"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  ggplot2::ggsave(output_path, plot = plot, width = 9, height = 6, dpi = 300)
  print(plot)
  cat(sprintf("Cluster PCA plot saved to: %s\n", output_path))
}

main <- function() {
  configure_user_library()
  install_if_missing(required_packages)

  args <- commandArgs(trailingOnly = TRUE)
  csv_path <- if (length(args) >= 1) args[1] else "sector_classification.csv"
  chosen_k <- if (length(args) >= 2) as.integer(args[2]) else 3

  if (is.na(chosen_k) || chosen_k < 2) {
    stop("The number of clusters must be an integer greater than or equal to 2.")
  }

  df <- load_data(csv_path)
  scaled_df <- scale(df)

  cat("=== First rows of the data ===\n")
  print(utils::head(df))

  elbow_info <- compute_elbow(scaled_df, max_clusters = min(6, nrow(df) - 1))
  plot_elbow(elbow_info, "elbow_plot_kmeans.png")

  model <- run_kmeans(scaled_df, centers = chosen_k)
  summaries <- cluster_summary(df, model$cluster)

  cat("\n=== Cluster assignment ===\n")
  print(summaries$assignments[, c("Sector", "Cluster")], row.names = FALSE)

  cat("\n=== Mean values by cluster ===\n")
  summary_to_print <- summaries$summary
  numeric_columns <- sapply(summary_to_print, is.numeric)
  summary_to_print[numeric_columns] <- round(summary_to_print[numeric_columns], 3)
  print(summary_to_print, row.names = FALSE)

  utils::write.csv(summaries$assignments, "cluster_assignments.csv", row.names = FALSE)
  utils::write.csv(summaries$summary, "cluster_summary.csv", row.names = FALSE)

  plot_clusters_pca(scaled_df, model$cluster, "clusters_pca.png")

  cat("\nAnalysis completed successfully.\n")
  cat("If needed, change the second argument when running the script, for example: Rscript classification_ml.R sector_classification.csv 3\n")
}

main()
