# Shapley Decomposition Visualizations
# Purpose: Generate plots and reports for Shapley value decomposition
# Author: Modified for MVC Structure

library(ggplot2)
library(gridExtra)

# --- Shapley Visualization Functions ---

plot_shapley_values <- function(shapley_results, title = "Shapley Value Decomposition") {
  
  # Extract relative Shapley values
  rel_shap <- as.data.frame(shapley_results$rel_shapval)
  colnames(rel_shap) <- c("Circumstance", "Relative_Shapley")
  rel_shap$Relative_Shapley <- as.numeric(rel_shap$Relative_Shapley)
  rel_shap <- rel_shap %>% arrange(desc(Relative_Shapley))
  
  # Create bar plot
  p <- ggplot(rel_shap, aes(x = reorder(Circumstance, Relative_Shapley), 
                             y = Relative_Shapley, fill = Circumstance)) +
    geom_bar(stat = "identity", color = "black", alpha = 0.8) +
    geom_text(aes(label = round(Relative_Shapley, 2)), 
              vjust = -0.5, size = 4) +
    coord_flip() +
    labs(title = title,
         x = "Circumstances",
         y = "Relative Shapley Value (%)",
         fill = "Circumstance") +
    theme_bw(base_size = 12) +
    theme(legend.position = "bottom")
  
  return(p)
}

plot_shapley_comparison <- function(shapley_results, title = "Shapley Decomposition Comparison", output_dir = "outputs") {
  
  # Extract all Shapley metrics
  shapval <- as.data.frame(shapley_results$shapval)
  colnames(shapval) <- c("Circumstance", "Absolute_Value")
  shapval$Absolute_Value <- as.numeric(shapval$Absolute_Value)
  
  rel_shapval <- as.data.frame(shapley_results$rel_shapval)
  colnames(rel_shapval) <- c("Circumstance", "Relative_Percent")
  rel_shapval$Relative_Percent <- as.numeric(rel_shapval$Relative_Percent)
  
  # Merge
  comparison <- shapval %>%
    left_join(rel_shapval, by = "Circumstance") %>%
    arrange(desc(Relative_Percent))
  
  # Create side-by-side plot
  p1 <- ggplot(comparison, aes(x = reorder(Circumstance, Absolute_Value), 
                                y = Absolute_Value, fill = Circumstance)) +
    geom_bar(stat = "identity", color = "black", alpha = 0.8) +
    coord_flip() +
    labs(title = "Absolute Shapley Values",
         x = "Circumstances",
         y = "Contribution to Inequality") +
    theme_bw(base_size = 11) +
    theme(legend.position = "none")
  
  p2 <- ggplot(comparison, aes(x = reorder(Circumstance, Relative_Percent), 
                                y = Relative_Percent, fill = Circumstance)) +
    geom_bar(stat = "identity", color = "black", alpha = 0.8) +
    coord_flip() +
    labs(title = "Relative Shapley Values (%)",
         x = "Circumstances",
         y = "Contribution (%)") +
    theme_bw(base_size = 11) +
    theme(legend.position = "none")
  
  # Arrange side-by-side and save
  combined <- gridExtra::grid.arrange(p1, p2, ncol = 2)
  png_file <- file.path(output_dir, "shapley_comparison_plot.png")
  png(filename = png_file, width = 14, height = 6, units = "in", res = 300)
  grid::grid.newpage()
  grid::grid.draw(combined)
  dev.off()

  return(combined)
}

generate_shapley_report <- function(data, shapley_results, output_dir = "outputs") {
  
  # Create output directory if doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  print("Generating Shapley decomposition report...")
  
  # Save main Shapley results
  shapley_df <- format_shapley_results(shapley_results)
  write.csv(shapley_df, 
            file.path(output_dir, "shapley_decomposition_results.csv"),
            row.names = FALSE)
  
  # Save individual components
  write.csv(as.data.frame(shapley_results$shapval),
            file.path(output_dir, "shapley_absolute_values.csv"),
            col.names = c("Circumstance", "Shapley_Value"))
  
  write.csv(as.data.frame(shapley_results$rel_shapval),
            file.path(output_dir, "shapley_relative_values.csv"),
            col.names = c("Circumstance", "Relative_Percent"))
  
  write.csv(as.data.frame(shapley_results$rel_shap_max),
            file.path(output_dir, "shapley_max_scaled.csv"),
            col.names = c("Circumstance", "Max_Scaled"))
  
  # Generate and save plots
  p1 <- plot_shapley_values(shapley_results)
  # Save values plot with error handling
  values_path <- file.path(output_dir, "shapley_values_plot.png")
  tryCatch({
    ggsave(values_path, p1, width = 10, height = 6, dpi = 300)
    message(paste0("Saved: ", values_path))
  }, error = function(e) {
    warning(paste0("Failed to save shapley values plot: ", e$message))
  })
  
  p2 <- plot_shapley_comparison(shapley_results, output_dir = output_dir)
  
  print("✓ Shapley decomposition report generated successfully!")
  
  return(invisible(list(
    data = shapley_df,
    plot_values = p1,
    plot_values_path = values_path,
    plot_comparison = p2,
    plot_comparison_path = file.path(output_dir, "shapley_comparison_plot.png")
  )))
}
