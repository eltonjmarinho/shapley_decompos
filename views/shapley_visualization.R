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
  rel_shap <- rel_shap %>% dplyr::arrange(desc(Relative_Shapley))
  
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
    dplyr::left_join(rel_shapval, by = "Circumstance") %>%
    dplyr::arrange(desc(Relative_Percent))
  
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

# Additional visualizations to enrich Shapley outputs
plot_shapley_pareto <- function(shapley_results, output_dir = "outputs") {
  rel_df <- as.data.frame(shapley_results$rel_shapval)
  colnames(rel_df) <- c("Circumstance", "Relative_Percent")
  rel_df$Relative_Percent <- as.numeric(rel_df$Relative_Percent)
  rel_df <- rel_df %>% dplyr::arrange(desc(Relative_Percent)) %>%
    dplyr::mutate(Cum = cumsum(Relative_Percent))
  p <- ggplot(rel_df, aes(x = reorder(Circumstance, Relative_Percent), y = Relative_Percent)) +
    geom_col(fill = "#2a9d8f", color = "black", alpha = 0.85) +
    geom_line(aes(y = Cum/ max(Cum) * max(Relative_Percent), group = 1), color = "#264653", linewidth = 1) +
    geom_point(aes(y = Cum/ max(Cum) * max(Relative_Percent)), color = "#264653", size = 2) +
    scale_y_continuous(name = "Relative Shapley (%)",
                       sec.axis = sec_axis(~ . * (100 / max(rel_df$Relative_Percent)), name = "Cumulative (%)")) +
    coord_flip() +
    labs(title = "Pareto das Contribuições de Shapley", x = "Circunstâncias") +
    theme_bw(base_size = 11)
  file <- file.path(output_dir, "shapley_pareto.png")
  ggsave(file, p, width = 9, height = 6, dpi = 300)
  return(invisible(list(plot = p, path = file)))
}

plot_shapley_cumulative <- function(shapley_results, output_dir = "outputs") {
  rel_df <- as.data.frame(shapley_results$rel_shapval)
  colnames(rel_df) <- c("Circumstance", "Relative_Percent")
  rel_df$Relative_Percent <- as.numeric(rel_df$Relative_Percent)
  rel_df <- rel_df %>% dplyr::arrange(desc(Relative_Percent)) %>%
    dplyr::mutate(Cumulative = cumsum(Relative_Percent))
  p <- ggplot(rel_df, aes(x = seq_along(Circumstance), y = Cumulative)) +
    geom_line(color = "#1d3557", size = 1) +
    geom_point(color = "#1d3557", size = 2) +
    scale_x_continuous(breaks = seq_along(rel_df$Circumstance), labels = rel_df$Circumstance) +
    labs(title = "Curva Acumulada das Contribuições", x = "Circunstâncias (ordenadas)", y = "Cumulativo (%)") +
    theme_bw(base_size = 11) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  file <- file.path(output_dir, "shapley_cumulative.png")
  ggsave(file, p, width = 9, height = 5, dpi = 300)
  return(invisible(list(plot = p, path = file)))
}

plot_shapley_cumulative_regions <- function(reg_rel_df, nat_rel_df, output_dir = "outputs") {
  # reg_rel_df: columns region (macro), Circumstance, Relative_Percent
  # nat_rel_df: data.frame Circumstance, Relative_Percent (national ordering)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  nat_rel_df <- nat_rel_df %>% dplyr::mutate(Relative_Percent = as.numeric(Relative_Percent))
  reg_rel_df <- reg_rel_df %>% dplyr::mutate(Relative_Percent = as.numeric(Relative_Percent))
  base_order <- nat_rel_df %>% dplyr::arrange(desc(Relative_Percent)) %>% dplyr::pull(Circumstance)

  # Linha nacional (Brasil)
  nat_line <- nat_rel_df %>%
    dplyr::mutate(Circumstance = factor(Circumstance, levels = base_order)) %>%
    dplyr::arrange(Circumstance) %>%
    dplyr::mutate(Cumulative = cumsum(Relative_Percent), region = "Brasil")

  # Linhas por macroregião
  reg_rel_df <- reg_rel_df %>%
    dplyr::mutate(Circumstance = factor(Circumstance, levels = base_order)) %>%
    dplyr::group_by(region) %>%
    dplyr::arrange(Circumstance, .by_group = TRUE) %>%
    dplyr::mutate(Cumulative = cumsum(Relative_Percent)) %>%
    dplyr::ungroup()

  combined_df <- dplyr::bind_rows(reg_rel_df, nat_line)
  if (nrow(combined_df) == 0) {
    message("Sem dados macroregionais suficientes para plotar curva acumulada.")
    return(invisible(NULL))
  }

  # Destacar Brasil com linha mais espessa
  region_levels <- unique(c("Brasil", unique(reg_rel_df$region)))
  combined_df$region <- factor(combined_df$region, levels = region_levels)
  other_regions <- setdiff(region_levels, "Brasil")
  line_sizes <- c(Brasil = 1.4)
  if (length(other_regions) > 0) {
    line_sizes <- c(line_sizes, setNames(rep(0.9, length(other_regions)), other_regions))
  }

  # Paleta: Brasil em preto; demais recebem cores distintas
  base_palette <- c("#1f77b4", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2")
  other_cols <- if (length(other_regions) > 0) {
    # Recicla cores se houver mais regiões que a paleta base
    setNames(rep(base_palette, length.out = length(other_regions)), other_regions)
  } else {
    c()
  }
  color_values <- c(Brasil = "black", other_cols)

  p <- ggplot(combined_df, aes(x = Circumstance, y = Cumulative, color = region, linewidth = region)) +
    geom_line(aes(group = region)) +
    geom_point(size = 2) +
    scale_linewidth_manual(values = line_sizes, guide = "none") +
    scale_color_manual(values = color_values) +
        labs(title = "Curva acumulada das contribuições por macrorregião (com Brasil)",
         x = "Circunstâncias (ordem nacional)", y = "Cumulativo (%)",
          color = "Macrorregião") +
    theme_bw(base_size = 11) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  file <- file.path(output_dir, "shapley_cumulative_macro.png")
  ggsave(file, p, width = 10, height = 6, dpi = 300)
  return(invisible(list(plot = p, path = file)))
}

plot_shapley_dumbbell <- function(shapley_results, output_dir = "outputs") {
  abs_df <- as.data.frame(shapley_results$shapval)
  colnames(abs_df) <- c("Circumstance", "Absolute_Value")
  abs_df$Absolute_Value <- as.numeric(abs_df$Absolute_Value)
  rel_df <- as.data.frame(shapley_results$rel_shapval)
  colnames(rel_df) <- c("Circumstance", "Relative_Percent")
  rel_df$Relative_Percent <- as.numeric(rel_df$Relative_Percent)
  df <- abs_df %>% dplyr::left_join(rel_df, by = "Circumstance") %>%
    dplyr::arrange(desc(Relative_Percent))
  p <- ggplot(df, aes(y = reorder(Circumstance, Relative_Percent))) +
    geom_segment(aes(x = 0, xend = Relative_Percent, y = Circumstance, yend = Circumstance), color = "#8d99ae", linewidth = 0.7) +
    geom_point(aes(x = Absolute_Value), color = "#e76f51", size = 3) +
    geom_point(aes(x = Relative_Percent), color = "#264653", size = 3) +
    labs(title = "Dumbbell: Shapley Absoluto vs Relativo", x = "Valor (abs. e %)", y = "Circunstâncias") +
    theme_bw(base_size = 11)
  file <- file.path(output_dir, "shapley_dumbbell.png")
  ggsave(file, p, width = 9, height = 6, dpi = 300)
  return(invisible(list(plot = p, path = file)))
}

plot_shapley_polar <- function(shapley_results, output_dir = "outputs") {
  rel_df <- as.data.frame(shapley_results$rel_shapval)
  colnames(rel_df) <- c("Circumstance", "Relative_Percent")
  rel_df$Relative_Percent <- as.numeric(rel_df$Relative_Percent)
  p <- ggplot(rel_df, aes(x = Circumstance, y = Relative_Percent, fill = Circumstance)) +
    geom_col(color = "black", alpha = 0.85) +
    coord_polar() +
    labs(title = "Participação Relativa (Polar)", x = "", y = "Shapley (%)") +
    theme_minimal(base_size = 11) +
    theme(axis.text.x = element_text(size = 9))
  file <- file.path(output_dir, "shapley_polar.png")
  ggsave(file, p, width = 7, height = 7, dpi = 300)
  return(invisible(list(plot = p, path = file)))
}

generate_shapley_report <- function(data, shapley_results, output_dir = "outputs", regional_rel_df = NULL) {
  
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
  
  # Save individual components with explicit column names (avoids write.csv warnings)
  abs_df <- as.data.frame(shapley_results$shapval)
  colnames(abs_df) <- c("Circumstance", "Shapley_Value")
  write.csv(abs_df,
            file.path(output_dir, "shapley_absolute_values.csv"),
            row.names = FALSE)
  
  rel_df <- as.data.frame(shapley_results$rel_shapval)
  colnames(rel_df) <- c("Circumstance", "Relative_Percent")
  write.csv(rel_df,
            file.path(output_dir, "shapley_relative_values.csv"),
            row.names = FALSE)
  
  max_df <- as.data.frame(shapley_results$rel_shap_max)
  colnames(max_df) <- c("Circumstance", "Max_Scaled")
  write.csv(max_df,
            file.path(output_dir, "shapley_max_scaled.csv"),
            row.names = FALSE)
  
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

  # Additional plots
  pareto_res <- plot_shapley_pareto(shapley_results, output_dir)
  cumulative_res <- plot_shapley_cumulative(shapley_results, output_dir)
  dumbbell_res <- plot_shapley_dumbbell(shapley_results, output_dir)
  polar_res <- plot_shapley_polar(shapley_results, output_dir)
  regional_cumulative <- NULL
  if (!is.null(regional_rel_df) && nrow(regional_rel_df) > 0) {
    regional_cumulative <- plot_shapley_cumulative_regions(regional_rel_df, rel_df, output_dir)
  }
  
  print("✓ Shapley decomposition report generated successfully!")
  
  return(invisible(list(
    data = shapley_df,
    plot_values = p1,
    plot_values_path = values_path,
    plot_comparison = p2,
    plot_comparison_path = file.path(output_dir, "shapley_comparison_plot.png"),
    plot_pareto = pareto_res,
    plot_cumulative = cumulative_res,
    plot_dumbbell = dumbbell_res,
    plot_polar = polar_res,
    plot_cumulative_regional = regional_cumulative
  )))
}
