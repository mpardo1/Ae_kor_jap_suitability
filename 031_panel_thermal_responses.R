# ============================================================
# Combined thermal responses: Ae. japonicus and Ae. koreicus
# ============================================================

library(ggplot2)
library(tidyverse)
library(ggpubr)
library(latex2exp)

# ------------------------------------------------------------
# 1. Load previously saved plots
# ------------------------------------------------------------

jap <- readRDS("data/Heavy_files/thermal_japonicus.rds")
kor <- readRDS("data/Heavy_files/thermal_koreicus.rds")

# ------------------------------------------------------------
# 2. Define colours, shapes and labels
# ------------------------------------------------------------

species_col <- c(
  "Ae. japonicus" = "#7CA5B8",
  "Ae. koreicus" = "#A9DBB8"
)

experiment_shapes <- c(
  "Germany" = 16,
  "Jamesina" = 8,
  "Koreicus study" = 16
)

experiment_labels <- c(
  "Germany" = "Reuss et al. (2019) [3]",
  "Jamesina" = "Jamesina Scott (2003) [4]",
  "Koreicus study" = "Marini et al. (2019) [2]"
)

# ------------------------------------------------------------
# 3. Extract data from existing ggplot objects
# ------------------------------------------------------------

extract_data <- function(p, species, trait) {
  
  # Remove original axis limits
  p$scales <- ggplot()$scales
  
  b <- ggplot_build(p)
  
  # Extract experimental data points
  df_points <- b$data[[5]] %>%
    transmute(
      temp = x,
      value = y,
      species = species,
      experiment = "Germany"
    )
  
  # Identify experimental studies
  if (species == "Ae. japonicus") {
    
    # Egg development rate
    if (trait == "dE") {
      df_points$experiment <- "Jamesina"
    }
    
    # Egg mortality rate
    if (trait == "deltaE") {
      df_points$experiment <- "Jamesina"
    }
    
    # Larva development rate
    if (trait == "dL") {
      df_points$experiment[
        tail(seq_len(nrow(df_points)), 5)
      ] <- "Jamesina"
    }
    
    # Larva mortality rate
    if (trait == "deltaL") {
      df_points$experiment[
        tail(seq_len(nrow(df_points)), 6)
      ] <- "Jamesina"
    }
    
  } else {
    
    # Keep the internal identifier consistent
    df_points$experiment <- "Koreicus study"
    
  }
  
  # Define factor levels
  df_points$experiment <- factor(
    df_points$experiment,
    levels = names(experiment_shapes)
  )
  
  # Return fitted curves, ribbons and experimental points
  list(
    
    line = b$data[[3]] %>%
      transmute(
        temp = x,
        value = y,
        species = species
      ),
    
    ribbon = b$data[[4]] %>%
      transmute(
        temp = x,
        lower = pmin(ymin, ymax),
        upper = pmax(ymin, ymax),
        species = species
      ),
    
    points = df_points
  )
}

# ------------------------------------------------------------
# 4. Function to merge thermal responses
# ------------------------------------------------------------

merge_thermal <- function(
    plot_jap = NULL,
    plot_kor = NULL,
    y_label,
    y_limits = NULL,
    x_limits = c(5, 35),
    trait = NULL) {
  
  datasets <- list()
  
  # Extract Japonicus data
  if (!is.null(plot_jap)) {
    
    datasets[["jap"]] <- extract_data(
      plot_jap,
      "Ae. japonicus",
      trait
    )
  }
  
  # Extract Koreicus data
  if (!is.null(plot_kor)) {
    
    datasets[["kor"]] <- extract_data(
      plot_kor,
      "Ae. koreicus",
      trait
    )
  }
  
  # Combine fitted curves
  df_line <- bind_rows(
    lapply(datasets, function(x) x$line)
  )
  
  # Combine uncertainty ribbons
  df_ribbon <- bind_rows(
    lapply(datasets, function(x) x$ribbon)
  )
  
  # Combine experimental observations
  df_points <- bind_rows(
    lapply(datasets, function(x) x$points)
  )
  
  # Create combined plot
  ggplot() +
    
    # Uncertainty ribbons
    geom_ribbon(
      data = df_ribbon,
      aes(
        x = temp,
        ymin = lower,
        ymax = upper,
        fill = species
      ),
      alpha = 0.18,
      colour = NA,
      na.rm = TRUE
    ) +
    
    # Fitted thermal response curves
    geom_line(
      data = df_line,
      aes(
        x = temp,
        y = value,
        colour = species
      ),
      linewidth = 0.9,
      na.rm = TRUE
    ) +
    
    # Experimental data points
    geom_point(
      data = df_points,
      aes(
        x = temp,
        y = value,
        colour = species,
        shape = experiment
      ),
      size = 1.8,
      alpha = 0.7,
      na.rm = TRUE,
      show.legend = TRUE
    ) +
    
    # Species colours
    scale_colour_manual(
      name = "Species",
      values = species_col,
      limits = names(species_col),
      drop = FALSE
    ) +
    
    # Experimental study shapes
    scale_shape_manual(
      name = "Experimental study",
      values = experiment_shapes,
      limits = names(experiment_shapes),
      breaks = names(experiment_shapes),
      labels = experiment_labels,
      drop = FALSE
    ) +
    
    # Ribbon colours
    scale_fill_manual(
      values = species_col,
      limits = names(species_col),
      drop = FALSE
    ) +
    
    # Axis limits
    coord_cartesian(
      xlim = x_limits,
      ylim = y_limits
    ) +
    
    # Axis labels
    labs(
      x = "Temperature (°C)",
      y = y_label
    ) +
    
    # Legend settings
    guides(
      fill = "none",
      
      colour = guide_legend(
        order = 1,
        override.aes = list(
          shape = 16,
          alpha = 1,
          linewidth = 1,
          size = 2
        )
      ),
      
      shape = guide_legend(
        order = 2,
        override.aes = list(
          colour = "black",
          alpha = 1,
          size = 3
        )
      )
    ) +
    
    # Plot theme
    theme_bw() +
    
    theme(
      text = element_text(size = 14),
      axis.title = element_text(size = 13),
      axis.text = element_text(size = 11),
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.title = element_text(size = 12),
      legend.text = element_text(size = 11),
      panel.grid.minor = element_blank()
    )
}

# ------------------------------------------------------------
# 5. Generate individual panels
# ------------------------------------------------------------

# A. Adult life span
p_lf <- merge_thermal(
  plot_jap = jap$lf,
  plot_kor = kor$lf,
  y_label = TeX("Adult life span, lf"),
  y_limits = c(0, 80),
  trait = "lf"
)

# B. Egg development rate
p_dE <- merge_thermal(
  plot_jap = jap$dE,
  plot_kor = kor$dE,
  y_label = TeX("Egg development rate, d$_E$"),
  y_limits = c(0, 1.1),
  trait = "dE"
)

# C. Egg mortality rate
p_deltaE <- merge_thermal(
  plot_jap = jap$deltaE,
  plot_kor = kor$deltaE,
  y_label = expression(
    "Egg mortality rate, " * delta[E]
  ),
  y_limits = c(0, 1),
  trait = "deltaE"
)

# D. Larva development rate
p_dL <- merge_thermal(
  plot_jap = jap$dL,
  plot_kor = kor$dL,
  y_label = TeX("Larva development rate, d$_L$"),
  y_limits = c(0, 0.1),
  trait = "dL"
)

# E. Larva mortality rate
p_deltaL <- merge_thermal(
  plot_jap = jap$deltaL,
  plot_kor = kor$deltaL,
  y_label = expression(
    "Larva mortality rate, " * delta[L]
  ),
  y_limits = c(0, 1),
  trait = "deltaL"
)

# F. Biting rate (only Koreicus)
p_a <- merge_thermal(
  plot_jap = NULL,
  plot_kor = kor$a,
  y_label = TeX("Biting rate, a"),
  y_limits = c(0, 0.47),
  trait = "a"
)

# ------------------------------------------------------------
# 6. Arrange all panels
# ------------------------------------------------------------

# Extract legend from the panel containing all three studies
common_legend <- ggpubr::get_legend(
  p_dL + theme(legend.position = "bottom")
)

# Arrange all panels
thermal_combined <- ggarrange(
  p_lf,
  p_dE,
  p_deltaE,
  p_dL,
  p_deltaL,
  p_a,
  ncol = 3,
  nrow = 2,
  labels = letters[1:6],
  common.legend = TRUE,
  legend = "bottom",
  legend.grob = common_legend,
  align = "hv",
  font.label = list(
    size = 14,
    face = "bold"
  )
)

# Display combined figure
print(thermal_combined)

# ------------------------------------------------------------
# 7. Save final figure
# ------------------------------------------------------------

ggsave(
  "data/Heavy_files/thermal_responses_combined.pdf",
  plot = thermal_combined,
  width = 13,
  height = 8,
  units = "in"
)

ggsave(
  "data/Heavy_files/thermal_responses_combined.png",
  plot = thermal_combined,
  width = 13,
  height = 8,
  units = "in",
  dpi = 600
)