# Load libraries ----
library("here")
library("glue")
library("ggplot2")
library("lubridate")

# Specify parameters ----
vaccine_name <- "zostavax"
# Create rd_plots directory ----
output_dir <- here::here("output", vaccine_name, "rd_plots")
fs::dir_create(output_dir)

# Source functions ----
source(here::here("analysis/specify_paths.R"))

# Load plots labels ----
labels <- read.csv("lib/labels.csv")

# Load RD estimates ----
df <- read.csv(glue::glue(
  release_dir,
  "{vaccine_name}/output/rd_results_rounded.csv"
))

# Define plot_annual_fup function ----
plot_annual_fup <- function(vaccine_name = "zostavax", outcome = "dementia", ymin = -3, ymax = 2) {
  
  # Filter ----
  df <- df[df$analysis_group %in% c("annual_fup"),]
  
  # Restrict to outcome ----
  outcome_var <- labels[labels$name==outcome,]$variable
  df <- df[df$outcome==outcome_var,]
  
  # Annotate ----
  df$primary <- ifelse(df$end_date_years==12, "Primary", "Secondary")
  df$robust_est <- df$robust_coef * 100
  df$robust_coef_lci <- (df$robust_coef - qnorm(0.975) * df$robust_se) * 100
  df$robust_coef_uci <- (df$robust_coef + qnorm(0.975) * df$robust_se) * 100
  
  # Set rd as a factor to control left/right ordering
  df <- df %>%
    mutate(rd = factor(rd, levels = c("sharp", "fuzzy")))
  
  # Define colours
  rd_colours <- c(
    "sharp" = "#984ea3",
    "fuzzy" = "#4daf4a"
  )
  
  # Shared horizontal dodge position
  dodge_pos <- position_dodge(width = 0.3)
  
  plot <- ggplot(df, mapping = aes(
    x = end_date_years,
    y = robust_est,
    ymin = robust_coef_lci,
    ymax = robust_coef_uci,
    shape = primary,
    colour = rd,
    group = rd
  )) +
    geom_hline(yintercept = 0, colour = "darkgrey") +
    
    # Estimates and confidence intervals
    geom_pointrange(
      position = dodge_pos,
      linewidth = 0.4
    ) +
    
    # Estimate and confidence interval labels
    geom_text(
      aes(
        y = ifelse(
          rd == "sharp",
          robust_coef_uci,
          robust_coef_lci
        ),
        label = sprintf(
          "%.2f\n(%.2f, %.2f)",
          robust_est,
          robust_coef_lci,
          robust_coef_uci
        )
      ),
      position = dodge_pos,
      vjust = ifelse(df$rd == "sharp", -0.5, 1.5),
      size = 2.5,
      show.legend = FALSE
    ) +
    
    labs(
      y = "Effect estimate and 95% confidence interval",
      x = "Follow-up period (years)",
      colour = ""
    ) +
    
    scale_x_continuous(
      breaks = seq(
        min(df$end_date_years),
        max(df$end_date_years),
        1
      ),
      limits = c(
        min(df$end_date_years) - 0.5,
        max(df$end_date_years) + 0.5
      )
    ) +
    
    scale_y_continuous(
      limits = c(ymin, ymax),
      breaks = seq(-100, 100, 0.5)
    ) +
    
    scale_colour_manual(
      values = rd_colours,
      breaks = c("sharp", "fuzzy"),
      labels = c(
        glue("Effect of being eligible for {vaccine_name} on {outcome}"),
        glue("Effect of {vaccine_name} on {outcome}")
      ),
      name = NULL,
      drop = FALSE
    ) +
    
    guides(
      shape = "none",
      colour = guide_legend(
        nrow = 1,
        byrow = TRUE,
        override.aes = list(
          shape = 16,
          linetype = 0,
          linewidth = 0
        )
      )
    ) +
    
    theme_classic() +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.justification = "center"
    )

  # Save plot ----
  ggsave(
    filename = file.path(output_dir, glue::glue("annual_fup_{outcome}.png")),
    plot = plot,
    height = 210,
    width = 297,
    units = "mm",
    dpi = 600,
    scale = 0.8
  )
  
  # Return plot ----
  return(plot)

}