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

# Load plots labels ----
labels <- read.csv("lib/labels.csv")

# Load RD estimates ----
df <- read.csv(glue::glue("release/{vaccine_name}/output/rd_results_rounded.csv"))

# Define plot_annual_fup function ----
# outcomes      : character vector of outcomes (as in labels$name), in facet order
# ylims         : optional named list of c(min, max) per outcome.
#                 Outcomes not listed are scaled to their data.
# display_names : optional named character vector, c(outcome = "Display name")
plot_annual_fup <- function(vaccine_name = "zostavax",
                            outcomes = "dementia",
                            ylims = NULL,
                            display_names = NULL,
                            y_step = 0.5,
                            filename = NULL) {
  
  # Check inputs ----
  outcome_vars <- labels$variable[match(outcomes, labels$name)]
  if (anyNA(outcome_vars)) {
    stop("Outcome(s) not found in labels: ",
         paste(outcomes[is.na(outcome_vars)], collapse = ", "))
  }
  unknown <- setdiff(c(names(ylims), names(display_names)), outcomes)
  if (length(unknown) > 0) {
    warning("Ignoring names not in `outcomes`: ", paste(unknown, collapse = ", "))
  }
  
  # Display names (default to the outcome name) ----
  outcome_labels <- setNames(outcomes, outcomes)
  renamed <- intersect(names(display_names), outcomes)
  outcome_labels[renamed] <- display_names[renamed]
  
  # Filter ----
  df <- df[df$analysis_group %in% "annual_fup" & df$outcome %in% outcome_vars, ]
  if (nrow(df) == 0) stop("No annual_fup results for the requested outcome(s)")
  
  # Annotate ----
  df$outcome_label <- factor(
    outcome_labels[match(df$outcome, outcome_vars)],
    levels = unname(outcome_labels)
  )
  df$primary <- ifelse(df$end_date_years == 12, "Primary", "Secondary")
  df$robust_est <- df$robust_coef * 100
  df$robust_coef_lci <- (df$robust_coef - qnorm(0.975) * df$robust_se) * 100
  df$robust_coef_uci <- (df$robust_coef + qnorm(0.975) * df$robust_se) * 100
  
  # Set rd as a factor to control left/right ordering
  df$rd <- factor(df$rd, levels = c("sharp", "fuzzy"))
  
  # Invisible points that stretch each panel to its requested y range ----
  blank_df <- do.call(rbind, lapply(intersect(names(ylims), outcomes), function(o) {
    data.frame(
      outcome_label = factor(outcome_labels[[o]], levels = unname(outcome_labels)),
      y = ylims[[o]]
    )
  }))
  
  # Define colours
  rd_colours <- c(
    "sharp" = "#5E3C99","fuzzy" = "#009E73"
  )
  
  # Legend labels: name the outcome only if there is just one
  suffix <- if (length(outcomes) == 1) paste0(" on ", outcome_labels) else ""
  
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
        y = ifelse(rd == "sharp", robust_coef_uci, robust_coef_lci),
        vjust = ifelse(rd == "sharp", -0.5, 1.5),
        label = sprintf(
          "%.2f\n(%.2f, %.2f)",
          robust_est,
          robust_coef_lci,
          robust_coef_uci
        )
      ),
      position = dodge_pos,
      size = 2.2,
      show.legend = FALSE
    ) +
    
    # One column, independent y axes
    facet_wrap(~ outcome_label, ncol = 1, scales = "free_y") +
    
    labs(
      y = "Effect estimate and 95% confidence interval",
      x = "Follow-up in years",
      colour = ""
    ) +
    
    scale_x_continuous(
      breaks = seq(min(df$end_date_years), max(df$end_date_years), 1),
      limits = c(min(df$end_date_years) - 0.5, max(df$end_date_years) + 0.5)
    ) +
    
    # No hard limits here, as they would apply to every panel
    scale_y_continuous(
      breaks = seq(-100, 100, y_step),
      expand = expansion(mult = 0.12)
    ) +
    
    scale_colour_manual(
      values = rd_colours,
      breaks = c("sharp", "fuzzy"),
      labels = c(
        paste0("Effect of being eligible for ", vaccine_name, suffix),
        paste0("Effect of ", vaccine_name, suffix)
      ),
      name = NULL,
      drop = FALSE
    ) +
    
    scale_shape_manual(
      values = c("Primary" = 15, "Secondary" = 18)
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
      legend.justification = "center",
      strip.background = element_blank(),
      strip.text = element_text(face = "bold", hjust = 0)
    )
  
  if (!is.null(blank_df)) {
    plot <- plot + geom_blank(data = blank_df, aes(y = y), inherit.aes = FALSE)
  }
  
  # Save plot ----
  if (is.null(filename)) {
    stub <- if (length(outcomes) == 1) outcomes else "combined"
    filename <- glue::glue("annual_fup_{stub}.png")
  }
  ggsave(
    filename = file.path(output_dir, filename),
    plot = plot,
    height = if (length(outcomes) == 1) 210 else 100 * length(outcomes),
    width = 297,
    units = "mm",
    dpi = 600,
    scale = 0.8
  )
  
  # Return plot ----
  return(plot)
  
}
