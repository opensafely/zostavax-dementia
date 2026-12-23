# Load libraries ----
library("here")
library("glue")
library("ggplot2")
library("lubridate")

# Specify parameters ----
vaccine_name <- "zostavax"

# Create rd_plots directory ----
output_dir <- here::here("release", vaccine_name, "post-release")
fs::dir_create(output_dir)

# Load plot labels ----
labels <- read.csv("lib/labels.csv")

# Load RD estimates ----
df_est <- read.csv(glue::glue(
  "release/{vaccine_name}/output/rd_results_rounded.csv"
))

# Load bandwidth ----
df_msebw <- read.csv(glue::glue(
  "release/{vaccine_name}/setup/rd_msebw.csv"
))


# Define plot_rd function ----
plot_rd <- function(
    rd = "both",
    vaccine_name = "zostavax",
    outcomes = c("dementia"),
    outcome_labels = c(dementia = "Dementia"),
    dob_threshold_date = as.Date("1933-09-01"),
    bandwidth = df_msebw$h_left,
    time_horizon = 7,
    ylims = list(dementia = c(15, 30)),
    ytxt = c(dementia = 23)
) {
  # Check plotting settings ----
  stopifnot(
    all(outcomes %in% names(outcome_labels)),
    all(outcomes %in% names(ytxt))
  )
  
  # Load and combine incidence data ----
  df_points <- do.call(
    rbind,
    lapply(outcomes, function(outcome) {
      outcome_title <- stringr::str_to_title(outcome)
      
      points <- read.csv(glue::glue(
        "release/{vaccine_name}/descriptives/main/yearly_cumulative_incidence_by_dob_{outcome_title}.csv"
      ))
      
      points$outcome <- outcome
      
      # Calculate relative month
      points$relative_month <- lubridate::time_length(
        lubridate::interval(
          dob_threshold_date,
          points$month_of_birth
        ),
        unit = "months"
      )
      
      # Calculate weight of month
      points$weight <- pmax(
        0,
        1 - abs(points$relative_month) / bandwidth
      )
      
      # Filter points to plot
      points <- points[
        points$year == time_horizon &
          points$relative_month != 0,
      ]
      
      points
    })
  )
  
  # Set facet order
  df_points$outcome <- factor(
    df_points$outcome,
    levels = outcomes
  )
  
  # Identify estimates for each outcome ----
  make_rd_label <- function(outcome) {
    outcome_variable <- labels[
      labels$name == outcome,
      "variable"
    ]
    
    plot_est <- df_est[
      !is.na(df_est$end_date_years) &
        df_est$end_date_years == time_horizon &
        df_est$outcome %in% outcome_variable,
    ]
    
    format_estimate <- function(rd_type, heading) {
      estimate <- plot_est[
        plot_est$rd == rd_type,
      ]
      
      if (nrow(estimate) == 0) {
        return(paste0(
          heading,
          "\nEstimate unavailable\n"
        ))
      }
      
      effect <- sprintf(
        "%.2f",
        estimate$robust_coef[1] * 100
      )
      
      lci <- sprintf(
        "%.2f",
        (estimate$robust_coef[1] -
           qnorm(0.975) * estimate$robust_se[1]) *
          100
      )
      
      uci <- sprintf(
        "%.2f",
        (estimate$robust_coef[1] +
           qnorm(0.975) * estimate$robust_se[1]) *
          100
      )
      
      p_value <- ifelse(estimate$robust_p[1]<0.01,"p < 0.01",paste0("p = ",sprintf(
        "%.2f",
        estimate$robust_p[1]
      )))
      
      paste0(
        heading,
        "\n",
        effect,
        " (95% CI = ",
        lci,
        " to ",
        uci,
        "), ",
        p_value,
        "\n"
      )
    }
    
    rd_label <- ""
    
    if (rd %in% c("both", "sharp")) {
      rd_label <- paste0(
        rd_label,
        format_estimate(
          "sharp",
          glue::glue(
            "Effect of being eligible for {vaccine_name}:"
          )
        )
      )
    }
    
    if (rd %in% c("both", "fuzzy")) {
      rd_label <- paste0(
        rd_label,
        format_estimate(
          "fuzzy",
          glue::glue(
            "Effect of {vaccine_name}:"
          )
        )
      )
    }
    
    rd_label
  }
  
  # Create outcome-specific annotations ----
  df_annotations <- data.frame(
    outcome = outcomes,
    rd_label = vapply(
      outcomes,
      make_rd_label,
      character(1)
    ),
    ytxt = ytxt[outcomes]
  )
  
  df_annotations$outcome <- factor(
    df_annotations$outcome,
    levels = outcomes
  )
  
  # Create outcome-specific y-axis limits ----
  # Outcomes not listed in ylims are scaled to their data
  facet_limits <- do.call(rbind, lapply(intersect(names(ylims), outcomes), function(o) {
    data.frame(
      outcome = factor(o, levels = outcomes),
      y = ylims[[o]]
    )
  }))
  
  # Define plot ----
  plot <- ggplot(
    df_points,
    aes(
      x = relative_month,
      y = 100 * cmlinc
    )
  ) +
    
    geom_point(
      aes(fill = weight),
      shape = 21,
      size = 2,
      colour = "grey20"
    ) +
    
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey20"
    ) +
    
    # Outcome-specific RD annotations
    geom_text(
      data = df_annotations,
      aes(
        x = 3,
        y = ytxt,
        label = rd_label
      ),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 1,
      size = 4,
      colour = "black"
    ) +
    
    # Add eligibility labels only above the first facet
    geom_text(
      data = data.frame(
        outcome = factor(outcomes[1], levels = outcomes),
        x = c(-20, 20),
        y = Inf,
        label = c(
          "Earlier date of birth (ineligible)",
          "Later date of birth (eligible)"
        )
      ),
      aes(x = x, y = y, label = label),
      inherit.aes = FALSE,
      vjust = 1,
      size = 3.5
    ) +
    
    geom_smooth(
      data = subset(
        df_points,
        relative_month < 0
      ),
      method = "lm",
      se = FALSE,
      colour = "black"
    ) +
    
    geom_smooth(
      data = subset(
        df_points,
        relative_month > 0
      ),
      method = "lm",
      se = FALSE,
      colour = "black"
    ) +
    
    scale_x_continuous(
      breaks = seq(-12 * 15, 12 * 15, 6),
      limits = c(
        -ceiling(bandwidth),
        ceiling(bandwidth)
      )
    ) +
    
    scale_y_continuous(
      expand = expansion(mult = 0)
    ) +
    
    facet_wrap(
      vars(outcome),
      scales = "free_y",
      ncol = 1,
      labeller = as_labeller(outcome_labels)
    ) +
    
    labs(
      x = paste0(
        "Month of birth relative to",
        format(dob_threshold_date, "%e %B %Y"),
        ")"
      ),
      y = glue::glue(
        "Probability of a new diagnosis over a {time_horizon} year follow-up period (%)"
      )
    ) +
    
    scale_fill_gradient(
      low = "white",
      high = "grey50",
      limits = c(0, 1)
    ) +
    
    guides(fill = "none") +
    
    theme_classic() +
    theme(
      strip.background = element_blank(),
      strip.text = element_text(face = "bold", hjust = 0)
    )
  
  if (!is.null(facet_limits)) {
    plot <- plot + geom_blank(
      data = facet_limits,
      aes(x = 0, y = y),
      inherit.aes = FALSE
    )
  }
  
  # Save plot ----
  outcomes_file <- paste(
    outcomes,
    collapse = "-"
  )
  
  ggsave(
    filename = file.path(
      output_dir,
      glue::glue(
        "scatter_{rd}_{outcomes_file}.png"
      )
    ),
    plot = plot,
    height = 210,
    width = 1.5 * 210,
    units = "mm",
    dpi = 600,
    scale = 0.8
  )
  
  # Return plot ----
  return(plot)
}