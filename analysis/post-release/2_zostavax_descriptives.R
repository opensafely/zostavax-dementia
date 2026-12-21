# load packages ----
library("tidyverse")
library("arrow")
library("here")
library("glue")
library("survival")

# ensure skim outputs do not wrap to new line
options(width = 200)

# run functions ----
source(here::here("analysis", "common_code", "utility.R"))
source(here::here("analysis", "common_code", "descriptives.R"))


# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# # table 1 style summary ----
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# 
# table_balance <- read_csv(fs::path(input_dir, "table_balance.csv"))
# 
# table_balance_wide <-
#   table_balance |>
#   pivot_wider(
#     id_cols = c(variable, variable_label, variable_level, variable_class),
#     names_from = eligibility,
#     names_sep = "_",
#     values_from = c(N_obs, N_nonmiss, n, prop_nonmiss, mean, sd, p10, p25, median, p75, p90),
#     names_vary = "slowest"
#   )
# 
# table_balance_keep_prior_dementia <- read_csv(fs::path(input_dir, "table_balance_keep_prior_dementia.csv"))
# 
#   # reformat to wide
#   table_balance_keep_prior_dementia_wide <-
#     table_balance_keep_prior_dementia |>
#     filter(!is.na(group1_level)) |>
#     pivot_wider(
#       id_cols = c(variable, variable_label, variable_level, context),
#       names_from = eligibility,
#       names_sep = "_",
#       values_from = c(N_obs, N_nonmiss, n, prop_nonmiss, mean, sd, p10, p25, median, p75, p90),
#       names_vary = "slowest"
#     )

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# Cumulative incidence of vaccination since index date ----
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #



plot_cumulative_events <- function(
  vaccine_name,
  threshold_year,
  group,
  group_name,
  time_horizon,
  event_name
){
  
  # select location of outputted files to import
  #input_dir <- here("output", vaccine_name, "descriptives", threshold_year)
  input_dir <- here("release", vaccine_name, "descriptives", threshold_year)
  
  # create output directory ----
  output_dir <- here("release", vaccine_name, "descriptives", threshold_year)
  fs::dir_create(output_dir)
  
  # define threshold dates ----
  if (threshold_year == "2013") {
    dob_threshold_date <- as.Date("1933-09-01")
    threshold_date <- as.Date("2013-09-01")
    end_date <- threshold_date + years(12) - days(1)
  }
  
  if (threshold_year == "2010") {
    dob_threshold_date <- as.Date("1933-09-01") + years(-3)
    threshold_date <- as.Date("2013-09-01") + years(-3)
    end_date <- threshold_date + years(12) - days(1)
  }
  
  if (threshold_year == "2016") {
    dob_threshold_date <- as.Date("1933-09-01") + years(3)
    threshold_date <- as.Date("2013-09-01") + years(3)
    end_date <- threshold_date + years(12) - days(1)
  }
  
  index_date <- threshold_date + months(5)
  
  # load data ----
  df_km <- read_csv(
    file = fs::path(input_dir, glue("cumulative_incidence_{event_name}_{time_horizon}.csv"))
  ) |>
    mutate(
      group = .data[[group]]
    ) |>
    group_by(group)
  
  month_order <- c(
    "Jan", "Feb", "Mar", "Apr", "May", "Jun",
    "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"
  )
  
  group_order <- unique(df_km[[group]]) |>
    tibble(group = _) |>
    mutate(
      month = match(str_sub(group, 1, 3), month_order),
      year = as.numeric(str_extract(group, "\\d{2}$"))
    ) |>
    arrange(year, month) |>
    pull(group)
  
  df_km <- df_km |>
    mutate(
      group = factor(.data[[group]], levels = group_order, ordered = TRUE)
    ) |>
    group_by(group)

  # add estimate at time zero (where cml_inc=0 - this helps with plotting)
  df_time0 <-
    df_km |>
    mutate(
      lagtime = lag(time, 1, 0), # assumes the time-origin is zero
    ) %>%
    group_modify(
      ~ add_row(
        .x,
        time = 0, # assumes time origin is zero
        lagtime = 0,
        cmlinc = 0,
        cmlinc.low = 0,
        cmlinc.high = 0,
        .before = 0
      )
    )
  
  # Label months that have intermediate cmlinc
  df_labels <- df_time0 |>
    group_by(group) |>
    slice_max(time, n = 1, with_ties = FALSE) |>
    ungroup() |>
    filter(
      cmlinc >= 0.05 & cmlinc <= 0.55 |
        group %in% c(
          levels(group)[1],
          levels(group)[nlevels(group)]
        )
    )
  
  # plot cumulative incidence of events up to the time horizon
  plot_km <-
    ggplot(df_time0, aes(group = group, colour = group, fill = group)) +
    geom_step(aes(x = time, y = cmlinc), direction = "vh") +
    geom_step(
      aes(x = time, y = cmlinc),
      direction = "vh",
      linetype = "dashed",
      alpha = 0.5
    ) +
    geom_rect(
      aes(xmin = lagtime, xmax = time, ymin = cmlinc.low, ymax = cmlinc.high),
      alpha = 0.1,
      colour = "transparent"
    ) +
    geom_text(
      data = df_labels,
      aes(
        x = time,
        y = cmlinc,
        label = group,
        colour = group
      ),
      inherit.aes = FALSE,
      hjust = -0.1,
      size = 3,
      show.legend = FALSE
    ) +
    scale_color_discrete() +
    scale_fill_discrete(guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.01))) +
    coord_cartesian(xlim = c(0, NA)) +
    labs(
      x = "Time",
      y = "Cumulative incidence",
      colour = group_name,
      fill = NULL,
      title = NULL
    ) +
    theme_minimal() +
    theme(
      axis.line.x = element_line(colour = "black"),
      panel.grid.minor.x = element_blank(),
      legend.position = "inside",
      legend.position.inside = c(.05, .95),
      legend.justification = c(0, 1),
    )

  print(plot_km)

  
  # save plot
  ggsave(
    plot_km,
    filename = glue("cumulative_incidence_{event_name}_{time_horizon}.png"),
    path = output_dir,
    width = 15,
    height = 15,
    units = "cm"
  )
  
}

# Cumulative uptake of Zostavax by age in months up to one year after the threshold date
# plot_cumulative_events("month_of_birth_fct", "Month of birth", 52*7, "Zostavax by month")

# report outcome rates by month_of_birth, at yearly snapshot dates ----
# use the "X_first_date_after" column as the event_date_col, or the "X_first_date_ever" column with a filter on the inputted data to ensure this event did not occur prior to baseline
plot_yearly_cumulative_incidence_by_dob <- function(
  vaccine_name,
  threshold_year,
  event_name
) {

  # select location of outputted files to import
  #input_dir <- here("output", vaccine_name, "descriptives", threshold_year)
  input_dir <- here("release", vaccine_name, "descriptives", threshold_year)
  
  # create output directory ----
  output_dir <- here("release", vaccine_name, "descriptives", threshold_year)
  fs::dir_create(output_dir)
  
  # define threshold dates ----
  if (threshold_year == "2013") {
    dob_threshold_date <- as.Date("1933-09-01")
    threshold_date <- as.Date("2013-09-01")
    end_date <- threshold_date + years(12) - days(1)
  }
  
  if (threshold_year == "2010") {
    dob_threshold_date <- as.Date("1933-09-01") + years(-3)
    threshold_date <- as.Date("2013-09-01") + years(-3)
    end_date <- threshold_date + years(12) - days(1)
  }
  
  if (threshold_year == "2016") {
    dob_threshold_date <- as.Date("1933-09-01") + years(3)
    threshold_date <- as.Date("2013-09-01") + years(3)
    end_date <- threshold_date + years(12) - days(1)
  }
  
  index_date <- threshold_date + months(5)
  
  # load data ----
  km_data <- read_csv(
    file = fs::path(
      input_dir,
      glue("yearly_cumulative_incidence_by_dob_{event_name}.csv")
    )
  )
  
  # plot rates at yearly snapshots
  km_plot <-
    ggplot(km_data) +
    geom_point(aes(x = month_of_birth, y = cmlinc)) +
    geom_vline(aes(xintercept = dob_threshold_date), linetype = "dashed") +
    geom_vline(aes(xintercept = as.Date("1942-09-01")), linetype = "dashed") +
    scale_x_date(
      name = "Date of birth",
      labels = ~ scales::label_date("%e %b %y")(.),
      breaks = dob_threshold_date + months(seq(-15, 15) * 12),
      guide = guide_axis(angle = 90)
    ) +
    facet_wrap(vars(year)) +
    scale_y_continuous(labels = scales::label_percent()) +
    labs(
      y = glue("Cumulative incidence"),
    ) +
    theme_bw()

  print(km_plot)

  # save plot
  ggsave(
    km_plot,
    filename = glue("yearly_cumulative_incidence_by_dob_{event_name}.png"),
    path = output_dir,
    width = 10,
    height = 20,
    units = "cm"
  )
  
}


# Cumulative incidence of outcomes by month of birth, up to 7 years after threshold

# # zostavax - start follow up immeidately after threshold
# plot_yearly_cumulative_incidence_by_dob(dob_threshold_date, "Zostavax")
# 
# # outcomes - start follow up from index date
# plot_yearly_cumulative_incidence_by_dob(dob_threshold_date, "Shingles")
# plot_yearly_cumulative_incidence_by_dob(dob_threshold_date, "Dementia")
# plot_yearly_cumulative_incidence_by_dob(dob_threshold_date, "Neuralgia")
# plot_yearly_cumulative_incidence_by_dob(dob_threshold_date, "All-cause death")
