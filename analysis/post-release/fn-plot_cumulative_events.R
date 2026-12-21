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

plot_cumulative_events <- function(
  vaccine_name,
  threshold_year,
  group,
  group_name,
  time_horizon,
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
  df_km <- read_csv(
    file = fs::path(
      input_dir,
      glue("cumulative_incidence_{event_name}_{time_horizon}.csv")
    )
  ) |>
    mutate(
      group = .data[[group]]
    ) |>
    group_by(group)

  month_order <- c(
    "Jan",
    "Feb",
    "Mar",
    "Apr",
    "May",
    "Jun",
    "Jul",
    "Aug",
    "Sep",
    "Oct",
    "Nov",
    "Dec"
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
      cmlinc >= 0.05 &
        cmlinc <= 0.55 |
        group %in%
          c(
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

  # save plot
  ggsave(
    plot_km,
    filename = glue("cumulative_incidence_{event_name}_{time_horizon}.png"),
    path = output_dir,
    width = 15,
    height = 15,
    units = "cm"
  )
  
  return(plot_km)
}
