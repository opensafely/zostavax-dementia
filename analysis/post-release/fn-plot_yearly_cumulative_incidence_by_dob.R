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

  # save plot
  ggsave(
    km_plot,
    filename = glue("yearly_cumulative_incidence_by_dob_{event_name}.png"),
    path = output_dir,
    width = 10,
    height = 20,
    units = "cm"
  )
  
  return(km_plot)
}
