library(pacman)
pacman::p_load(httr, jsonlite, dplyr, ggplot2, purrr)

get_nov <- function(year) {
  url <- "https://archive-api.open-meteo.com/v1/era5"
  q <- list(
    latitude = 51.5074, longitude = -0.1278,
    start_date = sprintf("%d-11-01", year),
    end_date   = sprintf("%d-11-30", year),
    daily = "temperature_2m_mean",
    timezone = "Europe/London"
  )
  
  dat <- fromJSON(content(GET(url, query = q), "text"))$daily
  
  tibble(
    day   = as.integer(substr(dat$time, 9, 10)),
    tmean = dat$temperature_2m_mean,
    year  = factor(year)
  )
}

# Pick last 4 *complete* Novembers 
this_year <- as.integer(format(Sys.Date(), "%Y"))
years <- (this_year - 5):(this_year - 1)

nov <- map_dfr(years, get_nov)
# Plot 
ggplot(nov, aes(day, tmean, colour = year, linetype = year)) +
  geom_line(linewidth = 1) +
  stat_summary(
    fun = mean, geom = "line",
    aes(group = 1),
    colour = "black", linewidth = 1.3,
    show.legend = FALSE
  ) +
  scale_colour_brewer(palette = "Blues") +
  scale_linetype_manual(values = c("solid","dashed","dotdash","twodash","longdash")) +
  labs(
    title = "London – Daily Mean Temperature in November (Last 5 Years)",
    subtitle = "Black line is the average temperature",
    x = "Day of November", y = "Mean Temperature (°C)"
  ) +
  theme_minimal(base_size = 14)