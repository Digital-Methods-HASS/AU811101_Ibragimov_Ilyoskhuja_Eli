library(tidyverse)
library(scales)

#load datasets
sf  <- read_csv("data/san_francisco.csv", show_col_types = FALSE) |>
  rename(date = observation_date, index_sf = ATNHPIUS41884Q)

dal <- read_csv("data/dallas.csv", show_col_types = FALSE) |>
  rename(date = observation_date, index_dallas = ATNHPIUS19124Q)

#combining datasets
combined <- full_join(dal, sf, by = "date") |> 
  arrange(date)

#normalize both series to 1980 q1 = 100

base_sf <- combined$index_sf[1]
base_dal <- combined$index_dallas[1]

combined <- combined |>
  mutate(
    sf_norm = index_sf / base_sf * 100,
    dal_norm = index_dallas / base_dal * 100
  )

#reshape to long format for ggplot

long_df <- combined |> 
  select(date, sf_norm, dal_norm) |> 
  pivot_longer(cols = c(sf_norm, dal_norm),
               names_to = "city", values_to = "index_norm") |> 
  mutate(city = recode(city,
                       sf_norm = "San Francisco",
                       dal_norm = "Dallas"))

#plot a: tracjetories
p1 <- ggplot(long_df, aes(x= date, y = index_norm, color = city)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("San Francisco" = "#1b4f72")) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Housing Price Growth: SF vs. Dallas (1980-2026)",
    subtitle = "All transactions house price index Q1 = 100",
    x = "Year", y = "Indexed Price (1980 Q1 = 100)",
    color = "Metro area",
    caption = "Source: FederalReserve Bank of St. Louis (FRED)"
  ) + 
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p1)
ggsave("housing_trajectories.png", p1, width = 9, height = 6, dpi =
         300)

#plot b: divergence ratio over time
##sf/dallas ratio - rising line = growing divergence

combined <- combined |> 
  mutate(divergence_ratio = sf_norm / dal_norm)

#scaling factor to map ratio (roughly 1-3) onto same visual
ratio.scale <- max(combined$sf_norm, na.rm = TRUE) / max(
  combined$divergence_ratio, na.rm = TRUE)

p2 <- ggplot(combined, aes(x = date)) +
  geom_line(aes(y = sf_norm, color = "San Francisco"), linewidth = 1) +
  geom_line(aes(y = dal_norm, color = "Dallas"), linewidth = 1) +
  geom_line(aes(y = divergence_ratio * ratio_scale, color = "Divergence Ratio (SF/Dallas)"),
            linewidth = 1, linetype = "dashed") +
  scale_y_continuous(
    labels = comma,
    name = "Indexed Price (1980 Q1 = 100)",
    sec.axis = sec_axis(~ . / ratio_scale, name = "SF / Dallas Ratio")
  ) +
  scale_color_manual(values = c("San Francisco" = "#1b4f72",
                                "Dallas" = "#c0392b",
                                "Divergence Ratio (SF/Dallas)" = "#6c3483")) +
  labs(
    title = "SF & Dallas Housing Trajectories with Divergence Ratio",
    subtitle = "Solid lines: normalized price index (left axis). Dashed line: SF/Dallas ratio (right axis)",
    x = "Year", color = "Series",
    caption = "Source: FRED, author's calculations"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p2)
ggsave("divergence_ratio.png", p1, width = 9, height = 6, dpi =
         30)

#ogive graph to show cumulative growth since 1980 Q1
combined <- combined |>
  mutate(
    sf_cum_growth_pct  = (sf_norm  / 100 - 1) * 100,
    dal_cum_growth_pct = (dal_norm / 100 - 1) * 100
  )

ogive_df <- combined |>
  select(date, sf_cum_growth_pct, dal_cum_growth_pct) |>
  pivot_longer(cols = c(sf_cum_growth_pct, dal_cum_growth_pct),
               names_to = "city", values_to = "cum_growth_pct") |>
  mutate(city = recode(city,
                       sf_cum_growth_pct  = "San Francisco",
                       dal_cum_growth_pct = "Dallas"))

p3 <- ggplot(ogive_df, aes(x = date, y = cum_growth_pct, color = city, fill = city)) +
  geom_area(alpha = 0.15, position = "identity") +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("San Francisco" = "#1b4f72",
                                "Dallas" = "#c0392b")) +
  scale_fill_manual(values = c("San Francisco" = "#1b4f72",
                               "Dallas" = "#c0392b")) +
  scale_y_continuous(labels = function(x) paste0(comma(x), "%")) +
  labs(
    title = "Cumulative Housing Price Growth Since 1980 (Ogive)",
    subtitle = "Cumulative % appreciation from 1980 Q1 baseline, SF vs. Dallas",
    x = "Year", y = "Cumulative % growth since 1980",
    color = "Metro Area", fill = "Metro Area",
    caption = "Source: FRED, All-Transactions House Price Index; author's calculations"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p3)
ggsave("ogive_cumulative_growth.png", p3, width = 9, height = 6, dpi = 300)

#decade level growth rates for findings/conclusive takeaway
combined <- combined |>
  mutate(year = as.numeric(format(as.Date(date),
    "%Y")), decade = floor(year/10)*10)

decade_growth <- combined |> 
  group_by(decade) |> 
  summarize(
    sf_start = first(sf_norm),
    sf_end = last(sf_norm),
    dal_start = first(dal_norm),
    dal_end = last(dal_norm),
  sf_growth_pct = round((sf_end / sf_start - 1) *
    100, 1),
  .groups = "drop")

print(decade_growth)
write.csv(decade_growth, "decade_growth_summary.csv")

#summary of findings/ proj report

cat("\n--- Summary of report text ---\n")
cat("Sf total growth (1980-2026):", round(last(combined$sf_norm), 1),
    "% of 1980 baseline\n")
cat("Dallas total growth (1980-2026):", round(last(combined$dal_norm), 1),
    "% of 1980 baseline \n")
cat("Peak divergence ratio:", round(max(combined$divergence_ratio, na.rm = TRUE), 2),
    "in", combined$date[which.max(combined$divergence_ratio)], "\n")