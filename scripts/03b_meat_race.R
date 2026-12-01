# scripts/03b_meat_race.R
# ACT 1 (presentation): animated "horse race" of U.S. meat supply by type
# (USDA ERS, boneless weight), 1909-2021.
#
# Input  : output/tables/ers_meat_by_type_1909_2021.csv (from 03_meat_ers.R)
# Outputs: output/figures/fig_03_meat_race_line.gif   (line race, used in slides)
#          output/figures/fig_03_meat_race_start.png  (1909 "place your bets" still)
#          output/figures/fig_03_meat_race_static.png (static twin for the report)
#          output/figures/fig_03_meat_race_bars.gif   (optional bar race; off by default)
# First time only: install.packages(c("gganimate", "gifski"))

source("R/helpers.R")
library(gganimate)
library(gifski)   # renderer for GIF output

make_bar_race <- FALSE   # TRUE to also render the bar chart race (slow, not used in slides)

# ---- INPUT ---------------------------------------------------------------
meat <- read_csv("output/tables/ers_meat_by_type_1909_2021.csv",
                 show_col_types = FALSE) |>
  pivot_longer(-year, names_to = "meat", values_to = "lbs")

# Four meats only. Fish is left out: its series ends before 2021 (its runner
# vanished before the finish) and its label sat on top of chicken's in 1909.
runners <- c("Beef", "Pork", "Chicken", "Turkey")
cols <- c(Beef = "#8c2d04", Pork = "#e08214", Chicken = "#2c7fb8", Turkey = "#7a7a7a")

race <- meat |>
  filter(meat %in% runners, !is.na(lbs)) |>
  mutate(meat = factor(meat, levels = runners)) |>
  arrange(meat, year)

stopifnot(nrow(race) > 0,                                   # labels match
          all(table(race$meat) == n_distinct(race$year)))   # every meat, every year

yr_min <- min(race$year)
yr_max <- max(race$year)

# Shared look so the still and the GIF match exactly
race_theme <- theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank())
race_x <- scale_x_continuous(limits = c(yr_min, yr_max + 12),   # room for labels
                             breaks = seq(1910, 2020, by = 20))
race_y <- scale_y_continuous(limits = c(0, max(race$lbs) * 1.05))
race_caption <- "Source: USDA ERS Food Availability Data. Values are supply, not intake."
race_ylab <- "Pounds per person per year (boneless weight)"

# ---- A. LINE RACE --------------------------------------------------------
p_line <- ggplot(race, aes(year, lbs, color = meat, group = meat)) +
  geom_line(linewidth = 1.1, alpha = 0.8) +
  geom_point(size = 3.5) +
  geom_text(aes(label = meat), hjust = -0.25, fontface = "bold", size = 5) +
  scale_color_manual(values = cols, guide = "none") +
  race_x + race_y +
  labs(title = "The U.S. meat race",
       subtitle = "Year: {round(frame_along)}",
       x = NULL, y = race_ylab, caption = race_caption) +
  race_theme +
  transition_reveal(year)

anim_line <- animate(
  p_line,
  nframes = 300, fps = 20,          # ~15 s of racing
  end_pause = 80,                   # hold the finish line ~4 s for talking
  width = 1000, height = 600, res = 120,
  renderer = gifski_renderer()
)
anim_save("output/figures/fig_03_meat_race_line.gif", anim_line)

# ---- 1909 still: "place your bets" ----------------------------------------
# Same scales, size and look as the GIF, so the slide cuts cleanly into the race.
start <- race |> filter(year == yr_min)

p_start <- ggplot(start, aes(year, lbs, color = meat)) +
  geom_point(size = 3.5) +
  geom_text(aes(label = meat), hjust = -0.25, fontface = "bold", size = 5) +
  scale_color_manual(values = cols, guide = "none") +
  race_x + race_y +
  labs(title = "The U.S. meat race",
       subtitle = paste0("Year: ", yr_min),
       x = NULL, y = race_ylab, caption = race_caption) +
  race_theme

ggsave("output/figures/fig_03_meat_race_start.png", p_start,
       width = 1000 / 120, height = 600 / 120, dpi = 120, bg = "white")

# Static twin for the PDF report / backup slide
ggsave("output/figures/fig_03_meat_race_static.png",
       ggplot(race, aes(year, lbs, color = meat)) +
         geom_line(linewidth = 1.1) +
         scale_color_manual(values = cols) +
         labs(x = NULL, y = race_ylab, color = NULL, caption = race_caption) +
         theme_minimal(base_size = 14),
       width = 9, height = 5.5, dpi = 300, bg = "white")

# ---- B. BAR CHART RACE (optional) ----------------------------------------
if (make_bar_race) {
  bars <- race |>
    group_by(year) |>
    mutate(rank = rank(-lbs, ties.method = "first")) |>
    ungroup()
  
  p_bar <- ggplot(bars, aes(x = rank, group = meat, fill = meat)) +
    geom_tile(aes(y = lbs / 2, height = lbs, width = 0.85)) +
    geom_text(aes(y = 0, label = meat), hjust = 1.1, size = 5, fontface = "bold") +
    geom_text(aes(y = lbs, label = round(lbs)), hjust = -0.2, size = 5) +
    scale_x_reverse() +
    scale_fill_manual(values = cols, guide = "none") +
    coord_flip(clip = "off") +
    labs(title = "The U.S. meat race: {closest_state}",
         x = NULL, y = race_ylab, caption = race_caption) +
    theme_minimal(base_size = 14) +
    theme(axis.text.y = element_blank(),
          panel.grid.major.y = element_blank(),
          plot.title = element_text(face = "bold"),
          plot.margin = margin(10, 40, 10, 90)) +   # room for left labels
    transition_states(year, transition_length = 3, state_length = 1) +
    ease_aes("cubic-in-out")
  
  anim_bar <- animate(
    p_bar,
    nframes = length(unique(bars$year)) * 4, fps = 20,
    end_pause = 80,
    width = 1000, height = 600, res = 120,
    renderer = gifski_renderer()
  )
  anim_save("output/figures/fig_03_meat_race_bars.gif", anim_bar)
}

message("03b_meat_race.R done")