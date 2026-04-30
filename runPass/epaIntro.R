install.packages("tidyverse")
install.packages("nflfastR")
install.packages("ggimage")
install.packages("gt")
install.packages("gtExtras")
library(tidyverse)
library(nflfastR)
library(ggimage)
library(gt)

#load pbp data
pbp21 <- load_pbp(2021:2023)

#check how many rows
nrow(pbp21)

#check header
pbp21 |> head()

#check columns
names(pbp21)

#select specific columns
pbp21 |> select(posteam, defteam, down, ydstogo, play_type, yards_gained)

#just runs and passes
pbp_rp <- pbp21 |>
  filter(pass == 1 | rush == 1) |>
  #get epa plays
  filter(!is.na(epa))

nrow(pbp_rp)

#best pats rusher
pbp_rp |>
  filter(posteam == "BAL", rush == 1, !is.na(rusher_player_name)) |>
  group_by(rusher_player_name) |>
  summarize(rushes = n(),
            epa_rush = mean(epa)) |>
  filter(rushes >= 10)|>
  arrange(-epa_rush)

#best pats qb
pbp_rp |>
  filter(posteam == "NYJ", !is.na(id)) |>
  group_by(id) |>
  summarize(name = first(name),
            plays = n(),
            epa_per_play = mean(epa),
            pass_attempts = sum(complete_pass + incomplete_pass, na.rm = T)) |>
  filter(plays >= 50, pass_attempts >= 10) |>
  arrange(-epa_per_play)

#compare pass and rush efficiency
pass_efficieny_21 <- pbp21 |>
  filter(season == 2023, pass == 1) |>
  group_by(posteam) |>
  summarize(passes = n(),
            pass_epa = mean(epa))
rush_efficiency_21 <- pbp21 |>
  filter(season == 2023, rush == 1) |>
  group_by(posteam) |>
  summarize(rushes = n(),
            rush_epa = mean(epa))

#join them
total_eff <- pass_efficieny_21 |>
  left_join(rush_efficiency_21, by = "posteam")

#look at colors dataset
View(teams_colors_logos)

#join the logos
total_eff <- total_eff |>
  left_join(teams_colors_logos, by = c("posteam" = "team_abbr"))

#make plot
total_eff |> 
  ggplot(aes(x = pass_epa, y = rush_epa)) +
  geom_hline(yintercept = mean(total_eff$rush_epa), linetype = "dashed") +
  geom_vline(xintercept = mean(total_eff$pass_epa), linetype = "dashed") +
  geom_smooth(method = "lm") +
  geom_image(aes(image = team_logo_espn), size = 0.05, asp = 16/9) +
  theme_bw() +
  labs(x = "EPA/pass",
       y = "EPA/rush",
       title = "EPA/pass and EPA/Rush in 2023",
       subtitle = "Regular season and playoffs included",
       caption = "By Tej Seth | @tejfbanalytics | M-FANS") +
  theme(plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))

#save the plot
ggsave('pass-rush-epa-23.png', width = 14, height = 10, dpi = "retina")

#rm(agg_21)
#rm(agg_22)
#rm(agg_23)

#qb agg
agg_22 <- pbp21 |> 
  mutate(yards_past_sticks = air_yards - ydstogo) |> 
  filter(season == 2022, down %in% c(3, 4), !is.na(passer_player_id)) |>
  group_by(passer_player_id) |> 
  summarize(name = first(name),
            passes_22 = n(),
            agg_22 = mean(yards_past_sticks, na.rm = T))

# Do the same thing for 2022
agg_23 <- pbp21 |> 
  mutate(yards_past_sticks = air_yards - ydstogo) |> 
  filter(season == 2023, down %in% c(3, 4), !is.na(passer_player_id)) |>
  group_by(passer_player_id) |> 
  summarize(passes_23 = n(),
            team = last(posteam), 
            agg_23 = mean(yards_past_sticks, na.rm = T))

#join them
agg_22_23 <- agg_22 |>
  left_join(agg_23, by = "passer_player_id") |>
  left_join(teams_colors_logos, by = c("team" = "team_abbr")) |>
  filter(passes_22 >= 100)

#make the gt table
agg_22_23 |>
  mutate(agg_22 = round(agg_22, 1),
         agg_23 = round(agg_23, 1),
         diff = agg_23 - agg_22) |>
  select(name, team_wordmark, agg_22, agg_23, diff) |>
  arrange(-diff) |>
  gt() |>
  cols_align(align = "center") |>
  gtExtras::gt_img_rows(team_wordmark) |>
  cols_label(name = "Quarterback",
             team_wordmark = "",
             agg_22 = "Late-Down YPS, 2022",
             agg_23 = "Late-Down YPS, 2023",
             diff = "Difference") |>
  gtExtras::gt_theme_espn()
