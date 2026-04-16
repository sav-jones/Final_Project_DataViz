#First question: Does starting blue or red side have the higher win rate?

library(tidyverse)

df <- read.csv("C:/Users/Sav/Desktop/Classes/DATA VIZ/League_of_Legends_Data - Sheet1 (1).csv")

#clean stuff
df$team <- tolower(trimws(df$team))
df$win_loss <- tolower(trimws(df$win_loss))

#make win_loss numeric
df$win_loss <- ifelse(df$win_loss == "win", 1,
                      ifelse(df$win_loss == "loss", 0, NA))

df$win_loss <- as.numeric(df$win_loss)

#remove bad things
df <- df %>% drop_na(win_loss, team)

df$team <- factor(df$team, levels = c("blue", "red"))

#side + winrate
side_winrate <- df %>%
  group_by(team) %>%
  summarise(win_rate = mean(win_loss), .groups = "drop")

ggplot(side_winrate, aes(x = "", y = win_rate, fill = team)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  scale_fill_manual(values = c(
    "blue" = "#1F8ACB", #riot blue
    "red" = "#C23B22" #riot red
  )) +
  geom_text(aes(label = scales::percent(win_rate)),
            position = position_stack(vjust = 0.5),
            color = "white") +
  labs(title = "Win Rate by Starting Side") +
  theme_void()


#Second Visual 
# Do longer games have larger gold differences?
library(tidyverse)

df <- read.csv("C:/Users/Sav/Desktop/Classes/DATA VIZ/League_of_Legends_Data - Sheet1 (1).csv")

#clean
df$team <- tolower(trimws(df$team))

#convert duration (HH:MM:SS to minutes)
df$game_duration <- as.numeric(as.difftime(df$game_duration, format="%H:%M:%S", units="mins"))

#total gold per team per match
team_gold <- df %>%
  group_by(match_id, team) %>%
  summarise(total_gold = sum(gold_earned, na.rm = TRUE), .groups = "drop")

#make sure each team shows up
match_gold <- team_gold %>%
  pivot_wider(names_from = team, values_from = total_gold)

#find gold difference
match_gold <- match_gold %>%
  mutate(gold_diff = blue - red)

#add duration, one per match
duration <- df %>%
  group_by(match_id) %>%
  summarise(game_duration = first(game_duration), .groups = "drop")

final <- left_join(match_gold, duration, by = "match_id")

#plot using ggplot
ggplot(final, aes(x = game_duration, y = gold_diff)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm") +
  labs(
    title = "Gold Difference vs Match Duration",
    x = "Match Duration (minutes)",
    y = "Gold Difference (Blue - Red)"
  ) +
  theme_minimal()


# Q3: Are there any champions picked for multiple roles? Which role has the higher win rate?

library(tidyverse)

df <- read.csv("C:/Users/Sav/Desktop/Classes/DATA VIZ/League_of_Legends_Data - Sheet1 (1).csv")

#clean champion, role and win_loss columns
df$champion <- trimws(df$champion)
df$role <- tolower(trimws(df$role))
df$win_loss <- tolower(trimws(df$win_loss))

#convert win_loss to numeric
df$win_loss <- ifelse(df$win_loss == "win", 1,
                      ifelse(df$win_loss == "loss", 0, NA))

df <- df %>% drop_na(win_loss, role, champion)

#find champs with multiple roles
flex_champs <- df %>%
  group_by(champion) %>%
  summarise(role_count = n_distinct(role)) %>%
  filter(role_count > 1)

#filter dataset
df_flex <- df %>%
  filter(champion %in% flex_champs$champion)

# filer flex ranked
flex_stats <- df_flex %>%
  group_by(champion, role) %>%
  summarise(
    win_rate = mean(win_loss),
    games = n(),
    .groups = "drop"
  )

#limits the number of champs to make the graph readable
top_flex <- flex_stats %>%
  group_by(champion) %>%
  summarise(total_games = sum(games)) %>%
  arrange(desc(total_games)) %>%
  head(6)

flex_stats <- flex_stats %>%
  filter(champion %in% top_flex$champion)

#plo using ggplot
ggplot(flex_stats, aes(x = role, y = win_rate, fill = role)) +
  geom_bar(stat = "identity") +
  facet_wrap(~ champion, scales = "free_x") +
  labs(
    title = "Multi-Role Champions: Win Rate by Role",
    x = "Role",
    y = "Win Rate"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Q4: Do teams that get first blood win more often?
library(tidyverse)

df <- read.csv("C:/Users/Sav/Desktop/Classes/DATA VIZ/League_of_Legends_Data - Sheet1 (1).csv")

#clean win_loss and first_blood
df$win_loss <- tolower(trimws(df$win_loss))
df$first_blood <- tolower(trimws(df$first_blood))

#make win_loss numeric
df$win_loss <- ifelse(df$win_loss == "win", 1,
                      ifelse(df$win_loss == "loss", 0, NA))

#first blood
df$first_blood <- ifelse(df$first_blood %in% c("true","yes","1"), 1,
                         ifelse(df$first_blood %in% c("false","no","0"), 0, NA))

df <- df %>% drop_na(win_loss, first_blood)

#win rate
fb_stats <- df %>%
  group_by(first_blood) %>%
  summarise(win_rate = mean(win_loss), games = n(), .groups = "drop")

fb_stats$first_blood <- factor(fb_stats$first_blood,
                               levels = c(0,1),
                               labels = c("No First Blood", "First Blood"))

#plot using ggplot
ggplot(fb_stats, aes(x = first_blood, y = win_rate, fill = first_blood)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(win_rate)),
            vjust = -0.5) +
  labs(
    title = "Impact of First Blood on Win Rate",
    x = "",
    y = "Win Rate"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
