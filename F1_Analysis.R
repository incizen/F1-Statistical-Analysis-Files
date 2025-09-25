library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(car)        
library(broom)      
library(lmtest)     
library(sandwich) 
library(rstatix)    
library(scales)     


df <- read_csv("winners_f1_1950_2025_v2.csv")

# Cleaning
df_clean <- df %>%
  mutate(
    date = as.Date(date),  #proper date
    year = as.integer(year),
    decade = (year %/% 10) * 10,  #decade variable
    winner_name = str_squish(winner_name),
    team = str_squish(team),
    laps = as.integer(laps),
    time_chr = as.character(time),  #converting time
    time_chr = if_else(is.na(time_chr) | time_chr == "", NA, time_chr),
    time_seconds = as.numeric(period_to_seconds(hms(time_chr)))
  )

# Descriptive Statistics
total_races   <- nrow(df_clean)
total_winners <- n_distinct(df_clean$winner_name)
total_teams   <- n_distinct(df_clean$team)

cat("Total races:", total_races, "\n")
cat("Unique winners:", total_winners, "\n")
cat("Unique teams:", total_teams, "\n")

# Wins by team
wins_team <- df_clean %>% count(team, sort = TRUE)
print(head(wins_team, 12))

# Calculate HHI
wins_summary <- wins_team %>% mutate(share = n / sum(n))
HHI <- sum((wins_summary$share)^2)
cat("HHI (Team Concentration):", HHI, "\n")

# Charts 

#Top 10 Teams
topN <- 10
plot_wins_team <- wins_team %>%
  slice_max(n, n = topN) %>%
  ggplot(aes(x = reorder(team, n), y = n)) +
  geom_col(fill = "steelblue") + 
  coord_flip() +
  labs(title = paste("Top", topN, "Teams by Wins"), x = "Team", y = "Wins")
ggsave("top_teams_wins.png", plot_wins_team, width = 8, height = 5)

# Distribution of Race Durations
df_time <- df_clean %>% filter(!is.na(time_seconds), !is.na(continent))

ggplot(df_time, aes(x = time_seconds / 3600)) +
  geom_histogram(bins = 40, fill = "darkred", alpha = 0.7) +
  labs(x = "Race Duration (hours)", title = "Distribution of Race Durations")
ggsave("duration_distribution.png", width = 8, height = 5)

# Boxplots by Continent
ggplot(df_time, aes(x = continent, y = time_seconds / 3600)) +
  geom_boxplot(fill = "orange", alpha = 0.6) +
  labs(x = "Continent", y = "Race Duration (hours)", title = "Race Durations by Continent") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("duration_by_continent.png", width = 8, height = 5)

# Duration vs Year
ggplot(df_time, aes(x = year, y = time_seconds / 3600)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(title = "Race Duration Over Time", x = "Year", y = "Duration (hours)")
ggsave("duration_trend.png", width = 8, height = 5)

# Duration ~ Year, Regression
lm1 <- lm(time_seconds ~ year, data = df_time)
summary(lm1)
confint(lm1, level = 0.95)

# Diagnostics
shapiro.test(resid(lm1)) #Normality test
bptest(lm1)                           
dwtest(lm1)  #Autocorrelation
coeftest(lm1, vcov = vcovHC(lm1, type = "HC3")) #Robust SE

# Duration by Continent ANOVA
leveneTest(time_seconds ~ continent, data = df_time) # variance assumption
aov1 <- aov(time_seconds ~ continent, data = df_time)
summary(aov1)
TukeyHSD(aov1)

# Effect size
anova_tab <- anova(aov1)
ss_total <- sum((df_time$time_seconds - mean(df_time$time_seconds))^2)
ss_between <- sum(anova_tab[,"Sum Sq"])
eta2 <- ss_between / ss_total
cat("Eta-squared:", eta2, "\n")

# Kruskal-Wallis
kruskal.test(time_seconds ~ continent, data = df_time)

# Team x Continent, Chi Square
K <- 6
top_teams <- wins_team %>% slice_max(n, n = K) %>% pull(team)

df_chi <- df_clean %>%
  mutate(team_group = ifelse(team %in% top_teams, team, "Other"))

ct <- table(df_chi$team_group, df_chi$continent)
chisq <- chisq.test(ct)
chisq_sim <- chisq.test(ct, simulate.p.value = TRUE, B = 2000)

cat("Chi-square test p-value:", chisq$p.value, "\n")
cat("Chi-square test (simulated) p-value:", chisq_sim$p.value, "\n")

