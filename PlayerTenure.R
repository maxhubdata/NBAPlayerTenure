library(tidyverse)
library(survival)
library(ggsurvfit)
library(gtsummary)

draft <- readRDS("data/clean_draft.rds")
players <- readRDS("data/clean_players.rds")
never_played <- readRDS("data/never_played.rds")

tenure <- players |> 
  inner_join(draft,by = "player_id") |> 
  arrange(player_id,season_start) |> 
  group_by(player_id, player_name, draft_year, round, overall_pick, first_team, first_team_id) |> 
  summarise(
    left_team = match(TRUE, team_id!=first_team_id),
    tenure = if(is.na(left_team)) n_distinct(season_start)
             else n_distinct(season_start[seq_len(left_team-1)]),
    event = as.integer(!is.na(left_team)),
    .groups = "drop"
  ) |> 
  mutate(time = tenure+event)

tenure_all <- bind_rows(tenure,never_played)
  

count(tenure, time)

summary(tenure$tenure)
count(tenure, tenure == 0)

ggplot(tenure, aes(tenure, col="red"))+geom_histogram(binwidth = 1)

round1 <- tenure |> 
  filter(round==1)
summary(round1$tenure)

round2 <- tenure |> 
  filter(round==2)
summary(round2$tenure)

tenure |> filter(round==1) |> select(tenure) |> summary()

km <- survfit2(Surv(time,event) ~ round, data=tenure) |> 
  ggsurvfit() +
  labs(x = "Years of Tenure", y = "Overall Survival Probability") +    
  add_confidence_interval()

km_all <- survfit2(Surv(time,event) ~ round, data = tenure_all) |> 
  ggsurvfit() +
  labs(x = "Years of Tenure", y = "Overall Survival Probability") +    
  add_confidence_interval()

km_tbl <- survfit2(Surv(time, event) ~ round, data = tenure) |> 
  tbl_survfit(probs=0.5)

km_all_tbl <- survfit2(Surv(time, event) ~ round, data = tenure_all) |> 
  tbl_survfit(probs=0.5)

logrank <- survdiff(Surv(time,event)~round, data=tenure)

logrank_all <- survdiff(Surv(time,event) ~ round, data=tenure_all)



cox_fit <- coxph(Surv(time, event) ~ I(overall_pick/10) + draft_year + strata(round), data = tenure)

summary(cox_fit)

cox_fit_all <- coxph(Surv(time,event) ~ I(overall_pick/10)+draft_year+strata(round), data = tenure_all)

summary(cox_fit_all)

#Schoenfield Residuals Check
zph <- cox.zph(cox_fit)
zph
plot(zph)

zph_all <- cox.zph(coxfit_all)
zph_all
plot(zph_all)

#Journeyman Test
switch_rate <- players |> 
  group_by(player_id) |> 
  summarise(
    n_teams = n_distinct(team_id),
    n_seasons = n_distinct(season_start),
    .groups = "drop"
  ) |> 
  mutate(teams_per_season = n_teams/n_seasons) 

most_teams_per_season <- switch_rate |> filter(teams_per_season>1) |> arrange(desc(teams_per_season))

mean(switch_rate$n_seasons) #7.855
mean(switch_rate$n_teams) #3.925

journeyman_cutoff <- switch_rate |> 
  filter(n_seasons > 5) |> 
  pull(teams_per_season) |> 
  quantile(0.8)

journeyman_cutoff  

journeyman_players <- switch_rate |> 
  mutate(journeyman = if_else(n_seasons > 5,
         teams_per_season > journeyman_cutoff,
         NA))

stint_length <- players |> 
  group_by(player_id) |> 
  mutate(
    moved = team_id != lag(team_id,default=first(team_id)),
    stint_num = cumsum(moved)+1
  ) |> 
  group_by(player_id, stint_num, team_id) |> 
  summarise(
    first_season = min(season_start),
    seasons = n_distinct(season_start),
    .groups = "drop"
  ) |> 
  group_by(player_id) |> 
  mutate(
    completed = as.integer(stint_num < max(stint_num))
  ) |> 
  ungroup() |> 
  left_join(select(journeyman_players,player_id,journeyman), by = "player_id")
  
stints_grouped <- stint_length |> 
    mutate(
    stint_group = factor(pmin(stint_num,8))
    )

stints_grouped
