NBA Player Tenure Analysis - Part 1
================
Maxwell Hub
2026-12-20

## How long does an NBA player stay on the team that drafted them? (2000-2010)

<img src="images/rissacher_noise.png" width="1400" />

Methods: Kaplan-Meier, Log-Rank, Cox Proportional Hazards

### TLDR:

- How long do NBA players stay with their first team? Among 649 players
  drafted 2000-2010, the average player lasts 2.78 seasons (counting the
  115 players who never played as 0) on the team that drafted them.
  Moreover, first-round picks lasted longer than second-rounders with
  the median tenure of first-rounders being 3 seasons compared to
  second-rounders only having a median of 1 season.
- Does pick matter? Yes. Within a round, every pick after the first is
  associated with a 3% higher per-season risk of leaving. Among players
  who actually played in the NBA, the effect shrinks to 2%.
- Caveat: the all-players model violates proportional hazards, most
  likely because players who never played (115, mostly late picks) are
  coded as leaving at season 1, so the played-only estimate is the more
  reliable one.

Earlier this year the 2024 first overall draft pick Zaccharie Risacher
was traded by the Atlanta Hawks to the Dallas Mavericks. A \#1 draft
pick leaving or being traded by their team is certainly not unheard of…
*cough cough* Andrew Wiggins *cough cough*, but it did seem unusual. So
I, like a big nerd, decided to start the first of what I’m sure are to
be many analyses of NBA player tenure - in this one I aim to discover:

**a)** How long on average does an NBA player stay on the team they were
drafted to?

**b)** Does the average change based on the round or pick that they were
drafted at?

### Data used:

Before any actual analysis is conducted, here are the specifics of the
data being worked with:

- Source: NBA Stats API with the hoopR package
  - This data was cleaned using the ‘GettingRawDraftData.R’ and
    ‘CleanData.R’ scripts which can be found on my GitHub.
- Seasons: 2000-2010

Basic statistics about the data:

- 649 players were collected from the dataset.
- 115 players (~17.7%) never played a single NBA game.
- 150 players (~23.1%) were draft night trades.
  - **NOTE**: All players will be analysed with the team they first
    played for being their “first team”, NOT the team they were drafted
    by.
- In total 454 players (~70%) played for more than one team.

### Defining Tenure:

Time for tenure is measured in seasons. A player’s tenure ends when they
leave their team, either through retiring from NBA play or playing for a
different team. The first season that is played counts as the first
season of their tenure - meaning oversea stashes are not accruing years
of tenure while not playing in the league. Furthermore, all players who
never end up playing in the league will count as leaving at season 1 -
this way they can be factored into the survival data, leaving at season
0 is not intuitive!

``` r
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

tenure_all <- bind_rows(tenure,never_played) |> 
  select(-draft_team,-draft_team_id)
  
last_obs <- max(players$season_start)

last_season <- players |> 
  group_by(player_id) |> 
  summarise(
    last_season = max(season_start),
    .groups = "drop"
  )

tenure_exit <- tenure_all |> 
  left_join(last_season, by = "player_id") |> 
  mutate(
    left_league = event == 0 & !is.na(last_season) & last_season < last_obs,
    event2 = as.integer(event == 1 | left_league),
    time2  = if_else(left_league, tenure + 1L, time)
  )
```

### How long do players stay? (by round)

**Table 1:** Mean and median player tenure by round

``` r
tenure_exit |> 
  group_by(round) |> 
  summarise(
    players = n_distinct(player_id),
    mean_seasons = round(mean(tenure),2),
    median_seasons = round(median(tenure),2),
  ) |> 
  knitr::kable()
```

| round | players | mean_seasons | median_seasons |
|------:|--------:|-------------:|---------------:|
|     1 |     323 |         4.03 |              3 |
|     2 |     326 |         1.54 |              1 |

What this table tells us is that the average length of time for a first
round draft pick to stay on the team they drafted them is 4.03 seasons -
which is ~2.5 seasons longer than a second round pick stays.

The median season counts give us a better idea of the typical longevity
of players - by weighing outlier players like Steph Curry less. In which
case, round 1 players typically stay 2 extra seasons compared to those
in round 2.

**Figure 1:** Distribution of player tenure by round

``` r
ggplot(tenure_exit, aes(tenure)) +
  geom_histogram(binwidth = 1, fill = "steelblue") +
  facet_wrap(~ round, labeller = label_both) +
  labs(x = "Seasons with drafting team", y = "Players")
```

![](NBA_Player_Tenure_Analysis_Part_1_files/figure-gfm/hist-1.png)<!-- -->

For a more precise view of an NBA players’ tenure trajectory, we can fit
the data to a Kaplan-Meier curve and use a log-rank test to see if round
*actually* affects the length of tenure.

**Figure 2:** Kaplan-Meier tenure curve by round

``` r
km_with_exits <- survfit2(Surv(time2, event2) ~ round, data = tenure_exit) |>
  ggsurvfit() +
  labs(x = "Seasons until first season off drafting team",
       y = "Share still with first team") +
  add_confidence_interval()
km_with_exits
```

![](NBA_Player_Tenure_Analysis_Part_1_files/figure-gfm/km%20round%20graph-1.png)<!-- -->

**FYI ON HOW TO READ THIS GRAPH**: Survival time is measured as the
season in which a player first appears off the drafting team, which is
tenure + 1 for players who left. A 50% survival time of 4 therefore
corresponds to a median of 3 completed seasons. This graph starts as
time (x) = 0 and survival rate (y) = 100. Every season the curve
“updates” and calculates a new likelihood of survival based on how many
players had an event occur (their tenure ending) compared to how many
still have not had an event occur. The shaded area around the survival
curves is a 95% confidence interval - basically meaning under repeated
random samples of these drafts, 95% of intervals built this way would
contain the true value.

**Why use a Kaplan-Meier curve**: Typically, Kaplan-Meier curves are
useful for dealing with censoring - but that is not particularly
relevant here because the only censored player is Steph Curry. Because
there is almost no censoring, I am instead using it to provide a better
understanding of change in tenure between years.

**Table 2:** Kaplan-Meier 50% survival time

``` r
km_with_exits_tbl <- survfit2(Surv(time2, event2) ~ round, data = tenure_exit) |> 
  tbl_survfit(probs=0.5)
km_with_exits_tbl
```

<div id="vckwbvxohm" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#vckwbvxohm table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#vckwbvxohm thead, #vckwbvxohm tbody, #vckwbvxohm tfoot, #vckwbvxohm tr, #vckwbvxohm td, #vckwbvxohm th {
  border-style: none;
}
&#10;#vckwbvxohm p {
  margin: 0;
  padding: 0;
}
&#10;#vckwbvxohm .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#vckwbvxohm .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#vckwbvxohm .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#vckwbvxohm .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#vckwbvxohm .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#vckwbvxohm .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#vckwbvxohm .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#vckwbvxohm .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#vckwbvxohm .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#vckwbvxohm .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#vckwbvxohm .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#vckwbvxohm .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#vckwbvxohm .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#vckwbvxohm .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#vckwbvxohm .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#vckwbvxohm .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#vckwbvxohm .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#vckwbvxohm .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#vckwbvxohm .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#vckwbvxohm .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#vckwbvxohm .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#vckwbvxohm .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#vckwbvxohm .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#vckwbvxohm .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#vckwbvxohm .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#vckwbvxohm .gt_left {
  text-align: left;
}
&#10;#vckwbvxohm .gt_center {
  text-align: center;
}
&#10;#vckwbvxohm .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#vckwbvxohm .gt_font_normal {
  font-weight: normal;
}
&#10;#vckwbvxohm .gt_font_bold {
  font-weight: bold;
}
&#10;#vckwbvxohm .gt_font_italic {
  font-style: italic;
}
&#10;#vckwbvxohm .gt_super {
  font-size: 65%;
}
&#10;#vckwbvxohm .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#vckwbvxohm .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#vckwbvxohm .gt_indent_1 {
  text-indent: 5px;
}
&#10;#vckwbvxohm .gt_indent_2 {
  text-indent: 10px;
}
&#10;#vckwbvxohm .gt_indent_3 {
  text-indent: 15px;
}
&#10;#vckwbvxohm .gt_indent_4 {
  text-indent: 20px;
}
&#10;#vckwbvxohm .gt_indent_5 {
  text-indent: 25px;
}
&#10;#vckwbvxohm .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#vckwbvxohm div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <thead>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="label"><span class='gt_from_md'><strong>Characteristic</strong></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_1"><span class='gt_from_md'><strong>50% Percentile</strong></span></th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="label" class="gt_row gt_left">round</td>
<td headers="stat_1" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    1</td>
<td headers="stat_1" class="gt_row gt_center">4.0 (4.0, 5.0)</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    2</td>
<td headers="stat_1" class="gt_row gt_center">2.0 (2.0, 2.0)</td></tr>
  </tbody>
  &#10;</table>
</div>

This table shows that there is 95% confidence that the median survival
time of first round draft picks is approximately 3 to 4 completed
seasons. Likewise, there is 95% confidence that the median survival time
of second round draft picks is 1 season.

**Table 3:** Log-rank test for round significance

``` r
logrank_exits <- survdiff(Surv(time2,event2) ~ round, data=tenure_exit)

logrank_table <- tidy(logrank_exits) |>
  mutate(
    chisq = logrank_exits$chisq,
    df = length(logrank_exits$n) - 1,
    p_value = ifelse(
      pchisq(logrank_exits$chisq, df, lower.tail = FALSE) < 0.001,
      "<0.001",
      round(pchisq(logrank_exits$chisq, df, lower.tail = FALSE), 3)
    )
  )

knitr::kable(logrank_table)
```

| round |   N | obs |      exp |    chisq |  df | p_value |
|:------|----:|----:|---------:|---------:|----:|:--------|
| 1     | 323 | 322 | 445.7348 | 162.5793 |   1 | \<0.001 |
| 2     | 326 | 326 | 202.2652 | 162.5793 |   1 | \<0.001 |

From looking at both Figure 2 and Table 2, it becomes obvious that the
survival curves between rounds differ significantly. However, to show it
mathematically we have to run the log-rank test - its results are shown
in Table 3. The two most important numbers from the table are the Chi
Squared value of 163 and the p value of \<2e-16 (which is too small to
be shown in numerical form so instead its “\<0.001”). The Chi Squared
value is the sum of squared scaled deviation from what is expected - it
being much larger than the 1 degree of freedom suggests the two curves
differ. The p-value is the likelihood of an event as extreme as what has
been shown occurring assuming the survival curves are the same. The
extremely low p-value and high chi-squared allow us to reject the
hypothesis that the curves are the same and thus it can confidently be
stated that round *does* have an effect on player tenure. First-round
picks had 322 exits against 446 expected if round didn’t matter, and
second-round picks had 326 against 202 expected.

### Does pick affect tenure?

``` r
tenure_exit_picks <- tenure_exit |> 
  mutate(
    pick_group = cut(
      overall_pick,
      breaks = c(0,10,20,30,40,50,60),
      labels = c("1-10","11-20","21-30","31-40","41-50","51-60")
    )
  )
```

To check if pick affects tenure, we will be separating the picks into
bins of every 10 picks (1-10, 11-20, etc.). This will allow us a higher
sample size per pick (10x) at the cost of not exactly saying whether
there is a significant difference between pick 13 and pick 15 - I
personally am okay with that.

**Table 4:** Mean and median player tenure by pick bin

``` r
tenure_exit_picks |> 
  group_by(pick_group) |> 
  summarise(
    players = n(),
    mean_seasons = round(mean(tenure),2),
    median_seasons = round(median(tenure),2),
  ) |> 
  knitr::kable()
```

| pick_group | players | mean_seasons | median_seasons |
|:-----------|--------:|-------------:|---------------:|
| 1-10       |     110 |         4.84 |              4 |
| 11-20      |     110 |         3.65 |              3 |
| 21-30      |     110 |         3.55 |              3 |
| 31-40      |     110 |         2.08 |              2 |
| 41-50      |     110 |         1.51 |              1 |
| 51-60      |      99 |         0.85 |              0 |

Table 4 seems to confirm intuition which suggests that teams are more
likely to hold on to their higher draft picks for longer - with picks
1-10 on average spending ~4 more seasons than their counterparts from
picks 51-60. The median of 0 in the 51-60 bin means most of those
players never played an NBA game, which ties into the never-played group
discussed below.

**Figure 3:** Kaplan-Meier tenure curve by pick bin

``` r
km_pick <- survfit2(Surv(time2, event2) ~ pick_group, data = tenure_exit_picks) |>
  ggsurvfit() +
  labs(x = "Seasons until first season off drafting team",
       y = "Share still with first team") +
  add_confidence_interval()
km_pick
```

![](NBA_Player_Tenure_Analysis_Part_1_files/figure-gfm/km%20pick%20graph-1.png)<!-- -->

Figure 3 is the same type of graph as Figure 2 except the survival
curves are modeled after the individual pick bins.

**Table 5:** Log-rank test for pick significance

``` r
logrank_pick <- survdiff(Surv(time2,event2) ~ pick_group, data=tenure_exit_picks)

logrank_pick_table <- tidy(logrank_pick) |>
  mutate(
    chisq = logrank_pick$chisq,
    df = length(logrank_pick$n) - 1,
    p_value = ifelse(
      pchisq(logrank_pick$chisq, df, lower.tail = FALSE) < 0.001,
      "<0.001",
      round(pchisq(logrank_pick$chisq, df, lower.tail = FALSE), 3)
    )
  )

knitr::kable(logrank_pick_table)
```

| pick_group |   N | obs |       exp |    chisq |  df | p_value |
|:-----------|----:|----:|----------:|---------:|----:|:--------|
| 1-10       | 110 | 109 | 179.47392 | 229.4811 |   5 | \<0.001 |
| 11-20      | 110 | 110 | 138.57274 | 229.4811 |   5 | \<0.001 |
| 21-30      | 110 | 110 | 136.05009 | 229.4811 |   5 | \<0.001 |
| 31-40      | 110 | 110 |  85.73768 | 229.4811 |   5 | \<0.001 |
| 41-50      | 110 | 110 |  67.36077 | 229.4811 |   5 | \<0.001 |
| 51-60      |  99 |  99 |  40.80480 | 229.4811 |   5 | \<0.001 |

Similarly to Table 3, the high chi square value and tiny p-value suggest
that we can be confident that there is a difference between the survival
curves of the different pick bins.

### How much does pick position impact tenure?

The Kaplan-Meier curves and log-rank test show that both pick and round
affect player tenure, but we have no clue to what extent they are
responsible. So, to estimate the degree to which pick position impacts
tenure, a Cox proportional hazards model can be used.

But first, a couple quick definitions: a hazard is the instantaneous
rate of an event occurring - in this case the rate at which a player
leaves at a given moment, among those still on the team; a hazard ratio
is the multiplier used to compare two hazards - in this case the factor
by which the risk of leaving in any given season is multiplied between
draft positions.

Secondly, a note on how to read a hazard ratio: 1.0 indicates that the
control group and treatment group had no difference; \>1.0 indicates
that the treatment group had a higher rate (ex. 1.13 means 13% higher);
\<1.0 indicates that the treatment group had a lower rate.

``` r
all_fit_cox <- coxph(Surv(time2,event2) ~ overall_pick +draft_year+strata(round), data = tenure_exit)

all_cox_pick_table <- tidy(all_fit_cox) |>
  mutate(
    term = recode_values(
      term,
      "overall_pick" ~ "Pick",
      "draft_year" ~ "Draft Year",
    ),
    hazard_ratio = exp(estimate),
    standard_error = all_fit_cox$std.error,
    p_value = ifelse(
      p.value < 0.001,
      "<0.001",
      as.character(round(p.value, 3))
    )
  )

knitr::kable(all_cox_pick_table)
```

| term       |  estimate | std.error | statistic |   p.value | hazard_ratio | p_value |
|:-----------|----------:|----------:|----------:|----------:|-------------:|:--------|
| Pick       | 0.0294272 | 0.0046346 |  6.349400 | 0.0000000 |     1.029864 | \<0.001 |
| Draft Year | 0.0057713 | 0.0129639 |  0.445179 | 0.6561904 |     1.005788 | 0.656   |

The tenure data was run through the aforementioned Cox proportional
hazards model with covariates being overall pick and draft year while
being stratified by round. Put simply, it’s measuring how much overall
pick affects risk of leaving the drafted team at any given season. Draft
year was also included as a covariate to check if the year the players
were drafted had any effect on tenure. Furthermore, the choice to
stratify based on round was because - as seen earlier - the round a
player was drafted in does affect tenure and thus first and second round
players have different baseline hazards. Stratifying allows picks to
only be compared within round.

A key value from this model is its hazard ratio of ~1.03 per pick, this
means that there is a 3% higher per-season risk of a player leaving
compared to the person before them. While this difference seems small at
first, due to the compounding nature of hazard ratios it can become
large quickly! For example, pick \#11 has a 34%\* higher risk of leaving
in any given season compared to pick \#1. However, this model violates
the proportional hazards assumption (see below). So treat it as an
average over time and rely on the played-only estimate.

\*\[1.03^10 = ~ 1.34\]

``` r
zph_all <- cox.zph(all_fit_cox)
zph_all
```

    ##              chisq df      p
    ## overall_pick 10.55  1 0.0012
    ## draft_year    1.35  1 0.2460
    ## GLOBAL       11.15  2 0.0038

``` r
plot(zph_all[1])
```

![](NBA_Player_Tenure_Analysis_Part_1_files/figure-gfm/cox%20all%20schoenfeld%20residuals-1.png)<!-- -->

Schoenfeld residuals are used to assess whether the proportional hazard
model violates the assumption that the hazard ratio holds constant over
time. A p-value beneath 0.05 is evidence against the assumption - thus
since the global p-value is 0.0038 and pick p-value is 0.0012, the model
has a hazard ratio that changes over time! This is not good and calls
into question the validity of the former cox table - however, this
discrepancy could also be due to including 115 players who never played
a single NBA game (because typically late picks are the ones who never
play, it makes pick a strong predictor of leaving at time 1)\*.

\*Evidence:

``` r
tenure_exit |>
  mutate(never = player_id %in% never_played$player_id) |>
  group_by(round) |>
  summarise(share_never_played = mean(never))
```

    ## # A tibble: 2 × 2
    ##   round share_never_played
    ##   <int>              <dbl>
    ## 1     1             0.0124
    ## 2     2             0.340

34% of players drafted in the second round never play as opposed to only
1.2% of first rounders.

To counteract this issue, we will rerun the Cox proportional hazards
model but only on players who have actually played in the NBA.

``` r
played_exit <- tenure_exit |> 
  filter(player_id %in% players$player_id)

played_fit_cox <- coxph(Surv(time2, event2) ~ overall_pick + draft_year + strata(round), data = played_exit)

played_cox_pick_table <- tidy(played_fit_cox) |>
  mutate(
    term = recode_values(
      term,
      "overall_pick" ~ "Pick",
      "draft_year" ~ "Draft Year",
    ),
    hazard_ratio = exp(estimate),
    standard_error = played_fit_cox$std.error,
    p_value = ifelse(
      p.value < 0.001,
      "<0.001",
      as.character(round(p.value, 3))
    )
  )

knitr::kable(played_cox_pick_table)
```

| term       |  estimate | std.error | statistic |   p.value | hazard_ratio | p_value |
|:-----------|----------:|----------:|----------:|----------:|-------------:|:--------|
| Pick       | 0.0204509 | 0.0051276 |  3.988368 | 0.0000665 |     1.020662 | \<0.001 |
| Draft Year | 0.0085506 | 0.0144146 |  0.593189 | 0.5530547 |     1.008587 | 0.553   |

When filtering only for players that have actually played in the league,
the hazard ratio decreases by ~0.01, meaning that there is only a 2%
higher per-season risk of a player leaving compared to the person before
them.

``` r
zph_played <- cox.zph(played_fit_cox)
zph_played
```

    ##              chisq df    p
    ## overall_pick 0.466  1 0.49
    ## draft_year   0.443  1 0.51
    ## GLOBAL       0.789  2 0.67

``` r
plot(zph_played[1])
```

![](NBA_Player_Tenure_Analysis_Part_1_files/figure-gfm/cox%20played%20schoenfeld%20residuals-1.png)<!-- -->

The model passes the Schoenfeld residuals check by showing each
covariate has a p-value greater than 0.05, showing that there is no
evidence that the hazard ratio of pick changes over time.

### Summary

Question **a)** How long on average does an NBA player stay on the team
they were drafted to?

Answer: Players in the first round on average stay 4.03 seasons with the
team that drafted them while second round players stay only 1.54
seasons. If you are interested in an all-encompassing average that does
not filter based on round then the mean would be 2.78 seasons (median: 2
seasons).

Question **b)** Does the average change based on the round or pick that
they were drafted at?

Answer: Yes, when factoring in only players who have played in the NBA
it is shown that within each round every pick past the first has a ~2%
higher risk of leaving the team that drafted them each season compared
to the pick before them. Also, the log-rank test that was run showed
that draft round - somewhat obviously - does have an effect on a
player’s tenure.

### Limitations

- Rookie-scale contracts guarantee many first-rounders a few seasons, so
  part of the round effect is contractual, not performance.
- “Leaving” lumps together trades, waivers, free agency and retirement.
- “First team” is the first team played for, not the draft team.
- Never-played players are coded as leaving at season 1, which is an
  assumption.
- Seasons are integers, so there are many ties. Also, mid-season trades
  may be attributed by season.
- Only Steph Curry is censored, so the censoring machinery is barely
  used.
- It only covers 2000-2010
- The played-only model selects on players who made the league
- These are associations, not causal effects, because pick reflects
  perceived player talent.
- The all-players model’s hazard ratio is an average over time, because
  it violates proportional hazards.

### Code and data

All code and data for this analysis are on GitHub:
[github.com/maxhubdata/NBAPlayerTenure](https://github.com/maxhubdata/NBAPlayerTenure)

To reproduce it, run the files in this order:

1.  `GettingRawDraftData.R`: pulls the raw draft and player data from
    the NBA Stats API with hoopR
2.  `CleanData.R`: cleans it and saves the `.rds` files in `data/`
3.  This report (`NBA_Tenure_Part1.Rmd`): reads those files and runs the
    analysis

### Next steps

Hopefully if you’ve come this far you are thinking “wow this guy is so
smart”, “is he as hot as he is funny?”, “He MUST be fun at parties” -
well jokes on you, I don’t get invited to parties. Kidding not kidding,
but more importantly, I will have more NBA data analyses on the way…
hopefully less technical and with more cool graphs and advanced metrics.

This is my first time posting anything like this and I would love any
feedback on all aspects of this - tell me how to improve!
