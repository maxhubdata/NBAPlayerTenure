NBA Player Tenure Analysis

How long does an NBA player stay with the team that drafted them? This project uses survival analysis on players drafted 2000-2010 to find out, and to see whether draft round and pick position change the answer.

Full write-up: NBA_Player_Tenure_Analysis_Part_1.md

Questions:
1. How long, on average, does an NBA player stay on the team they were drafted to?
2. Does that change with the round or pick they were drafted at?

Key Findings:
1. How long do NBA players stay with their first team? Among 649 players drafted 2000-2010, the average player lasts 2.78 seasons (counting the 115 players who never played as 0) on the team that drafted them. Moreover, first-round picks lasted longer than second-rounders with the median tenure of first-rounders being 3 seasons compared to second-rounders only having a median of 1 season.
2. Within a round, later picks leave sooner. Every pick after the first is associated with a 3% higher per-season risk of leaving. Among players who actually played in the NBA, the effect shrinks to 2%.
3. Caveat: the all-players model violates proportional hazards, most likely because players who never played (115, mostly late picks) are coded as leaving at season 1, so the played-only estimate is the more reliable one.

Methods:
1. Kaplan-Meier curves and log-rank tests, by round and by pick bin
2. Cox proportional hazards models, stratified by round, with Schoenfeld residual checks of the proportional hazards assumption
3. Tenure is measured in seasons. A player's tenure ends when they play for a different team or leave the league.

Data used:
1. NBA Stats API with the hoopR package
2. This data was cleaned using the ‘GettingRawDraftData.R’ and ‘CleanData.R’ scripts which can be found on my GitHub.
3. Seasons: 2000-2010

Repository Contents:
NBA_Player_Tenure_Analysis_Part_1_files/ - png files of all graphs and charts used
data/ - cleaned data
images/ - image for the beginning of the report
CleanData.R - cleans the raw data and saves the .rds files into data/
GettingRawDraftData.R - pulls raw draft data from the NBA Stats API
NBA_Player_Tenure_Analysis_Part_1.Rmd - The analysis report in RMarkdown
NBA_Player_Tenure_Analysis_Part_1.md - The knitted report
PlayerTenure.R - sketches of code for the report - not all of it was used in the final version, there are errors.

To reproduce, run the files in this order:
1. GettingRawDraftData.R: pulls the raw draft and player data from the NBA Stats API with hoopR
2. CleanData.R: cleans it and saves the .rds files in data/
3. NBA_Player_Tenure_Analysis_Part_1.Rmd: reads those files and runs the analysis
Run everything from the repository root so the relative paths (data/, images/) resolve.

Limitations:
1. Rookie-scale contracts guarantee many first-rounders a few seasons, so part of the round effect is contractual, not performance.
2. “Leaving” lumps together trades, waivers, free agency and retirement.
3. “First team” is the first team played for, not the draft team.
4. Never-played players are coded as leaving at season 1, which is an assumption.
5. Seasons are integers, so there are many ties. Also, mid-season trades may be attributed by season.
6. Only Steph Curry is censored, so the censoring machinery is barely used.
7. It only covers 2000-2010
8. The played-only model selects on players who made the league
9. These are associations, not causal effects, because pick reflects perceived player talent.
10. The all-players model’s hazard ratio is an average over time, because it violates proportional hazards.

Author:

Maxwell Hub (www.linkedin.com/in/maxuhub)
