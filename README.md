# Money Buys the Seed: NIL Spending, Star Power, and March Madness in Men's College Basketball

Independent study (Fall 2026), Duke University. Student: Varun Mittal. Advisors: Prof. Rebecca Steorts (Statistical Science) and Prof. Molly Goldwasser (Public Policy / Education).

**Final paper:** [`paper/paper.pdf`](paper/paper.pdf) (source: `paper/paper.Rmd`).

This project continues the Spring 2026 paper *Priced Before the Draft* (in `LastProject/`), which explored whether individual players' NIL valuations signal how they go on to perform as professionals. The Fall project zooms out from players to **teams** and asks three questions:

1. **Spending.** Do programs with bigger NIL budgets build better teams and go further in the NCAA tournament?
2. **Distribution.** Is a roster built around one or two highly valued stars different from one that spreads the money evenly?
3. **Policy.** What happens to the smaller programs that develop players who then leave for bigger ones?

> **Status (2026-12-07):** final paper complete. The 2027 forecast was frozen on 2026-11-22 and will be scored after the 2027 tournament.

> **Data honesty.** Every number is one of three tiers: **(1) reported** (EADA filings, tournament results, ratings, player records), **(2) market estimates** (The Sideline, On3), **(3) our imputations**: the 60 missing team budgets and the within-roster player split, built with the help of an LLM (Claude, by Anthropic) from team strength and player stats. Tier 3 is modeled, not observed, and every main result is also shown without it.

---

## Main findings

**Headline: NIL money buys a better team, and that is how it pays off in March. Beyond the seed it earns, a bigger budget shows no detectable March advantage. Teams with a highly valued star, however, go further than their seed predicts. Separately, power programs now rely much more on players developed by smaller schools, and we propose a development fee to compensate them.**

### 1. Money buys a better team (all of D1, 2025-26)
- Each doubling of a program's NIL budget goes with about **+3.7 points of adjusted efficiency margin**, comparing teams within the same conference (95% interval 2.7 to 4.8).
- The estimate stays at +3.7 after dropping the 60 imputed budgets, the four hindsight-flagged teams, or both.
- **Measurement error makes it stronger, not weaker.** The measurement-error model gives +3.2 before correction (it compares power vs. non-power programs and always treats imputed budgets as uncertain), +4.4 if the estimates are typically off by a factor of 1.4, and +6.5 at σᵤ = 0.75 (`figures/07_measurement_error_sensitivity.png`).
- **Persistence:** controlling for last season's rating, the effect is +2.1 per doubling in one season and about +5.1 in the long run.

### 2. Money buys the seed, not March (68 tournament teams, 2026)
- One doubling is worth about **1.8 seed lines** through team strength (`results/m4_what_a_dollar_buys.csv`). These cost figures apply the average effect to every program; an early check suggests the gain is smaller below about $3M.
- Holding seed fixed, the budget barely separates teams: P(effect > 0) = 0.72. That small edge rests on four teams (Houston, Florida, Tennessee, Michigan) whose Sideline notes cite their tournament runs. Without them, P(effect > 0) = 0.49. The heavy-tailed robit model also puts it at zero (P = 0.45) (`figures/06_tourney_budget_effect_sample_checks.png`).

### 3. Stars beat their seed (2022-2026, real On3 data, 340 team-seasons)
- Teams with a player on On3's pre-Selection-Sunday NIL top-100 reach the Sweet 16 far more often than teams on the **same seed line**: **56% vs 30% for a 4 seed** (ordered robit; `figures/08_star_effect_2022_2026.png`).
- The star effect survives controlling for pre-tournament strength as well as seed (0.63, 95% interval 0.21 to 1.09, P > 0 = 0.999).
- Depth matters more than one superstar: each additional top-100 player goes with a deeper run (P > 0 = 1.00); a top-25 player adds less and is uncertain (P > 0 = 0.92).
- All five 2022-26 champions and 16 of 20 Final Four teams had a top-100 player (but so did 84% of 1-4 seeds, so we rely on the model).
- **Caveat:** On3 values mix talent with marketability, and from 2025 on only the rank is visible. A "star" here means a player the NIL market prices highly.

### 4. Checking against real spending: federal EADA filings (3,152 program-seasons, 2017-2025)
- **The estimates are believable.** The Sideline's 2025-26 budgets have a **0.88 log correlation** with each school's 2024-25 reported men's basketball spending (284 programs). Our imputed budgets fit no worse (typical miss 0.67 vs 0.79 log2) (`figures/14_sideline_vs_eada.png`).
- **Within-program effect:** when a program raises its own spending, it improves by **+3.1 SRS per doubling** (about +4.5 adjEM; 95% interval 2.2 to 4.0). Comparing across programs gives +7.2, so most of the raw link is rich programs already being good. The slope is slightly smaller after NIL (3.5 → 3.0).
- **March, eight tournaments:** a 4 seed spending 2x the median reaches the Sweet 16 50% vs 43% (+6.9 pts, 90% interval 1.4 to 12.4), but the edge disappears once team quality is controlled.
- This is program spending, not NIL. It supports the NIL results but cannot confirm them.

### 5. Policy: who pays for player development? (real player records, no NIL estimates)
- **Players are moving up more often.** Power-conference minutes played by players in their first season after moving up from a non-power program rose from **5% in 2017-18 to 24% in 2025-26** (217 players from 140 programs in 2025-26) (`figures/17_moving_up.png`).
- **Smaller programs are losing their best players.** Among good non-power players (BPM ≥ 4) who played D1 again, 92% stayed put after 2016-17; after 2023-24, 53% did and 37% moved to a power program. Only 10% of below-average movers went up, vs 59% of those with BPM 2-6 (`figures/16_transfer_pipeline.png`).
- **The gap in resources is growing.** Median power-conference spending rose 48% from 2019 to 2025 ($9.5M → $14.1M), vs 21% elsewhere ($2.2M → $2.6M) (`figures/13_arms_race_eada.png`).
- **Proposal: a development fee.** When a player moves from a non-power to a power program, the receiving school pays the previous school a fixed fee tied to the cost of development, following FIFA training compensation and the *Bernard* decision. At $150,000 per player, 2025-26 moves would have sent about $33M to 140 programs (about 3% of median power-program spending).
- **Caveats:** the rise began before NIL and coincides with looser transfer rules, so the data cannot separate the two. The fee could shift costs onto players and could face legal challenges; we have not estimated how schools would respond.

### 6. Pre-registered 2027 forecast
Frozen 2026-11-22, before conference play: four hypotheses (`results/m5_forecast_protocol.txt`, also reproduced in the paper's appendix) and team projections (`results/m5_forecast_2027.csv`, `figures/12_forecast_2027.png`). To be scored after the 2027 tournament.

### Exploratory analyses not in the paper
The repository also contains earlier spending-cap, spending-floor and marginal-dollar analyses (`figures/09-11`, `results/m4_cap_counterfactual*`, `results/m5_marginal_dollar.csv`, `results/m5_policy_levers.csv`) and a transfer-share-by-budget figure (`figures/15`). The cap and floor simulations assumed a constant gain per budget doubling, which the data did not support, so they were dropped from the paper and should not be read as findings.

### Diagnostics
- All headline coefficients have R-hat ≤ 1.03 and effective sample sizes in the hundreds to thousands.
- The t degrees-of-freedom parameter (a discrete nuisance parameter) mixes more slowly (R-hat up to 1.2); the coefficients of interest in those models have R-hat ≤ 1.01.

---

## Data and sources

| Source | What we use | Seasons | File(s) | Citation |
|---|---|---|---|---|
| **The Sideline** academic MBB NIL dataset (delivered 2026-10-21) | School-level men's basketball NIL estimate ("2025 School Estimates"), used as each team's 2025-26 budget; analyst notes per school; 2026-27 roster snapshot for the forecast | 2025-26, 2026-27 | `The_Sideline_*.xlsx` (not tracked), `data/clean/team_spend_2025_2026.csv` | The Sideline market estimate, dated 2026-10-05. |
| **Barttorvik T-Rank** | Pre-Selection-Sunday adjusted efficiency, barthag, minutes-weighted experience; player statistics 2015-16 to 2025-26 (minutes, BPM, recruiting rank, team) | 2016-2026 | `data/raw/barttorvik_pretourney_2022_2026.csv`, `data/raw/barttorvik_players/` (2016-2024), `data/raw/barttorvik_players_2024_25.csv`, `data/raw/barttorvik_players_2025_26.csv` | Torvik, B. *T-Rank College Basketball Ratings*, barttorvik.com. |
| **Sports-Reference College Basketball** | NCAA tournament results (seed, wins, round reached) and SRS ratings | 2017-2026 | `data/raw/tourney_results_2022_2026.csv`, `data/raw/tourney_results_2017_2021.csv`, `data/raw/sr_ratings_2017_2026.csv` | Sports Reference LLC, *College Basketball at Sports-Reference.com*, sports-reference.com/cbb. |
| **On3 NIL Valuations** via the **Internet Archive Wayback Machine** | (a) top-100 men's college basketball NIL rankings, last snapshot before each Selection Sunday (rank; dollar values for 2022-2024, mostly "Private" after); (b) 10 publicly reported 2025-26 valuations used as anchors; (c) the list archived 2026-11-16 for the 2027 forecast | 2022-2027 | `data/raw/on3_top100_preselection_2022_2026.csv`, `data/raw/on3_anchors_2025_26.csv`, `data/raw/on3_top100_2026_27_current.csv` | On3 Media, *NIL Valuations*, on3.com/nil/rankings, archived by the Internet Archive (web.archive.org). |
| **U.S. Dept. of Education EADA** (Equity in Athletics Disclosure Act) | Men's basketball total expenses, every D1 school (real, federally reported) | 2016-17 to 2024-25 | `data/raw/eada/eada_mbb_d1_2017_2025.csv`, crosswalk `data/raw/eada/eada_sr_crosswalk.csv`, panel `data/clean/eada_panel_2017_2025.csv` | U.S. Department of Education, Office of Postsecondary Education, *Equity in Athletics Data Analysis*, ope.ed.gov/athletics (accessed Nov 25, 2026). |

**The data files are not published in this repository.** The paths above show where each file goes, and `results/` and `figures/` are included, so the paper re-knits without them. Data-collection scripts are in `scripts/data_collection/`. Live on3.com blocks automated requests, so On3 data comes only from archived pages. The full reference list, including legal and policy sources, is in the paper.

### What does *not* exist (and how we worked around it)
- **No public full-roster NIL data for past seasons.** A coverage test of archived On3 player pages found a value for only 16 of 80 rotation players (20%), and from 2024 on most valuations are marked "Private."
- **Workaround 1 (2025-26 only):** approximate player values by splitting each Sideline team budget across the Barttorvik roster. This is a modeled quantity, used only as a control.
- **Workaround 2 (2022-2026):** use the archived On3 top-100 list as a "does this team have an NIL star?" variable.
- **Workaround 3 (2017-2025):** use federally reported program spending (EADA) as a real-money check on the NIL estimates.

### Known data caveats
- The Sideline "2025" school file was compiled in fall 2026. Some notes cite later results (e.g. "Michigan 2026 national champions"), so a few budgets may embed hindsight. We flag four such teams (Houston, Florida, Tennessee, Michigan) and test without them.
- Sideline values are coarse (about 60 distinct values across 305 schools). Of those 305, Army, Navy and Air Force have no NIL budget and are left out of the models, leaving 302; 60 more D1 programs are imputed, for 362 in total.
- The Sideline "2022 Rough Estimates" sheet is 0.55 x the 2025 value, so it carries no independent 2022 information and is not used.

---

## Methodology (step by step)

### 1. Exploratory analysis — `scripts/eda/eda_team_spend.R`
Joins Sideline estimates to Barttorvik and tournament results with a hand-built name crosswalk (`scripts/approx/name_utils.R`). Outputs `data/clean/team_spend_2025_2026.csv` and EDA plots. Found the hindsight and coarseness issues above.

### 2. Building the 2025-26 team and player data — `scripts/approx/build_player_data.R`
- **Team budget** = Sideline estimate. 60 teams with no estimate get an imputed budget from `log(budget) ~ adjEM + power conference` (flag `team_budget_source`).
- **Player values:** players with a reported On3 2025-26 value are fixed at it. The rest of the budget is split in proportion to a weight = playing time x production (BPM) x recruiting percentile x On3 rank. Caps: 40% of budget for On3 top-10 players, otherwise 30% and $3.5M.
- Outputs `data/clean/player_data.csv` (4,978 players) and `data/clean/team_data_2025_26.csv` (365 teams). Every row carries `nil_source` / `team_budget_source` flags.

### 3. Bayesian models (hand-coded Gibbs samplers) — `scripts/bayes/samplers.R`
Following Hoff (2009) and Prof. Steorts's STA 360/602 course materials.

| Sampler | Model | Reference |
|---|---|---|
| `gibbs_lm` | Semi-conjugate normal linear regression | Hoff (2009) ch. 9 |
| `gibbs_hier` | Regression with conference random intercepts | Hoff ch. 8, 11 |
| `gibbs_oprobit` | Ordered probit via latent-variable data augmentation | Albert & Chib (1993); Hoff ch. 12 |
| `gibbs_oprobit_ext` | Ordered probit **or ordered robit** (Student-t link as a normal scale mixture; degrees of freedom fixed or learned on a grid), with optional **errors-in-variables** covariate | Albert & Chib (1993); Liu (2004); Gustafson (2004); Richardson & Gilks (1993) |
| `gibbs_hier_me` | Hierarchical regression with an errors-in-variables covariate | as above |

Every sampler was checked on simulated data before use. All models run 4 chains; we report posterior mean, 95% interval, P(effect > 0), effective sample size and R-hat.

### 4. Main models, 2025-26 — `scripts/bayes/bayes_model2_2025_26.R`
- **M1 (all D1, n = 362):** adjusted efficiency margin ~ log2(budget) + top-player share + conference random intercepts.
- **M2 (tournament teams, n = 68):** ordered probit on round reached (First Four/R64, R32, Sweet 16, Elite 8+) ~ log2(budget) + top-player share + seed.

### 5. Robustness — `scripts/bayes/bayes_model3_robust_me.R`
- **Robust link:** M2 refit as an ordered robit, with the degrees of freedom learned from the data.
- **Measurement error:** true log2 budget treated as latent, observed = true + N(0, σᵤ²), for σᵤ in {0, 0.25, 0.5, 0.75, 1}. Imputed budgets always get extra error equal to the imputation residual sd.
- **Sample checks:** drop imputed budgets; drop the four hindsight teams; drop both.

### 6. Stars and what a doubling buys — `scripts/bayes/bayes_model4_stars_policy.R`
- **Stars across five tournaments (n = 340 team-seasons):** On3 top-100 players matched to tournament teams. Ordered robit on round reached ~ seed + star variable + minutes-weighted experience [+ adjEM].
- **What a doubling buys:** chains budget → adjEM → seed → P(Sweet 16), carrying the full posterior uncertainty.

### 7. Persistence and the 2027 forecast — `scripts/bayes/bayes_model5_policy_forecast.R`
Persistence model (adjEM 2026 ~ adjEM 2025 + log2 budget + power) and the frozen 2027 projections. This script also produces the exploratory cap/floor/marginal-dollar results that are not in the paper.

### 8. Real-spending check — `scripts/bayes/bayes_model6_eada_panel.R`
Validation of the Sideline estimates against EADA, the within-program panel (Mundlak hierarchical model, equivalent to two-way fixed effects), and the eight-tournament March model. Data built by `scripts/data_collection/build_eada_mbb.R` and `scripts/data_collection/eada_crosswalk.R`.

### 9. Policy: player movement — `scripts/policy_transfer_panel.R`, `scripts/bayes/transfers_policy.R`
Follows every D1 player from 2015-16 to 2025-26. A player is an incoming transfer if the last team he played for, in either of the two previous seasons, was a different one (the two-season lookback catches pre-2021 sit-out years). Power = ACC, Big Ten, Big 12, SEC, Big East, and the Pac-12 through 2023-24. Outputs `results/m7_transfer_panel.csv`, `results/m7_transfer_retention.csv`, `results/m6_transfer_*.csv`.

### 10. Charts — `scripts/viz/`
All figures share one visual system (`scripts/viz/theme_paper.R`). `story_2025_26.R` (figures 01-05), `results_robustness.R` (06-09), `policy_forecast.R` (10-16), `transfer_panel.R` (17). Saved to `figures/`.

---

## Reproducing

```r
# from the project root, in R (packages: dplyr, tidyr, ggplot2, readxl, coda, knitr, kableExtra, rmarkdown)
source("scripts/eda/eda_team_spend.R")              # needs the Sideline xlsx in the project root
source("scripts/approx/build_player_data.R")
source("scripts/bayes/bayes_model2_2025_26.R")
source("scripts/bayes/bayes_model3_robust_me.R")     # ~5 min
source("scripts/bayes/bayes_model4_stars_policy.R")
source("scripts/bayes/bayes_model5_policy_forecast.R")
source("scripts/bayes/bayes_model6_eada_panel.R")
source("scripts/bayes/transfers_policy.R")
source("scripts/policy_transfer_panel.R")
source("scripts/viz/story_2025_26.R")
source("scripts/viz/results_robustness.R")
source("scripts/viz/policy_forecast.R")
source("scripts/viz/transfer_panel.R")
rmarkdown::render("paper/paper.Rmd")                 # or click Knit in RStudio
```
Each script lists its inputs and outputs in its header. Posterior summaries land in `results/` (tracked); draws and logs in `output/` (not tracked). The raw Sideline spreadsheet is not in the repository.

## Repository layout
```
paper/           final paper (paper.Rmd -> paper.pdf)
data/raw/        collected inputs (Barttorvik, Sports-Reference, On3 archive, EADA)
data/clean/      analysis-ready tables built by the scripts
scripts/         data_collection, eda, approx, bayes, viz, and the transfer panel
results/         posterior summaries, forecast and protocol (CSV/TXT)
figures/         charts (01-17)
LastProject/     Spring 2026 paper "Priced Before the Draft"
```

---

## Progress log
- **2026-10-16/17** Scope narrowed to team-level basketball NIL vs March Madness.
- **2026-10-18** Collected tournament results and pre-tournament Barttorvik ratings, 2022-2026. On3 coverage test: archived player pages cover only 20% of rotation players.
- **2026-10-21/22** Received the Sideline dataset; EDA; found the hindsight and coarseness issues. First Bayesian models.
- **2026-10-24** Searched for historical roster NIL data (none public); scraped the archived On3 top-100 list for 2022-2026; built the approximated 2025-26 player dataset; main models.
- **2026-11-09** Robit and measurement-error models; sample checks; five-season star analysis; "what a doubling buys" chain.
- **2026-11-22** 2027 forecast frozen.
- **2026-11-25** Federal EADA panel (2017-2025) as a real-data check; persistence models; first full paper draft.
- **2026-12-04** Policy section rebuilt around player movement (2017-18 to 2025-26) and a development-fee proposal; cap/floor simulations dropped.
- **2026-12-07** Final paper.

## Next steps
1. **Score the 2027 forecast** after the tournament, using the rules in `results/m5_forecast_protocol.txt`.
2. **Let the budget effect vary by budget level** to test whether the gain really is smaller below about $3M.
3. **Model On3's 2022-2024 dollar values** (already collected) to test whether a star's price, not just presence on the list, predicts March.
4. **Use the 2025-26 EADA filings** (expected spring 2027), the first to include revenue-sharing payments to players.
5. **Separate NIL from transfer rules** by comparing men's basketball with sports that had the same transfer rules but less NIL money.
6. **Test the development fee:** how schools would respond, whether smaller programs would reinvest the fees, and whether players who move up end up better off.

## References
Full references are in the paper. Key methods references:
- Albert, J. H., & Chib, S. (1993). Bayesian analysis of binary and polychotomous response data. *JASA*, 88(422), 669-679.
- Gustafson, P. (2004). *Measurement Error and Misclassification in Statistics and Epidemiology.* Chapman & Hall/CRC.
- Hoff, P. D. (2009). *A First Course in Bayesian Statistical Methods.* Springer.
- Liu, C. (2004). Robit regression: a simple robust alternative to logistic and probit regression. In *Applied Bayesian Modeling and Causal Inference from Incomplete-Data Perspectives*, Wiley.
- Mundlak, Y. (1978). On the pooling of time series and cross section data. *Econometrica*, 46(1), 69-85.
- Richardson, S., & Gilks, W. R. (1993). Conditional independence models for epidemiological studies with covariate measurement error. *Statistics in Medicine*, 12, 1703-1722.
- Steorts, R. C. (2026). *Modern Bayesian Statistics: STA 360/602 course materials.* Duke University. github.com/resteorts/modern-bayes
