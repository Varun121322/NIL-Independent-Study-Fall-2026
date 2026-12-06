# NIL and Men's College Basketball: Does Money Buy March?

Independent study (Fall 2026), Duke University. Student: Varun Mittal. Advisors: Prof. Molly Goldwasser (Public Policy / Education) and Prof. Rebecca Steorts (Statistical Science).
Long-run goal: a submission to the MIT Sloan Sports Analytics Conference.

This project continues the Spring 2026 paper *Priced Before the Draft* (in `LastProject/`), which studied whether individual NIL valuations price future pro performance. The Fall project zooms out from players to **teams**:

1. **Spending (Q1).** Do programs with bigger NIL budgets build better teams and go further in the NCAA tournament?
2. **Distribution (Q2).** Given a budget, does it matter whether the money is concentrated on one star or spread across the roster?
3. **Policy.** What do the answers imply for athletic directors and for the post-*House* revenue-sharing era (a capped, school-paid pool alongside collective/third-party NIL)?

> **Status (2026-11-25):** full paper draft in `paper/paper.Rmd` (renders to `paper/paper.pdf`). New since 11-09: a **real-data pillar** built from federal EADA filings (men's basketball spending, every D1 school, 2017-2025), which validates the NIL estimates and replicates the core results; persistence models; a policy-lever comparison (caps vs. taxes vs. floors); and a **pre-registered 2027 forecast** (`results/m5_forecast_protocol.txt`).

> **Data honesty.** Every number is one of three tiers: **(1) reported** (EADA filings, results, ratings), **(2) market estimates** (The Sideline, On3), **(3) our imputations**: the 60 missing team budgets and the within-roster player split, built with an AI assistant (Claude) from team strength and player stats. Tier 3 is modeled, not observed, and no claim rests on it alone.

---

## Findings so far

**Headline: NIL money buys regular-season strength, and that is how it pays off in March. Spending has no detectable "March bonus" beyond the seed it earns. Having a marketable star on the roster, however, goes with deeper runs than the seed predicts, across five tournaments.**

### 1. Money buys a better team (Q1, all of D1, 2025-26)
- Each doubling of a program's NIL budget goes with about **+3.7 points of adjusted efficiency margin**, even comparing teams within the same conference (95% interval 2.6 to 4.8; `results/m3_sample_checks.csv`).
- This holds after (a) dropping the 60 imputed budgets (+3.7), (b) dropping the four hindsight-flagged teams (+3.7), and (c) treating imputed budgets as properly uncertain (+3.2).
- **Measurement error makes it stronger, not weaker.** If the Sideline estimates are typically off by a factor of 1.4, the corrected slope is **+4.4** (3.0 to 5.7). At a factor of 2 it is +8.3 (`figures/07_measurement_error_sensitivity.png`). Noisy budgets attenuate the slope, so the naive +3.7 is a floor.

### 2. In March, the seed does the work (Q1, 68 tournament teams)
- Holding seed fixed, the budget effect on how far a team goes is small and uncertain: P(effect > 0) = 0.72 in the probit.
- **That small edge rests entirely on four teams**: Houston, Florida, Tennessee and Michigan. Their Sideline notes cite their 2025/2026 tournament runs, so their budgets may reflect hindsight. Without them, P(effect > 0) = 0.49 and the point estimate is 0.00 (`figures/06_tourney_budget_effect_sample_checks.png`).
- Tournament outcomes are heavy-tailed. The t-link model prefers very heavy tails (posterior mass 0.56 at 1 degree of freedom, i.e. Cauchy), and under it the budget effect is about zero (P > 0 = 0.45). The season's most surprising results were Iowa (9 seed, Elite 8), Texas (11, Sweet 16), Tennessee (6, Elite 8), Wisconsin (5, lost in R64) and High Point (12, R32) (`results/m3_surprising_runs.csv`).

### 3. What a doubling buys, end to end (Q1, actionable)
Chaining budget → efficiency → seed → Sweet 16 odds: one doubling ≈ +4.4 adjEM ≈ **1.8 seed lines** (`results/m4_what_a_dollar_buys.csv`).

| Current seed | Typical budget (cost of doubling) | P(Sweet 16) now | Gain from doubling (90% int.) | Cost per seed line | Cost per +1 pp of Sweet 16 odds |
|---|---|---|---|---|---|
| 2 | $8.8M | 46% | +15.5 pp (10.7 to 20.6) | $4.9M | $0.56M |
| 4 | $8.5M | 30% | +14.7 pp (9.0 to 21.2) | $4.7M | $0.58M |
| 6 | $11.2M | 18% | +10.6 pp (6.1 to 16.3) | $6.2M | $1.06M |
| 8 | $7.3M | 11% | +6.5 pp (3.6 to 10.1) | $4.0M | $1.12M |
| 10 | $5.0M | 6% | +3.7 pp (2.1 to 5.8) | $2.8M | $1.36M |

**Takeaway for an athletic director:** a tournament-probability point is roughly twice as cheap for a program already on the 2-4 seed line as for a bubble team. Seed lines themselves cost about $3-6M each. These figures assume the budget-to-efficiency slope is causal; they are a planning benchmark, not a guarantee.

### 4. Stars: same seed, deeper run (Q2, 2022-2026, real On3 data, 340 team-seasons)
- Teams with at least one player in On3's pre-Selection-Sunday NIL top-100 reach the Sweet 16 far more often than other teams on the **same seed line**: **78% vs 55% for a 1 seed, 56% vs 30% for a 4 seed, 23% vs 11% for an 8 seed** (ordered robit, controls for experience; `figures/08_star_effect_2022_2026.png`).
- The star coefficient survives controlling for pre-tournament adjusted efficiency on top of seed (0.63, 95% interval 0.21 to 1.09, P > 0 = 0.999). So the star is not just a marker of a team under-seeded by the committee.
- It is about **having marketable talent, not one mega-star.** Each additional top-100 player adds about 0.27 on the latent scale (P > 0 = 1.00). A top-25 star specifically adds less and is uncertain (P > 0 = 0.92).
- Raw numbers: teams with a star average +0.17 wins above their seed's norm; teams without average -0.12.
- **Caveat:** On3 valuations mix on-court talent with popularity and social following, and from 2025 on only the rank is visible. A star here means a player the NIL market prices highly, which is exactly the market signal the policy question is about.

### 5. Distribution within the 2025-26 roster (Q2, approximate data)
- A more concentrated split (+10 points of top-player share) goes with +5.2 adjEM across D1. This is **partly mechanical**, because the approximated player values are weighted by BPM. In the tournament model it is uncertain (P > 0 = 0.69). We do not lean on this; finding 4 is the cleaner test.

### 6. Policy: spending is concentrated; a cap would narrow, not close, the gap
- 2025-26 men's basketball NIL spending is about **$1.0B** across 362 D1 programs. It is very unequal (Gini 0.57). **Power-conference programs are 22% of teams but 61% of spending.** The top 25 programs account for 31% (`results/m4_spend_concentration.csv`).
- **Cap counterfactual:** a $3M cap on MBB NIL budgets (roughly men's basketball's slice of a $20.5M *House* revenue-sharing pool, if a school gives MBB about 15%) would cut the power vs non-power efficiency gap from **22.0 to 16.9 points**, about a quarter. A $5M cap closes about 11%; caps of $8M or more barely bind (`figures/09_cap_counterfactual.png`). This is an upper bound, since it treats the cross-sectional slope as causal.
- **Policy reading:**
  - The revenue-sharing cap limits only school-paid money. Collective and third-party NIL (reviewed by the NIL Go clearinghouse) is where the largest budgets sit. Unless that channel is constrained, the cap will do little for competitive balance.
  - Because a marketable star predicts March over-performance (finding 4), rules that shape how NIL concentrates on individual players may matter more for the tournament than rules on total team spend.

### 7. Real data: federal EADA filings (Tier 1, 3,152 program-seasons, 2017-2025)
- **The estimates track real spending.** The Sideline's 2025-26 budgets have a **0.88 log correlation** with each school's 2024-25 reported men's basketball expenses (284 programs). Our imputed budgets sit no further from the real filings (residual SD 0.67 vs 0.79 log2) (`results/m6_sideline_vs_eada.csv`, `figures/14_sideline_vs_eada.png`).
- **Within-program effect:** when a program raises its own reported spending, it improves by **+3.1 SRS per doubling** (2.2 to 4.0; Mundlak hierarchical model = two-way FE). Comparing across programs gives +7.2, so most of the raw correlation is rich programs being good. The within slope is slightly smaller after NIL (3.5 → 3.0, P(smaller) = 0.999) (`results/m6_within_program.csv`).
- **March, eight tournaments:** given seed, real spending adds a modest edge: a 4 seed spending 2x the median reaches the Sweet 16 50% vs 43% (+6.9 pp, 90% 1.4 to 12.4). Same before and after NIL. Gone once end-of-season SRS is controlled (`results/m6_tourney_s16_by_spend.csv`).
- **The arms race:** median power-conference MBB spending $9.5M (2019) → $14.1M (2025), +48%; everyone else $2.2M → $2.6M, +21%. Power/non-power median ratio 4.4 → 5.4 (`figures/13_arms_race_eada.png`).

### 8. Persistence and policy levers (`scripts/bayes/bayes_model5_policy_forecast.R`)
- Controlling for last season's adjEM, budget effect = **+2.1 per doubling** one season ahead; long-run **+5.1**.
- Diminishing returns: an extra $1M buys 4.4 adjEM at a $1M program, 0.3 at $20M (`figures/10_marginal_dollar.png`).
- 61% of power-conference MBB NIL spend sits above a 15% revenue-share slice ($3.1M): the House cap governs the smaller half of the market.
- Levers: a $3M cap closes 5.1 of the 22-pt gap by removing $438M; a $1.5M floor funded by a levy on >$5M programs closes 4.9 by moving $152M (`figures/11_policy_levers.png`, `results/m5_policy_levers.csv`).
- All five 2022-26 champions and 16 of 20 Final Four teams had an On3 top-100 player.

### 9. Pre-registered 2027 forecast
Frozen 2026-11-22: four hypotheses (`results/m5_forecast_protocol.txt`) and team projections (`results/m5_forecast_2027.csv`, `figures/12_forecast_2027.png`). Score after the 2027 tournament.

### Robustness and diagnostics
- All headline parameters: R-hat ≤ 1.07, ESS ≥ 300 for non-cutpoint parameters.
- The one weak spot is the tournament model under the largest assumed budget error (factor of 2), where the data barely identify the slope.
- The t degrees-of-freedom parameter (a discrete nuisance parameter) mixes more slowly: R-hat up to 1.16 in the 2022-2026 star model. The coefficients of interest there have R-hat ≤ 1.01.

---

## Data and sources

| Source | What we use | Seasons | File(s) | Citation |
|---|---|---|---|---|
| **The Sideline** academic MBB NIL dataset (delivered 2026-10-21) | School-level men's basketball NIL estimate ("2025 School Estimates"), used as each team's 2025-26 budget; analyst notes per school | 2025-26 | `The_Sideline_*.xlsx` (not tracked), `data/clean/team_spend_2025_2026.csv` | The Sideline market estimate, dated 2026-10-05. |
| **Barttorvik T-Rank** | Pre-Selection-Sunday adjusted offensive/defensive efficiency, barthag, WAB, minutes-weighted experience, talent; 2025-26 player box/advanced stats (minutes, BPM, recruiting rank) | 2022-2026 | `data/raw/barttorvik_pretourney_2022_2026.csv`, `data/raw/barttorvik_players_2025_26.csv`, `data/raw/barttorvik_players_2024_25.csv` (2024-25 player stats, downloaded by hand, used to track transfers) | Torvik, B. *T-Rank College Basketball Ratings*, barttorvik.com (accessed Oct 2026). |
| **Sports-Reference College Basketball** | NCAA tournament bracket results: seed, wins, round reached; team rotations | 2022-2026 | `data/raw/tourney_results_2022_2026.csv`, `data/raw/test_rotations_top8.tsv` | Sports Reference LLC, *College Basketball at Sports-Reference.com*, sports-reference.com/cbb (accessed Oct 2026). |
| **On3 NIL Valuations** via the **Internet Archive Wayback Machine** | (a) top-100 men's college basketball NIL rankings, last snapshot before each Selection Sunday (rank; dollar values for 2022-2024, mostly "Private" after); (b) 10 publicly reported 2025-26 valuations used as anchors | 2022-2026 | `data/raw/on3_top100_preselection_2022_2026.csv`, `data/raw/on3_anchors_2025_26.csv`, `data/raw/on3_coverage_test.csv` | On3 Media, *NIL Valuations*, on3.com/nil/rankings, archived by the Internet Archive (web.archive.org). |
| **U.S. Dept. of Education EADA** (Equity in Athletics Disclosure Act) | Men's basketball total expenses and revenues, every D1 school (real, federally reported) | 2016-17 to 2024-25 | `data/raw/eada/eada_mbb_d1_2017_2025.csv`, crosswalk `data/raw/eada/eada_sr_crosswalk.csv`, panel `data/clean/eada_panel_2017_2025.csv` | U.S. Department of Education, Office of Postsecondary Education, *Equity in Athletics Data Analysis*, ope.ed.gov/athletics (accessed Nov 25, 2026). |
| **Sports-Reference ratings and brackets, 2017-2021** | SRS for every D1 team 2017-2026; tournament results 2017-2021 | 2017-2026 | `data/raw/sr_ratings_2017_2026.csv`, `data/raw/tourney_results_2017_2021.csv` | as above |
| **On3 NIL top-100, 2026-27** | Archived 2026-11-16, for the 2027 forecast | 2026-27 | `data/raw/on3_top100_2026_27_current.csv` | as above |
| **House v. NCAA settlement** (policy context) | Revenue-sharing cap used to size the cap counterfactual | 2025-26 | — | *In re College Athlete NIL Litigation* (House v. NCAA), No. 4:20-cv-03919-CW (N.D. Cal.), settlement approved June 6, 2025. |

Data-collection scripts (Python, run with `python3 -I`) are in `scripts/data_collection/`. Live on3.com blocks automated requests, so On3 data comes only from archived pages.

### What does *not* exist (and how we worked around it)
- **No public full-roster NIL data for past seasons.** A coverage test of archived On3 player pages found a value for only 16 of 80 rotation players (20%), and from 2024 on most valuations are marked "Private." So the 2022-2026 panel cannot measure within-roster spread directly.
- **Workaround 1 (2025-26 only):** approximate player values by splitting each Sideline team budget across the Barttorvik roster (below). This is a modeled quantity, not observed contracts.
- **Workaround 2 (2022-2026):** use the *real* archived On3 top-100 list as a "does this team have an NIL star?" variable. This is the cleanest test of Q2 we have.

### Known data caveats
- The Sideline "2025" school file was compiled in fall 2026. Some notes cite later results (e.g. "Michigan 2026 national champions"), so a few budgets may embed hindsight. We flag four such teams (Houston, Florida, Tennessee, Michigan) and test without them.
- Sideline values are coarse (about 60-80 distinct values across 305 schools).
- The Sideline "2022 Rough Estimates" sheet is 0.55 x the 2025 value, so it carries no independent 2022 information and is not used.
- The Sideline *player* sheet is a 2026-27 snapshot whose within-team spread is mostly their model; it is saved (`data/clean/roster_distribution_2026_27.csv`) for a possible pre-registered 2027 forecast but not used in inference.

---

## Methodology (step by step)

### 1. Exploratory analysis — `scripts/eda/eda_team_spend.R`
Joins Sideline estimates to Barttorvik and tournament results with a hand-built name crosswalk (`scripts/approx/name_utils.R`). Outputs `data/clean/team_spend_2025_2026.csv` and EDA plots. Found the leakage and coarseness issues above.

### 2. Building the 2025-26 team and player data — `scripts/approx/build_player_data.R`
- **Team budget** = Sideline estimate. 60 teams with no estimate get an imputed budget from `log(budget) ~ adjEM + power conference` (flag `team_budget_source`).
- **Player values:** players with a reported On3 2025-26 value are fixed at it. The rest of the budget is split in proportion to a weight = playing time x production (BPM) x recruiting percentile x On3 rank. Caps: 40% of budget for On3 top-10 players, otherwise 30% and $3.5M.
- **Concentration measures per team:** top-player share, top-3 share, Gini. Outputs `data/clean/player_data.csv` (4,978 players) and `data/clean/team_data_2025_26.csv` (365 teams). Every row carries `nil_source` / `team_budget_source` flags.

### 3. Bayesian models (hand-coded Gibbs samplers, STA 602 methods) — `scripts/bayes/samplers.R`
| Sampler | Model | Reference |
|---|---|---|
| `gibbs_lm` | Semi-conjugate normal linear regression | Hoff (2009) ch. 9 |
| `gibbs_hier` | Regression with conference random intercepts | Hoff ch. 8, 11 |
| `gibbs_oprobit` | Ordered probit via latent-variable data augmentation | Albert & Chib (1993); Hoff ch. 12 |
| `gibbs_oprobit_ext` | Ordered probit **or ordered robit** (Student-t link as a normal scale mixture; degrees of freedom fixed or learned on a grid), with optional **errors-in-variables** covariate | Albert & Chib (1993); Liu (2004) robit; Gustafson (2004) / Richardson & Gilks (1993) measurement error |
| `gibbs_hier_me` | Hierarchical regression with an errors-in-variables covariate | as above |

The extended samplers were checked on simulated data (recover the true slope and t degrees of freedom; undo attenuation from a noisy covariate) before use. All models run 4 chains; we report posterior mean, 95% interval, P(effect > 0), effective sample size and R-hat.

### 4. Main models, 2025-26 — `scripts/bayes/bayes_model2_2025_26.R`
- **M1 (all D1, n = 362):** adjusted efficiency margin ~ log2(budget) + top-player share + conference random intercepts.
- **M2 (tournament teams, n = 68):** ordered probit on round reached (R64/First Four, R32, Sweet 16, Elite 8+) ~ log2(budget) + top-player share + seed.
- Repeated with Gini in place of top-player share.

### 5. Robustness — `scripts/bayes/bayes_model3_robust_me.R`
- **A. Robust link.** M2 refit as an ordered robit with t errors (df = 4, and df learned with a uniform prior on {1, ..., 100}). Upsets and Cinderella runs are exactly the outliers a probit over-weights; the robit's latent precisions also rank the season's most surprising results.
- **B. Measurement error in the budget.** Treat true log2 budget as latent: observed = true + N(0, sd_u^2), with an exposure model true ~ N(gamma0 + gamma1 power + gamma2 concentration [+ gamma3 seed], s2). Run over sd_u in {0, 0.25, 0.5, 0.75, 1} log2 units (sd_u = 0.5 means a typical estimate is off by a factor of about 1.4). Imputed budgets always get extra error equal to the imputation residual sd (0.98 log2), which turns the deterministic, outcome-based imputation into a proper Bayesian one and removes its circularity in M1.
- **C. Sample checks.** Drop imputed budgets; drop the four look-ahead teams; drop both.

### 6. Stars, value of a dollar, policy — `scripts/bayes/bayes_model4_stars_policy.R`
- **D. Stars across five tournaments (n = 340 team-seasons).** On3 top-100 college players matched to tournament teams by school slug (longest-prefix match plus manual fixes, e.g. Kansas vs Kansas State, Florida vs Florida A&M). Ordered robit on round reached ~ seed + star variable + minutes-weighted experience [+ adjEM]. Star variables: any top-100 player; a top-25 player; count of top-100 players. Output `data/clean/tourney_stars_2022_2026.csv`.
- **E. What a dollar buys.** Chain three posteriors: budget → adjEM (M1, measurement-error version, sd_u = 0.5), adjEM → seed (Bayesian regression on 2022-2026 tournament teams), seed → P(Sweet 16) (model D). Gives seed lines gained and Sweet 16 probability gained per doubling, and the dollar cost at each seed's typical budget.
- **F. Policy.** Spending concentration across D1, and a counterfactual cap on MBB NIL budgets ($3M-$12M) that shrinks each over-cap team's adjEM by the M1 slope times the log2 budget cut. This assumes the cross-sectional slope is causal, so read it as an upper bound on how much a cap could compress the field.

### 7. Charts — `scripts/viz/story_2025_26.R`, `scripts/viz/results_robustness.R`
Saved to `figures/` (tracked) and `output/` (not tracked).

---

## Reproducing

```r
# from the project root, in R (packages: dplyr, tidyr, ggplot2, readxl, coda)
source("scripts/eda/eda_team_spend.R")          # needs the Sideline xlsx in the project root
source("scripts/approx/build_player_data.R")
source("scripts/bayes/bayes_model2_2025_26.R")
source("scripts/bayes/bayes_model3_robust_me.R") # ~5 min
source("scripts/bayes/bayes_model4_stars_policy.R")
source("scripts/viz/story_2025_26.R")
source("scripts/viz/results_robustness.R")
```
Each script lists its inputs and outputs in its header. Posterior summaries land in `results/` (tracked); draws and logs in `output/` (not tracked).

## Repository layout
```
data/raw/        scraped / collected inputs (Barttorvik, Sports-Reference, On3 archive)
data/clean/      analysis-ready tables built by the scripts
scripts/         data_collection (Python), eda, approx, bayes, viz (R)
results/         posterior summaries and scenario tables (CSV)
figures/         charts used in write-ups
LastProject/     Spring 2026 paper "Priced Before the Draft"
modern-bayes/    STA 602 course materials (not tracked)
```

---

## Progress log
- **2026-10-16/17** Scope narrowed from the four Spring-extension directions to team-level basketball NIL vs March Madness.
- **2026-11-25** Transfer-portal analysis (Barttorvik 2024-25 to 2025-26 player IDs): +3.8 pp transfer minutes per budget doubling (1.7-5.9); transfer share adds nothing to strength given budget; 24% of power-program minutes from players who were at non-power programs; 10% of below-average vs 56-67% of good (BPM 2-6) non-power movers went up. All figures restyled with a shared theme (`scripts/viz/theme_paper.R`), axis labels in title case; paper typeset with Palatino, navy headings, striped tables (24 pp).
- **2026-10-18** Collected tournament results and pre-tournament Barttorvik ratings, 2022-2026. On3 coverage test: archived player pages cover only 20% of rotation players.
- **2026-10-21/22** Received the Sideline dataset; EDA; found the hindsight and coarseness issues.
- **2026-10-22** First Bayesian models (`bayes_model1.R`).
- **2026-10-24** Searched for historical roster NIL data (none public); scraped the archived On3 top-100 list for 2022-2026; built the approximated 2025-26 player dataset; M1/M2 models and story charts.
- **2026-11-25** Federal EADA panel (2017-2025) as a real-data pillar: validation of estimates, within-program effects, eight-tournament March model, arms-race trend. Persistence models, policy levers, pre-registered 2027 forecast. Full paper draft.
- **2026-11-09** Robust (t-link) ordered models; measurement-error models for the budget; leakage and imputation checks; five-season star analysis on real On3 data; "what a dollar buys" chain; revenue-sharing cap counterfactual; this README.

## Next steps
0. **Transfers: done (2026-11-25).** `scripts/bayes/transfers_policy.R` produces `results/m6_transfer_*.csv`; figures 15-16; paper Section 7.5 and recommendation 4 (development fee).
1. **Meet with Prof. Steorts** to review the draft (`paper/paper.pdf`) and pick the lead specification.
2. **Recover the On3 dollar values for 2022-2024** to test whether star *price* (not just presence) predicts March, and to separate social-media popularity from talent (control for followers; the archive has them).
3. **Data requests:** email the authors of the Univ. of Tennessee *JASM* (vol. 16, iss. 3) paper for On3 values on 572 high-major players (2023-24). This would give a second season of real within-roster spread.
4. **Causal angle on spending:** use the 2024-25 → 2025-26 change in budgets (Sideline 2025 vs. the 2026-27 snapshot) against the change in adjEM, to difference out fixed program quality.
5. **Pre-registered 2027 forecast:** use the Sideline 2026-27 roster snapshot to publish predictions (budget, star count) before Selection Sunday 2027. This is a clean out-of-sample test, free of hindsight leakage.
6. **Policy section:** document each school's House revenue-sharing allocation to MBB where it is public, and compare it to the collective budgets; extend the transfer-portal analysis (done for 2024-25 to 2025-26) back to 2021.
7. **Write-up:** draft the Sloan-style paper (intro, data, methods, the four results, policy, limitations).

## References
- Albert, J. H., & Chib, S. (1993). Bayesian analysis of binary and polychotomous response data. *JASA*, 88(422), 669-679.
- Gustafson, P. (2004). *Measurement Error and Misclassification in Statistics and Epidemiology.* Chapman & Hall/CRC.
- Hoff, P. D. (2009). *A First Course in Bayesian Statistical Methods.* Springer.
- Liu, C. (2004). Robit regression: a simple robust alternative to logistic and probit regression. In *Applied Bayesian Modeling and Causal Inference from Incomplete-Data Perspectives*, Wiley.
- Richardson, S., & Gilks, W. R. (1993). Conditional independence models for epidemiological studies with covariate measurement error. *Statistics in Medicine*, 12, 1703-1722.
- Data sources as cited in the table above.
