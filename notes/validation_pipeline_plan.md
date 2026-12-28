# Validation Methods & Pipeline Plan (`nfl-crystal-ball`)

**Base branch:** `origin/dev` (`f43ab71`)  
**Review branch:** `maintenance/repo-cleanup-review`  
**Related doc:** [repo_cleanup_review.md](./repo_cleanup_review.md)  
**Status:** Planning / review only — no code changes have been made yet.

This document maps your 5-checkpoint cross-domain XGBoost validation framework onto **this specific NFL in-game win-probability pipeline** (`data_sourcing.R` → `featEng` → `Classifiers` / `TTD` / `ProbabilityCalibrator` → `notebooks/chief_wins.ipynb`). It also adds **NFL-specific validation ideas** tailored to play-by-play win probability modeling.

For each idea, you'll find:
- **Priority / Relevance** for the repo's current stage (`High — Build Now`, `Medium — Build Soon`, `Low / Defer — Production Phase`).
- **Simple summary** of what it does in this NFL model.
- **Technical details** on how it works and where it fits in this repo.
- **Pros & cons** to help you weigh value vs. effort.

---

## Quick Overview: Priority Matrix

| Checkpoint | High — Build Now | Medium — Build Soon | Low / Defer (Production Phase) |
| --- | --- | --- | --- |
| **1. Data Source & Pre-Ingest** | Schema & types, Key integrity, Data quality / nulls, Distribution sanity, Code/category continuity | Volume & shape, History coverage | Freshness & finality, Segment sparsity (small team slices) |
| **2. Feature Table & Pre-Training** | Grain, Point-in-time correctness, Feature contract, Transform parity, Target association / leakage screen, Baseline signal | Drift vs. reference (PSI/KS), Trend shifts (NFL era shifts) | — |
| **3. Training & Evaluation** | Temporal/grouped split, Benchmarks recorded, Ranking & task metrics, Calibration (Brier/ECE/reliability), Overfit/underfit gap, CV/stability, Lift over baseline, Segment performance (by quarter), Importance & directionality (SHAP) | Learning curves & early stopping, Null/shuffle test, Tier/bucket separation, Champion vs. challenger | Record completeness (once live scoring exists) |
| **4. Scoring & Inference** | Determinism & local smoothness | Train/serve parity, Population coverage, Attribution consistency | Score shift, Bucket proportions, Score extremes |
| **5. Post-Outcome & Governance** | Run & config ledger | Realized ranking & calibration (next season), Ongoing input drift | Bucket boundaries, Retraining triggers, Intervention/treatment awareness |
| **NFL-Specific Additions** | Compare vs. `nflfastR` WP benchmark, Game-level grouping in splits & stats, Quarter-by-quarter calibration | Era / rule-change slices (pre- vs. post-Mahomes / 17-game era), Score-state & clock monotonicity tests | Pre-game market/spread prior check, Ties & OT handling audit |

> **Current Reality Check:** Because this repo is currently an offline research/backtest pipeline (1 team: `KC`, 2009–2024, ~16–18 games/season, `23,925` raw rows → `8,036` prepared rows, last 7 offensive plays per quarter), **Checkpoints 1–3 give you ~85% of the payoff right now**. Checkpoints 4–5 become much more valuable once you add a live/weekly scoring script for upcoming games.

---

## Checkpoint 1: Data Source Extract & Pre-Ingest Validation
*Goal: Confirm `data_sourcing.R` outputs (`pbp_raw.rds`, `pbp_compiled.csv`, `stadium_mapping.csv`) are clean and compatible before Python touches them.*

### 1.1 Schema & Types — `High — Build Now`
- **Simple summary:** Checks that `pbp_compiled.csv` has all expected columns with the right data types (numbers are numeric, flags are 0/1, dates parse) before training begins.
- **Technical details:** Add a lightweight validation step right after `dsCompile().dataset_loader()` in `nfl_cb_main/data_loader.py` asserting required columns (`season`, `game_id`, `play_id`, `team_score.x/y`, `opp_score.x/y`, `quarter_seconds_remaining`, weather fields, etc.) and dtypes match a schema defined alongside `config.yaml` or `models/feature_schema.json`. Fail loudly with a clear error message if `nflfastR` renames a column.
- **Pros:** Immediately catches silent upstream `nflfastR` schema changes or R-to-CSV export mismatches; very cheap to write.
- **Cons:** Needs a small update whenever you intentionally add or rename features.

### 1.2 Key Integrity (`game_id`, `play_id`, `game_stadium`) — `High — Build Now`
- **Simple summary:** Makes sure every play belongs to a real game, no IDs are blank or duplicated, and joins (stadium mapping + weather + play stats) didn't drop games or multiply rows.
- **Technical details:** In `data_sourcing.R` (after lines 204 and 245+ joins) and in Python load checks: assert `game_id` and `play_id` are non-null, `(game_id, play_id)` is unique at the play grain, and `merge(pbp, stadium_mapping, by='game_stadium', all.x=TRUE)` leaves 0 unmatched stadiums (otherwise Open-Meteo gets `NA` lat/lon).
- **Pros:** Directly prevents silent row duplication (which corrupts cumulative sums and sample counts) and missing weather joins when new stadiums appear (e.g., international games).
- **Cons:** Minimal — a few `stopifnot()` / `assert` checks.

### 1.3 Data Quality / Nulls — `High — Build Now`
- **Simple summary:** Flags unexpected missing values (like missing weather, missing score, or `NaN` from division by zero) before they sneak into XGBoost.
- **Technical details:** Log per-column null rates at ingest. In `data_sourcing.R`, verify `temperature_2m_max`, `temperature_2m_min`, `precipitation_sum` aren't missing due to Open-Meteo API timeouts; verify `chiefs_win` / `target_col` has 0 nulls and is strictly `{0, 1}`. Remember XGBoost handles `NaN` natively, so silent missing weather or `roof` values won't crash training — they'll just degrade signal invisibly.
- **Pros:** Catches silent API failures and join misses early.
- **Cons:** Some legitimate nulls exist in `nflfastR` (e.g., dome games for temp/wind); thresholds should be column-specific rather than a blanket 0%.

### 1.4 Distribution Sanity — `High — Build Now`
- **Simple summary:** Checks that values make basic football sense (scores ≥ 0, quarter elapsed in `[0, 1]`, no impossible temperatures or negative play counts).
- **Technical details:** Assert domain bounds: `qtr ∈ {1,2,3,4,5}`, `quarter_seconds_remaining ∈ [0, 900]`, `quarter_elapsed ∈ [0, 1]`, `cum_play_count >= 1`, `rush_ratio` / `pass_ratio` ∈ `[0, 1]`, `temperature_2m_min <= temperature_2m_max`, `precipitation_sum >= 0`.
- **Pros:** Quickly spots unit mistakes (e.g., Fahrenheit vs. Celsius, bad `play_id` sorting breaking `cum_play_count`).
- **Cons:** Rarely catches subtle bugs on its own; best paired with null and key checks.

### 1.5 Code / Category Continuity — `High — Build Now`
- **Simple summary:** Tracks categorical values (`city`, `roof`, `surface`, `opp_team`, `season_type`) so renamed stadiums, new surfaces, or relocated teams (e.g., `OAK`→`LV`, `SD`→`LAC`, `STL`→`LA`) don't silently turn into `-1` unknowns.
- **Technical details:** Compare unique values of `categorical_vars` across training vs. test/new seasons. Note that `OrdinalEncoder(handle_unknown="use_encoded_value", unknown_value=-1)` in `data_loader.py` prevents crashes, but **logging** which values got mapped to `-1` reveals franchise relocations or stadium name changes (`Arrowhead Stadium` vs. `GEHA Field at Arrowhead Stadium` — both already appear in `data_sourcing.R`'s historical mapping!).
- **Pros:** Especially valuable for NFL data spanning 15+ years where team/stadium names actually change.
- **Cons:** Requires a manual mapping decision when a team relocates (treat `OAK` and `LV` as the same franchise or different?).

### 1.6 Volume & Shape — `Medium — Build Soon`
- **Simple summary:** Verifies each season has the expected number of games and plays (e.g., 16 regular-season games pre-2021, 17 from 2021+, plus playoff games) so a truncated scrape is immediately obvious.
- **Technical details:** Group by `season` and check `nunique(game_id)` (typically 16–21 for KC) and rows-per-game. Print a concise summary table during ingestion.
- **Pros:** Catches incomplete `nflfastR` downloads or overly aggressive filters immediately.
- **Cons:** Slight seasonal variation (playoff runs, 2021 17-game expansion, 2020/2022 edge cases) means checks should use sensible min/max ranges, not exact constants.

### 1.7 History Coverage — `Medium — Build Soon`
- **Simple summary:** Confirms there are enough seasons/games in each split before training so small test windows don't produce noisy metrics.
- **Technical details:** Verify minimum unique games per fold/split (e.g., warning if a holdout split has fewer than ~30–50 games). For a single team like KC, 1 season is only ~18–20 games (only ~7–10 losses!), so **1-year test splits are very noisy** — multi-season or league-wide data improves stability.
- **Pros:** Forces awareness of statistical power on single-team datasets.
- **Cons:** If you later expand to all 32 teams, this becomes less of a bottleneck.

### 1.8 Freshness & Finality — `Low / Defer`
- **Simple summary:** Ensures the latest season/week in the dataset is fully finalized (no in-progress games or un-corrected stat corrections).
- **Technical details:** Check `max(game_date)` and ensure pulled games have final scores and no provisional flags.
- **Pros:** Essential once running weekly/in-season updates.
- **Cons:** Not urgent while working strictly on completed historical seasons (2009–2024).

### 1.9 Segment Sparsity — `Low / Defer`
- **Simple summary:** Flags tiny subgroups (like international cities, rare `roof` types, or a single stadium with 1 game) where the model has almost no examples to learn from.
- **Technical details:** Flag categorical levels with `< N` unique games (e.g., `N < 5`). Consider grouping rare international cities into an `"International"` bucket or dropping `city` in favor of numeric weather/altitude/home-away features.
- **Pros:** Reduces overfitting on high-cardinality stadium/city codes in `max_depth=7` trees.
- **Cons:** Minor impact compared to core in-game football features like score diff, EPA, and turnovers.

---

## Checkpoint 2: Feature Table & Pre-Training Data Checks
*Goal: Confirm the prepared DataFrame (`df`, currently `8,036 × 31`) preserves grain, has zero future leakage, and carries real signal.*

### 2.1 Grain Check — `High — Build Now`
- **Simple summary:** Confirms there is exactly 1 row per `(game_id, quarter, play_id)` after all joins and filtering (no accidental duplicate plays).
- **Technical details:** Assert `df.duplicated(subset=['game_id', 'play_id']).sum() == 0` and verify each `(game_id, quarter)` has `<= 7` rows after the last-7-plays filter in Cell 5.
- **Pros:** Cheap safeguard against sneaky merge explosions when you add opponent stats in `data_sourcing.R`.
- **Cons:** Requires keeping `game_id` and `play_id` as metadata columns (excluded from `X_cols`), which is also needed for Checkpoint 3.

### 2.2 Point-in-Time Correctness — `High — Build Now`
- **Simple summary:** Guarantees every feature on play *t* only uses information known *at or before* play *t* — never the final score, later drives, or end-of-game stats.
- **Technical details:** Audit all `cumsum()`, `.diff()`, and merge columns in `data_sourcing.R` and `featEng`. Specifically verify:
  - `score_momentum` (`diff(3)` of `cum_score_dif`) is strictly sorted by `play_id` ascending within `game_id` and does not cross game boundaries.
  - Cumulative stats use **pre-play** or **through-play** values consistently (and match how live scoring would supply them).
  - Weather (`temperature_2m_max/min`, `precipitation_sum`): strictly speaking, daily max/min/total is slightly post-hoc compared to *kickoff* weather, though minor; worth documenting as an assumption (or switching to hourly kickoff weather later).
  - Ensure `game_chiefs_scr`, `game_opps_scr`, `game_tot_scr` (final scores!) never slip into `X_cols`.
- **Pros:** The single most important check against artificially inflated win-probability accuracy.
- **Cons:** Requires careful manual audit of each new feature you add.

### 2.3 Feature Contract — `High — Build Now`
- **Simple summary:** Locks down the exact list, order, and types of features going into the model so training and prediction always agree.
- **Technical details:** `dev` already saves `models/feature_schema.json` at the end of Cell 9 — promote that into an explicit validator helper that asserts `list(X.columns) == schema['features']` before `.fit()`, `.predict()`, and `.predict_proba()`.
- **Pros:** Prevents subtle bugs where columns get reordered or a newly engineered feature is forgotten in Cell 5's column subset list.
- **Cons:** Needs schema version bumps when intentionally adding/removing features.

### 2.4 Transform Parity — `High — Build Now`
- **Simple summary:** Verifies feature engineering (`featEng.feature_addition`) didn't accidentally produce `inf`, all-`NaN`, or constant columns (e.g., from dividing by zero).
- **Technical details:** After `feature_addition()`, assert no `np.isinf` values across numeric columns, log min/mean/max/std of each engineered feature, and check variance > 0. (Good to watch `avg_penalty_risk` and `sack_rate`, which divide by `count + 1e-6` and can create huge spikes if denominators are tiny or zero.)
- **Pros:** Catches math bugs and extreme ratio blowups before they distort feature importances or splits.
- **Cons:** Easy to add as a 10-line function.

### 2.5 Target Association & Leakage Screen — `High — Build Now`
- **Simple summary:** Measures each single feature's predictive power on its own — flagging anything *suspiciously* close to 1.0 (likely leakage) as well as dead features near 0.5.
- **Technical details:** Compute univariate ROC-AUC (or mutual information / correlation) of each feature vs. `target_col` on `train_df` (split by quarter, since `cum_score_dif` in late Q4 legitimately approaches ~0.95 AUC!). Flag any feature > 0.90 AUC in Q1/Q2 as a leakage red flag, and flag near-0.50 features as candidates to prune or rethink.
- **Pros:** Gives you an instant, data-driven map of which features actually carry signal as you iterate on Goal #2.
- **Cons:** Doesn't detect multi-feature interaction signal or subtle temporal leakage on its own.

### 2.6 Baseline Signal — `High — Build Now`
- **Simple summary:** Tests a dead-simple model (like logistic regression on just `cum_score_dif` + `quarter_elapsed`, plus a constant-prior dummy) to prove XGBoost is genuinely learning from your extra features.
- **Technical details:** Compute two benchmarks on every fold:
  1. **Naive baseline:** Always predict the training-set win rate (`mean(y_train)`) — shows true class-prior baseline (note: KC won >60% of games 2009–2024, so always predicting `0.5` is actually *weaker* than predicting the class prior!).
  2. **Simple model baseline:** `LogisticRegression` on `['cum_score_dif', 'game_clock_pressure']` (just score + time left).
  Compare XGBoost's Brier score, log loss, and ROC-AUC against both.
- **Pros:** Crucial for Goal #1 — lets you immediately answer *"Are my 29 features actually better than just knowing the score and the clock?"*
- **Cons:** Adds ~1 second per fold.

### 2.7 Drift vs. Reference (PSI / KS) — `Medium — Build Soon`
- **Simple summary:** Measures whether feature distributions in newer/test seasons have shifted substantially compared to training seasons (e.g., passing rates rising over time, scoring pace changing).
- **Technical details:** Compute Population Stability Index (PSI) or Kolmogorov-Smirnov (KS) statistic per numeric feature comparing `train_df` vs. `test_df` (or pre-2018 vs. 2018–2024). Flag PSI > 0.25 or large KS differences for review.
- **Pros:** Explains *why* certain chronological test seasons perform differently (NFL offenses evolve over 15 years).
- **Cons:** Small single-team seasons (~18 games) have natural year-to-year variance, so thresholds should be used as diagnostics rather than hard run blockers.

### 2.8 Trend Shifts — `Medium — Build Soon`
- **Simple summary:** Plots or logs target rate (`chiefs_win` rate) and key feature averages by season so you can spot regime changes (e.g., Andy Reid / Alex Smith era vs. Patrick Mahomes era).
- **Technical details:** Group by `season` and output win rate, avg `cum_score_dif`, avg `pass_ratio`, avg `tot_cum_scor`. For KC specifically, win rate jumped dramatically from 2009–2012 (struggling years) to 2018–2024 (dynasty years) — this directly impacts calibration and class balance when training on one era and testing on another!
- **Pros:** Gives vital football context for interpreting cross-season CV fold variance.
- **Cons:** Informational rather than automated pass/fail.

---

## Checkpoint 3: Training & Model Evaluation Checks
*Goal: Build a trustworthy, standardized scoreboard — fix calibration, measure probability quality properly, and verify generalization.*

### 3.1 Temporal / Grouped Split — `High — Build Now`
- **Simple summary:** Makes sure we always train on past seasons and test on future seasons, and that plays from the same game never get split between train, calibration, and test sets.
- **Technical details:**
  - Replace (or supplement) the random 4-season combinations with **expanding-window / rolling-origin chronological CV** (e.g., train `2009..Y`, calibrate on held-out games/season, test `Y+1..Y+2`).
  - Inside every fold, use `GroupShuffleSplit` or `GroupKFold` **grouped by `game_id`** for any train/calibration split (remember: all 7 plays from the same quarter of the same game have nearly identical labels and features — random row splitting leaks game outcomes into calibration!).
- **Pros:** Fixes the biggest evaluation realism issue on `dev` and matches how the model would actually be used in future seasons.
- **Cons:** Earlier chronological folds have fewer training seasons, so early-fold variance is higher; start evaluation windows at e.g. 2015 or 2016 onward (with 6–7+ training years).

### 3.2 Benchmarks Recorded — `High — Build Now`
- **Simple summary:** Logs the naive prior baseline, simple score+clock logistic baseline, and current `dev` XGBoost ("champion") scores before evaluating any new feature or tuning run.
- **Technical details:** Save a lightweight metrics dict/JSON per run (e.g., `outputs/metrics_<run_id>.json` or a simple CSV ledger) containing: `brier_raw`, `brier_cal`, `log_loss_raw`, `log_loss_cal`, `roc_auc`, `accuracy`, `f1`, and `n_games`.
- **Pros:** Makes every feature experiment in Goal #2 an apples-to-apples comparison.
- **Cons:** Minimal overhead.

### 3.3 Ranking & Task Metrics (Standardized in `TTD.evaluate()`) — `High — Build Now`
- **Simple summary:** Uses one clean, consistent set of metrics across the entire repo — prioritizing probability quality (`log_loss`, `brier_score`, `roc_auc`) over threshold-dependent accuracy alone.
- **Technical details:** Clean up `TTD.evaluate()` in `nfl_cb_main/train_tune.py` (remove duplicate `'auc'`/`'roc_auc'` key, add `zero_division=0`), and update the notebook to call `ttd.evaluate()` instead of duplicating sklearn calls.
  - Primary (threshold-independent): **Brier Score**, **Log Loss**, **ROC-AUC**.
  - Secondary (threshold-dependent, at config threshold): Accuracy, Precision, Recall, F1 (overall + win/loss class).
- **Pros:** Directly delivers Goal #1 — eliminates metric drift and stops relying on an arbitrary `threshold: 0.6` to judge model quality.
- **Cons:** None — strictly cleaner than what's on `dev` today.

### 3.4 Calibration (Brier, ECE, Reliability Curve) — `High — Build Now`
- **Simple summary:** Fixes the in-sample calibration bug (which made Brier go from `0.169` → `0.191`) and verifies that when the model says "70% win chance," KC actually wins ~70% of the time.
- **Technical details:**
  - Fit `ProbabilityCalibrator` **strictly out-of-sample** (either on a game-grouped holdout `X_cal` excluded from `chiefs_xgb.fit()`, or via out-of-fold predictions inside `X_train`).
  - Compare `method='platt'` vs. `method='isotonic'` vs. uncalibrated raw XGBoost — keep whichever achieves the lowest held-out **Brier score** and **log loss**.
  - Add **ECE (Expected Calibration Error)** to `ProbabilityCalibrator` alongside `brier_score()` and plot raw vs. calibrated reliability curves on the same axes.
- **Pros:** Directly fixes the clearest bug in `dev` and gives trustworthy win probabilities (not overconfident 0.90–0.97 predictions in Q1!).
- **Cons:** Holding out 15–20% of training games for calibration slightly reduces base training size — using out-of-fold calibration predictions avoids sacrificing training data.

### 3.5 Overfit / Underfit Gap — `High — Build Now`
- **Simple summary:** Prints training metrics next to validation/test metrics so you can immediately see if `max_depth=7` is memorizing the training games instead of generalizing.
- **Technical details:** Log `train_log_loss` vs. `val_log_loss` and `train_brier` vs. `val_brier` for each fold. On ~6,000–8,000 correlated play rows (only ~250–280 unique games!), `max_depth=7` is almost certainly **too deep** and overfitting individual games — checking this gap will likely reveal immediate gains from shallower trees (`max_depth=3–5`), stronger `min_child_weight`, and `subsample < 1.0`.
- **Pros:** Huge diagnostic payoff; very likely to point directly to easy generalization wins.
- **Cons:** None.

### 3.6 CV / Stability — `High — Build Now`
- **Simple summary:** Reports the spread (mean ± std, min, max) across folds instead of just averages, so you know whether the model performs reliably across different NFL seasons.
- **Technical details:** Update summary printouts in Cell 9 to show `mean`, `std`, `min`, `max` for every metric across folds (and plot fold error bars or boxplots).
- **Pros:** Prevents chasing a "better" average that's driven by 1 lucky fold.
- **Cons:** None.

### 3.7 Lift Over Baseline — `High — Build Now`
- **Simple summary:** Explicitly calculates how much better XGBoost is than the naive prior and the simple score+clock logistic model (e.g., **Brier Skill Score**, `BSS = 1 - brier_model / brier_baseline`).
- **Technical details:** Report `BSS_vs_prior` and `BSS_vs_score_clock` overall and per quarter. If `BSS_vs_score_clock` is near 0 (or negative!) in Q1 or Q4, you immediately know where new features are needed most.
- **Pros:** Gives a single, defensible, easy-to-explain number showing whether the model adds real value.
- **Cons:** None.

### 3.8 Segment Performance (By Quarter & Close vs. Blowout) — `High — Build Now`
- **Simple summary:** Breaks down every key metric (not just accuracy, but Brier, log loss, and ROC-AUC too) by quarter (Q1–Q4) and ideally by game closeness (one-score vs. multi-score games).
- **Technical details:** Extend quarter-level evaluation in Cell 9 to include `brier_score`, `log_loss`, and `roc_auc` per quarter (and optionally slice `abs(cum_score_dif) <= 8` vs. `> 8`, and home vs. away).
- **Pros:** Predicting a 21-point Q4 blowout is easy; Brier/AUC in Q1–Q3 and one-score games tells you where the model is genuinely sharp.
- **Cons:** Watch for small sample sizes if slicing too finely (keep to 2–4 clean slices).

### 3.9 Importance & Directionality (SHAP) — `High — Build Now`
- **Simple summary:** Uses `shap` (which is **already in `requirements.txt`**!) to show which features drive predictions and confirm they push in the right football direction (e.g., bigger lead → higher win prob; more sacks taken → lower win prob).
- **Technical details:** Run `shap.TreeExplainer(model)` on held-out test folds, plot a beeswarm summary and bar chart of mean `|SHAP|`, and check top-10 feature rankings per quarter.
- **Pros:** Already installed in your environment; exposes useless/noisy features (like raw `city` or `surface` dominating splits) and verifies domain sanity — directly helps Goal #2!
- **Cons:** Slightly slower on large datasets, though very fast on ~2,000 test rows.

### 3.10 Learning Curves & Early Stopping — `Medium — Build Soon`
- **Simple summary:** Watches training vs. validation loss tree-by-tree and stops adding trees once validation loss stops improving.
- **Technical details:** Pass `eval_set=[(X_val, y_val)]` and `early_stopping_rounds` into `XGBClassifier.fit()` using a game-grouped dev split, then plot `evals_result()` loss curves.
- **Pros:** Automatically tunes `n_estimators` and visually exposes overfitting.
- **Cons:** Needs a clean dev/val split (which ties into #3.1).

### 3.11 Null / Shuffle Test — `Medium — Build Soon`
- **Simple summary:** Randomly shuffles the win/loss labels (at the `game_id` level), re-runs the pipeline, and confirms ROC-AUC drops right back to `~0.50`.
- **Technical details:** Add a quick one-off verification script or unit test that permutes `chiefs_win` per unique `game_id`, runs 1 fold, and asserts `0.40 <= roc_auc <= 0.60`.
- **Pros:** Bulletproof sanity check that rules out subtle target leakage bugs after big pipeline refactors.
- **Cons:** Only needs to be run occasionally (or as a test), not every experiment.

### 3.12 Tier / Bucket Separation — `Medium — Build Soon`
- **Simple summary:** Bins predicted win probabilities (e.g., 0–20%, 20–40%, 40–60%, 60–80%, 80–100%) and checks that realized win rate rises smoothly across every bucket.
- **Technical details:** Group test predictions into 5 equal-width probability bins, compute count, mean predicted prob, and actual win rate with binomial confidence intervals.
- **Pros:** Super intuitive way to verify and present calibration to non-technical readers.
- **Cons:** Overlaps with reliability diagrams (3.4) — easy to add right beside them.

### 3.13 Champion vs. Challenger — `Medium — Build Soon`
- **Simple summary:** Whenever you try a new feature set or model config, compares it head-to-head against the current best model on the **exact same test games/folds**.
- **Technical details:** Evaluate paired differences (e.g., fold-by-fold Brier delta and Wilcoxon signed-rank test on per-game Brier error) so you know whether an improvement is real or just noise.
- **Pros:** Keeps feature iteration disciplined and prevents accidentally merging regressions.
- **Cons:** Requires saving fold metrics cleanly (from 3.2).

### 3.14 Record Completeness — `Low / Defer`
- **Simple summary:** Tracks the share of evaluation/inference rows missing key inputs (e.g., > 5% missing weather or yards).
- **Technical details:** Log row-level missingness rate during eval/scoring; warn if it exceeds a threshold.
- **Pros:** Useful for live pipelines where upstream feeds can be partial.
- **Cons:** Redundant with Checkpoint 1 null checks for clean historical `nflfastR` pulls.

---

## Checkpoint 4: Scoring & Inference Checks
*Goal: Make sure predictions on new/upcoming games behave identically to training.*

> **Note:** Right now this repo has no standalone scoring/inference script yet — only training + CV in the notebook. These checks are rated with that in mind.

### 4.1 Determinism & Local Smoothness — `High — Build Now`
- **Simple summary:** Confirms running the pipeline twice gives the exact same predictions, and changing one small input (like 1 yard gained or 5 seconds left) doesn't cause wild probability swings.
- **Technical details:** Pin `random_state` across splits, `XGBClassifier`, and calibrator; write a quick pytest check that verifies identical predictions on reload (`joblib.load`) and checks sensitivity to small perturbations in `cum_score_dif` and `quarter_seconds_remaining`.
- **Pros:** Easy unit test that catches non-determinism, broken artifact loading, and jagged overfitted tree behavior.
- **Cons:** Very low effort.

### 4.2 Train / Serve Parity — `Medium — Build Soon`
- **Simple summary:** Checks that any new game fed into `models/chiefs_wp_model.joblib` has the exact same columns, encoding, and feature ranges that the model was trained on.
- **Technical details:** Reuse the feature contract validator (2.3) and `featEng.transform_new()` with the saved `encoder.joblib`, logging any `-1` unknown categories and feature drift vs. saved training summary stats.
- **Pros:** Critical as soon as you build a live/weekly inference script.
- **Cons:** Wait until an inference script exists.

### 4.3 Population Coverage — `Medium — Build Soon`
- **Simple summary:** Ensures every eligible play/game gets scored exactly once with no silent drops.
- **Technical details:** Compare input `(game_id, play_id)` count vs. output scored rows.
- **Pros:** Easy assertion when building inference.
- **Cons:** Not needed while only running offline notebook CV.

### 4.4 Attribution Consistency — `Medium — Build Soon`
- **Simple summary:** Checks that the top features driving live/test predictions match the features driving training predictions.
- **Technical details:** Compare Spearman rank correlation between training and test mean `|SHAP|` vectors.
- **Pros:** Detects subtle encoding/scaling mismatches between train and serve.
- **Cons:** Nice-to-have once scoring is automated.

### 4.5 Score Shift, Bucket Proportions & Score Extremes — `Low / Defer`
- **Simple summary:** Monitors whether predicted win probabilities on new games suddenly shift way higher/lower or pile up near 0%/100% compared to past seasons.
- **Technical details:** Track quantiles (`p5, p25, p50, p75, p95`) and extreme share (`p < 0.05` or `p > 0.95`) per season/week.
- **Pros:** Great operational guardrail for automated weekly scoring.
- **Cons:** Defer until the model runs regularly on incoming games.

---

## Checkpoint 5: Post-Outcome Monitoring & Governance
*Goal: Track how predictions held up after games end and keep experiment history reproducible.*

### 5.1 Run & Config Ledger — `High — Build Now`
- **Simple summary:** Saves a clean record of every model run (git commit, `config.yaml` params, feature list, data snapshot/years, and key metrics) so you never lose track of what produced your best model.
- **Technical details:** Append one JSON/CSV row per notebook or script run to `outputs/run_ledger.csv` (or use lightweight JSON files under `outputs/runs/`). Include: timestamp, git SHA, `target_team`, feature count/hash, XGBoost hyperparams, calibration method, and CV avg/std of `brier_raw`, `brier_cal`, `log_loss`, `roc_auc`, `bss_vs_prior`, `bss_vs_score_clock`.
- **Pros:** Zero external infra (no MLflow server required), huge time-saver while iterating on Goal #1 and Goal #2.
- **Cons:** Remember `outputs/` is gitignored, so decide whether to keep run logs local or commit a curated summary markdown/table.

### 5.2 Realized Ranking & Calibration (Post-Season) — `Medium — Build Soon`
- **Simple summary:** Once a new NFL season finishes, checks how well the saved model actually performed on those completely unseen games.
- **Technical details:** Reuse `TTD.evaluate()` and `ProbabilityCalibrator` on the newly fetched season (`2025`, `2026`, etc.) and append results to the run ledger.
- **Pros:** The ultimate true out-of-sample test of your model.
- **Cons:** Naturally only runs as new seasons complete.

### 5.3 Ongoing Input Drift — `Medium — Build Soon`
- **Simple summary:** Logs feature distribution shifts each time you pull new season data so slow changes in NFL play style (more passing, more 4th-down tries, new kickoff rules) get caught early.
- **Technical details:** Reuse the PSI/KS helper from 2.7 against the training reference snapshot.
- **Pros:** NFL rules change frequently — this catches when historical patterns start decaying.
- **Cons:** Only useful once you run recurring seasonal refreshes.

### 5.4 Bucket Boundaries, Retraining Triggers & Intervention Awareness — `Low / Defer`
- **Simple summary:** Production automation rules for deciding when to retrain and tracking real-world actions taken on predictions.
- **Technical details:** *Intervention/treatment awareness* doesn't really apply to passive NFL win-probability prediction (your model doesn't change the outcome of the game — unlike e.g. credit/churn/fraud models), unless you later track betting/decision execution. Automated retraining triggers only make sense once you have a scheduled weekly/yearly pipeline.
- **Pros:** Good mental model for production ML.
- **Cons:** Overkill for a single-team seasonal research repo right now.

---

## NFL-Specific Validation Ideas (Beyond the Generic Checklist)

These are checks uniquely valuable for **NFL in-game win probability models**:

### N.1 Benchmark Against `nflfastR`'s Built-In `wp` Model — `High — Build Now`
- **Simple summary:** `nflfastR` already includes a well-known, league-trained win probability column (`wp` / `vegas_wp`). Comparing your model against it gives you an instant gold-standard yardstick.
- **Technical details:** Pull `wp` (and optionally `vegas_wp`) in `data_sourcing.R` **strictly as an evaluation benchmark column** (never as a feature in `X_cols`!). Compute Brier score, log loss, and ROC-AUC of `nflfastR`'s `wp` on the exact same test plays/quarters as your model.
- **Pros:** Gives real-world context — tells you how close a Chiefs-specific model gets to an industry-standard NFL WP model, and highlights specific game states where yours wins or lags.
- **Cons:** `nflfastR`'s `wp` is trained on all 32 teams + extra state features (field position, down/distance, timeouts, spread), so treat it as a reference ceiling/benchmark, not a strict pass/fail gate.

### N.2 Game-Level Grouping in Calibration & Statistical Tests — `High — Build Now`
- **Simple summary:** Multiple plays from the same game aren't independent coin flips — fixing this stops over-optimistic test results and ensures statistical tests group by real `game_id`.
- **Technical details:**
  - Replace the synthetic `unq_game_id` proxy (`['season', 'opp_team', 'temperature_2m_max']`) in Cell 11 with actual `game_id`.
  - Compute per-game average Brier/log-loss when running Wilcoxon/paired tests between models (7 plays per quarter × 4 quarters = 28 correlated rows per game, so play-level p-values overstate significance!).
  - Group train/cal splits by `game_id`.
- **Pros:** Statistically sound and fixes an active bug on `dev`.
- **Cons:** Slightly smaller effective sample size for p-values — which is actually more honest.

### N.3 Score-State & Clock Monotonicity Sanity Tests — `Medium — Build Soon`
- **Simple summary:** Checks basic football logic: holding everything else equal, giving KC a bigger lead late in Q4 should *never* sharply lower their win probability.
- **Technical details:** Build a small synthetic probe DataFrame varying `cum_score_dif` from `-21` to `+21` at fixed Q1/Q2/Q3/Q4 snapshots and verify predictions trend upward monotonically (and stay near 0.50 when tied in Q1).
- **Pros:** Instantly catches overfitting quirks, bad tree interactions, or sign-flip bugs in features.
- **Cons:** Because XGBoost isn't constrained monotonically by default, minor wiggles are possible unless `monotone_constraints` is configured (which is actually an interesting future experiment!).

### N.4 Era & Rule-Change Slice Evaluation — `Medium — Build Soon`
- **Simple summary:** Checks how the model behaves across major NFL/Chiefs eras (e.g., pre-2013 vs. Alex Smith 2013–2017 vs. Mahomes 2018–2024, or 16-game vs. 17-game seasons).
- **Technical details:** Add an `era` reporting slice in evaluation summaries showing win rate, Brier score, log loss, and calibration bias (`mean(y_pred) - mean(y_true)`) per era.
- **Pros:** Quickly reveals if calibration bias comes from training on low-win-rate years (2009–2012) and predicting dynasty years (2018–2024).
- **Cons:** Single-team eras have relatively few games, so interpret as directional diagnostics.

### N.5 Ties, Overtime & Garbage-Time Handling Audit — `Medium — Build Soon`
- **Simple summary:** Double-checks edge cases in label creation (`chiefs_win`) and play filtering: overtime games, ties, kneel-downs, and end-of-quarter spikes.
- **Technical details:** In `data_sourcing.R` (`final_scores`), verify `slice_max(tot_scr)` handles ties and OT game-winners correctly (a safer label is comparing final `total_home_score` vs. `total_away_score` on the max `order_sequence` / `game_seconds_remaining == 0` row, or pulling `nflfastR` game results directly!). Also document whether dropping `quarter == 5` (OT) skews Q4 calibration.
- **Pros:** Eliminates subtle target-label bugs on edge-case games.
- **Cons:** Only affects a handful of games — quick check to verify.

### N.6 Pre-Game Context / Market Prior Check — `Low / Defer`
- **Simple summary:** Optionally evaluates adding pre-game strength features (e.g., point spread / implied win prob or rolling prior-season/prior-game EPA) — especially helpful in **Q1**, where accuracy is currently only `~61%` because the score hasn't diverged yet.
- **Technical details:** `nflfastR` includes `spread_line` and `total_line`. You can test two model flavors later: (a) pure in-game model (no betting lines) and (b) game-context model (with pre-game spread/rest days/home-away).
- **Pros:** Likely the single biggest lever to improve Q1/Q2 predictions during Goal #2.
- **Cons:** Adds an external concept (market odds) that you may or may not want depending on whether your goal is pure play-by-play modeling vs. best possible win probability.

---

## Recommended Phased Rollout

If you approve these priorities, here is the cleanest order to implement them without mixing concerns:

1. **Phase 1 — Evaluation & Calibration Foundation (`maintenance/eval-and-calibration` off `dev`):**
   - Fix in-sample calibration using `game_id`-grouped out-of-sample / out-of-fold calibration + add **ECE** to `ProbabilityCalibrator` (**3.1, 3.4, N.2**).
   - Clean up `TTD.evaluate()` (drop duplicate key, add `zero_division=0`) and wire `TTD` into the notebook (**3.3**).
   - Add **naive prior** and **score+clock logistic** baselines + **Brier Skill Score** (**2.6, 3.2, 3.7**).
   - Add chronological expanding-window CV, train-vs-val gap, fold std/min/max, and quarter/closeness Brier+AUC slices (**3.1, 3.5, 3.6, 3.8**).
   - Add **SHAP** summary plots and directionality check (**3.9**), plus a lightweight JSON/CSV **run ledger** (**5.1**).
2. **Phase 2 — Pipeline Validation & Feature Engineering (`feature/pipeline-and-features` off `dev`):**
   - Add lightweight Checkpoint 1 & 2 checks (schema, keys, nulls, bounds, category drift, grain, transform parity, univariate leakage screen) (**1.1–1.5, 2.1–2.5**).
   - Parameterize `target_team` in `featEng` and pull **opponent cumulative stats + turnovers + EPA + `nflfastR` `wp` benchmark** (eval only!) in `data_sourcing.R` (**N.1, N.5**).
   - Compare each new feature group directly against Phase 1's standardized scoreboard (**3.13**).
3. **Phase 3 — Hygiene & Deeper Diagnostics (`maintenance/repo-hygiene` or optional follow-up):**
   - `README.md`, `data/stadium_mapping.csv` tracking decision, determinism/smoothness & label-shuffle tests (**3.11, 4.1**), early stopping / learning curves (**3.10**), era slices (**N.4**), and optional monotonicity tests (**N.3**).
