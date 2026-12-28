# Repo Cleanup & Improvement Review (`dev` Branch)

**Base branch:** `origin/dev` (`f43ab71`)  
**Review branch:** `maintenance/repo-cleanup-review`  
**Status:** Planning / review only — no code changes have been made yet.

This document summarizes the five cleanup and modeling issues identified during the review of `dev`. Each item begins with a short, plain-English summary so you can scan it quickly, followed by the full technical details and reasoning. At the bottom is a suggested branching plan for your two main goals:

1. **Standardized, justifiable evaluation metrics** across the entire modeling process.
2. **Data pipeline cleanup and feature engineering improvements** to strengthen model performance.

> **Note on folder location:** This file lives in `notes/` rather than `docs/` because `docs/` is listed in `.gitignore` on `dev`.

---

## 1. In-Sample Probability Calibration (Why Brier Score Got Worse)

### Simple Explanation
Right now, the model is being graded on how "confident" it is using the **same training data it just studied**. Because it already memorized those plays, it looks overly confident, so the calibration step pushes probabilities even further toward 0 and 1. As a result, calibration actually makes our probability estimates **worse** on unseen test games (`0.169` → `0.191` Brier score; lower is better).

### Detailed Explanation & Reasoning
- **Where it happens:** `notebooks/chief_wins.ipynb` (Cell 9).
- **Current code:**
  ```python
  chiefs_xgb.fit(X_train, y_train)

  _, X_cal, _, y_cal = train_test_split(
      X_train, y_train, test_size=0.2, stratify=y_train, random_state=TRAIN_CFG['random_seed']
  )
  y_cal_proba = chiefs_xgb.predict_proba(X_cal)[:, 1]
  calibrator = ProbabilityCalibrator(method='platt')
  calibrator.fit(y_cal, y_cal_proba)
  ```
- **Why this is a problem:**
  - `X_cal` is sampled from `X_train`, which `chiefs_xgb` was already fit on moments earlier.
  - With `max_depth=7`, XGBoost fits training examples very tightly and outputs sharp (overconfident) probabilities on `X_train` — including `X_cal`.
  - When `ProbabilityCalibrator(method='platt')` fits logistic regression on those in-sample probabilities, it learns an overly steep scaling curve.
  - In the saved notebook output on `dev`, this directly caused:
    - Raw Brier Score: **`0.169`**
    - Calibrated Brier Score: **`0.191`** (worse than raw)
    - Median model confidence across quarters jumped to **`0.891` (Q1) → `0.967` (Q4)**, compared to **`0.598` → `0.880`** on `main` (before calibration was added).
- **Recommended fix:**
  - Split `X_train` into **disjoint** `X_fit` and `X_cal` sets **before** fitting the base XGBoost model, ideally grouped by `game_id` or `season` so plays from the same game never appear in both sets.
  - Alternatively, fit the calibrator on **out-of-fold** predictions produced via cross-validation inside the training set.
  - Always report both raw and calibrated Brier score / log loss side by side, and only enable post-hoc calibration if it demonstrably improves held-out calibration metrics.
- **Connection to your goals:** Directly essential for Goal #1 (standardized, justifiable evaluation metrics) — win-probability models must have trustworthy, well-calibrated probabilities.

---

## 2. Duplicate Metric & Unused `TTD` Wrapper Methods

### Simple Explanation
Our helper class `TTD` already calculates evaluation metrics (including Brier score and ROC-AUC), but it calculates ROC-AUC twice under two different names, and the notebook doesn't actually use `TTD.train()` or `TTD.evaluate()` — it recalculates a different set of metrics by hand. That makes it easy for evaluations to drift out of sync.

### Detailed Explanation & Reasoning
- **Where it happens:**
  - `nfl_cb_main/train_tune.py` — `TTD.evaluate()` (lines 110–134) and `TTD.train()` (line 73).
  - `notebooks/chief_wins.ipynb` — Cell 9.
- **Current code (`nfl_cb_main/train_tune.py`, lines 125–134):**
  ```python
  return {
      'accuracy': accuracy_score(y_test, preds),
      'log_loss': log_loss(y_test, probs),
      'auc': roc_auc_score(y_test, probs),
      'brier_score': brier_score_loss(y_test, probs),
      'roc_auc': roc_auc_score(y_test, probs),
      'precision': precision_score(y_test, preds),
      'recall': recall_score(y_test, preds),
      'f1': f1_score(y_test, preds)
  }
  ```
- **Why this is a problem:**
  - `'auc'` and `'roc_auc'` compute the exact same `roc_auc_score(y_test, probs)` value twice.
  - `notebooks/chief_wins.ipynb` calls `chiefs_xgb.fit(X_train, y_train)` and manually computes `accuracy`, `precision`, `recall`, `f1`, and `brier_score`, completely skipping `TTD.train()` and `TTD.evaluate()`. As a result, **`log_loss` and `roc_auc` are missing from the notebook's CV summary**, even though they are standard threshold-independent metrics for probability models.
  - Threshold-dependent metrics (`accuracy`, `precision`, `recall`, `f1`) are sensitive to the hardcoded `threshold: 0.6` in `config.yaml`, whereas proper scoring rules (`brier_score`, `log_loss`) and ranking metrics (`roc_auc`) evaluate the raw/calibrated probability quality directly.
  - Having `TTD.evaluate()` also support `zero_division=0` prevents warnings/errors on small quarter slices.
- **Recommended fix:**
  - Remove the duplicate `'auc'` key (or standardize on one name across the repo) in `TTD.evaluate()`, add `zero_division=0` to precision/recall/f1, and optionally support computing class-specific metrics (`win`/`loss`) and quarter-level breakdowns in one place.
  - Update the notebook to call `ttd.train()` and `ttd.evaluate()` instead of duplicating metric logic.
  - Consider adding a calibration metric (e.g., Expected Calibration Error / ECE) and a baseline comparison row (e.g., constant 0.5 / class-prior predictor) so every run explains *why* the model beats a naive baseline.
- **Connection to your goals:** Core foundation for Goal #1 — one single source of truth for evaluation metrics.

---

## 3. Validation Split Design, Game ID Grouping & Unused Dev Set

### Simple Explanation
Three evaluation hygiene issues make our validation less realistic than real-world use:
1. We test on **random combinations of past and future seasons** instead of always training on the past to predict the future.
2. When running statistical tests by game, we **guess a fake game ID** using season + opponent + max temperature instead of using the real `game_id`.
3. There is **no dev/validation split** for tuning hyperparameters or choosing the decision threshold (`0.6`).

### Detailed Explanation & Reasoning
- **Where it happens:**
  - `notebooks/chief_wins.ipynb` — Cell 7 (`test_folds`), Cell 9 (training/eval loop), and Cell 11 (`unq_game_id`).
- **What's currently happening:**
  1. **Random season folds:** `random.sample(list(combinations(all_years, test_size)), n_folds)` picks random 4-year subsets from 2009–2024 (e.g., Fold 2 tests on `[2009, 2012, 2020, 2024]` while training on `2010–2011, 2013–2019, 2021–2023`). That lets future eras of the Chiefs (and NFL rule/scoring changes) predict earlier eras.
  2. **Synthetic game identifier:** In Cell 11:
     ```python
     combined_df['unq_game_id'] = combined_df.groupby(['season', 'opp_team', 'temperature_2m_max']).ngroup()
     ```
     Because `game_id` is dropped in Cell 5, this proxy can collide if KC plays the same opponent twice in a season (e.g., AFC West rivals or playoffs) at the same daily max temperature, and it silently drops rows if `temperature_2m_max` is `NaN`.
  3. **No dev set:** `TTD.ttd_year_splits()` already supports `dev_seasons`, but Cell 9 passes `dev_seasons=None`. That leaves no clean holdout for hyperparameter tuning, feature selection, or justifying the `threshold: 0.6` cutoff in `config.yaml`.
- **Recommended fix:**
  - Keep `game_id` in the DataFrame as a metadata column (excluded from `X_cols`) and use it directly for game-level grouping in statistical tests (and for any group-aware splits).
  - Add a **chronological / expanding-window** validation option (e.g., train on seasons `<= Y-1`, validate on `Y`, test on `Y+1`) so evaluation matches real-world forecasting. Random season-combo CV can be kept as a secondary diagnostic if desired, clearly labeled as non-chronological.
  - Wire up `dev_seasons` when tuning hyperparameters or selecting the classification threshold so `test_seasons` stay strictly untouched.
- **Connection to your goals:** Directly supports Goal #1 (justifiable, defensible evaluation) and Goal #2 (cleanly measuring whether new features genuinely help on future unseen seasons).

---

## 4. Feature Engineering & Team Generalization Gaps

### Simple Explanation
The R data script was cleaned up to work for *any* team (`TEAM <- "KC"`), but the Python feature engineering still hardcodes `'KC'`. More importantly, the dataset only tracks **one team's offensive plays** and leaves out the opponent's offensive/defensive play stats — so the model is missing half of the game story.

### Detailed Explanation & Reasoning
- **Where it happens:**
  - `nfl_cb_main/data_loader.py` — `featEng.feature_addition()` (lines 105–106 for hardcoded `'KC'`, line 148 for `score_momentum`).
  - `data_sourcing.R` — lines 9, 149, and 207 (`pbp2$posteam == TEAM`, `pbp_non_cumm$posteam == TEAM`).
- **Details & reasoning:**
  1. **Hardcoded `'KC'` in Python:** `data_sourcing.R` defines `TEAM <- "KC"` and renames `chiefs_score` → `team_score`, and `config.yaml` defines `data.target_team: KC`. However, `featEng.feature_addition()` still does:
     ```python
     df['opp_team'] = np.where(df['home_team'] == 'KC', df['away_team'],
                               np.where(df['away_team'] == 'KC', df['home_team'], None))
     ```
     Passing `target_team` into `featEng.__init__()` removes this mismatch cleanly.
  2. **Missing opponent play-by-play stats:** In `data_sourcing.R`, cumulative stats (`cum_qb_hits`, `cum_sacks`, `cum_ydsgain`, `cum_3dc`, etc.) are computed when `posteam == TEAM`, and rows for the opponent's offensive snaps are filtered out. The model sees KC's cumulative offense + the current score, **not** the opponent's cumulative yards, sacks taken, turnovers, or 3rd-down efficiency.
  3. **High-signal NFL features not yet included:** Because `nflfastR` already has rich play-level fields, candidate features for Goal #2 include:
     - Turnovers (interceptions, fumbles lost) and turnover differential.
     - EPA (expected points added) per play / cumulative EPA.
     - Opponent cumulative offensive stats (yards/play, sacks, penalties, 3rd-down rate).
     - Pre-game context (home/away indicator, rest days, betting spread/total if desired, or rolling prior-game efficiency).
     - Checking `score_momentum` (`diff(3)` of `cum_score_dif` within `game_id`): it is currently computed before filtering to the last 7 plays per quarter (good), so verifying its ordering by `play_id` guarantees it truly captures the previous 3 plays.
- **Recommended fix:**
  - Parameterize `target_team` in `featEng` from `config.yaml` (and align column names so they aren't KC-specific).
  - Refactor `data_sourcing.R` to compute cumulative stats for **both** the target team and the opponent, and check which `nflfastR` fields (e.g., turnovers, EPA, timeouts remaining, field position) are worth adding.
  - Validate every new feature against a fixed baseline using the standardized evaluation suite from Goals #1.
- **Connection to your goals:** Directly targets Goal #2 (improving features and cleaning up the data-sourcing pipeline).

---

## 5. Repo Hygiene, Missing Assets & Unused Dependencies

### Simple Explanation
A few small housekeeping gaps make it hard for someone else (or a fresh clone) to reproduce the pipeline cleanly: `data_sourcing.R` expects a `stadium_mapping.csv` file that isn't tracked in git, `README.md` is still one line, and `shap` is listed in `requirements.txt` even though it isn't used anywhere yet.

### Detailed Explanation & Reasoning
- **Where it happens:**
  - `.gitignore` (ignores `*.csv`, which also hides `data/stadium_mapping.csv`).
  - `data_sourcing.R` line 15 (`read.csv("./data/stadium_mapping.csv", stringsAsFactors = FALSE)`).
  - `README.md` (currently just `# nfl-crystal-ball`).
  - `requirements.txt` (includes `shap==0.46.0`).
  - No `tests/` directory or standalone training script yet.
- **Why this matters:**
  - Because `*.csv` is globally ignored, a fresh clone of the repo cannot run `data_sourcing.R` without manually recreating `data/stadium_mapping.csv`. Allowing just that small reference table (`!data/stadium_mapping.csv` in `.gitignore`) or documenting its schema makes the pipeline reproducible.
  - `README.md` doesn't yet document how to configure `.env` / `config.yaml`, run `data_sourcing.R`, install `requirements.txt`, or execute the notebook.
  - Keeping `shap==0.46.0` is great if you plan to add SHAP feature-importance analysis as part of your standardized evaluation work (which actually pairs nicely with Goal #1!); otherwise it's an unused dependency.
  - Adding a few lightweight unit tests (e.g., `pytest` checks on `featEng`, `ProbabilityCalibrator`, and `TTD.evaluate()`) protects against regressions as you iterate on features.
- **Recommended fix:**
  - Un-ignore/track `data/stadium_mapping.csv` (or document/generate it cleanly), update `README.md` with setup and run instructions, decide whether to wire up `shap` for model explainability or remove it from `requirements.txt`, and add basic unit tests for `nfl_cb_main`.

---

## Suggested Branch & PR Organization

Because cleanup, evaluation metrics, and data/feature work are three distinct concerns, keeping them in **separate, small branches off `dev`** makes every PR easier to review, test, and roll back if a feature experiment doesn't improve performance:

| Order | Suggested Branch (off `dev`) | Scope | Items Covered |
| --- | --- | --- | --- |
| 1 | `maintenance/repo-cleanup-review` *(this branch)* | Documentation & review checklist (no code changes) | This document |
| 2 | `maintenance/eval-and-calibration` | Fix in-sample calibration bug, clean up `TTD.evaluate()`, add `game_id` + chronological CV + baseline comparison (and optionally SHAP summary) | Points **#1**, **#2**, **#3** |
| 3 | `feature/pipeline-and-features` | Parameterize `target_team` in `featEng`, clean up `data_sourcing.R`, add opponent/turnover/EPA features, re-evaluate against the new baseline | Point **#4** |
| 4 | `maintenance/repo-hygiene` *(can fold into #1 or run anytime)* | `README.md`, `data/stadium_mapping.csv` tracking decision, `requirements.txt` cleanup, lightweight unit tests for `nfl_cb_main` | Point **#5** |

**Why this order works best:** Doing evaluation/calibration **before** feature engineering gives you a trustworthy scoreboard first. Once the evaluation pipeline is standardized and bug-free (with raw vs calibrated Brier score, log loss, ROC-AUC, and chronological splits), you can reliably tell whether each new feature in branch #3 actually improves the model.
