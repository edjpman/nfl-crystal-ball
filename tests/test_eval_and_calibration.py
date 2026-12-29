import json
import numpy as np
import pandas as pd
import pytest
from sklearn.linear_model import LogisticRegression

from nfl_cb_main import (
    ProbabilityCalibrator,
    TTD,
    bucket_separation_table,
    compare_champion_challenger,
    compute_overfit_gap,
    evaluate_by_segment,
    expected_calibration_error,
    expanding_year_splits,
    log_run_ledger,
    skill_score,
    summarize_cv_folds,
    validate_grain,
)


def _make_synthetic_df(n_seasons=10, games_per_season=8, plays_per_quarter=4, seed=42):
    rng = np.random.default_rng(seed)
    rows = []
    for s_idx in range(n_seasons):
        season = 2015 + s_idx
        for g_idx in range(games_per_season):
            game_id = f"{season}_{g_idx:02d}"
            base_strength = rng.normal(0.0, 1.0)
            target = int(base_strength + rng.normal(0.0, 0.5) > 0)
            for qtr in [1, 2, 3, 4]:
                for p_idx in range(plays_per_quarter):
                    score_diff = base_strength * 7.0 + rng.normal(0.0, 3.0)
                    clock = ((qtr - 1) * 4 + p_idx + 1) / 16.0
                    rows.append({
                        'season': season,
                        'game_id': game_id,
                        'play_id': qtr * 100 + p_idx,
                        'quarter': qtr,
                        'cum_score_dif': score_diff,
                        'game_clock_pressure': clock,
                        'extra_feat': rng.normal(),
                        'target': target,
                    })
    return pd.DataFrame(rows)


def test_validate_grain_passes_and_catches_errors():
    df = _make_synthetic_df(n_seasons=2, games_per_season=3, plays_per_quarter=3)
    summary = validate_grain(
        df,
        group_col='game_id',
        id_col='play_id',
        segment_col='quarter',
        max_per_group_segment=3,
        time_col='season',
    )
    assert summary['grain_ok'] is True
    assert summary['n_groups'] == 6
    assert summary['n_periods'] == 2

    dup_df = pd.concat([df, df.iloc[[0]]], ignore_index=True)
    with pytest.raises(ValueError, match="duplicate"):
        validate_grain(dup_df, group_col='game_id', id_col='play_id')

    null_df = df.copy()
    null_df.loc[0, 'game_id'] = None
    with pytest.raises(ValueError, match="null"):
        validate_grain(null_df, group_col='game_id', id_col='play_id')

    with pytest.raises(ValueError, match="expected <="):
        validate_grain(
            df,
            group_col='game_id',
            id_col='play_id',
            segment_col='quarter',
            max_per_group_segment=2,
        )


def test_expanding_year_splits_strict_temporal_order():
    df = _make_synthetic_df(n_seasons=10, games_per_season=2, plays_per_quarter=2)
    splits = expanding_year_splits(
        df, time_col='season', min_train_seasons=6, dev_size=1, test_size=1
    )
    assert len(splits) == 3
    for tr, dv, te in splits:
        assert len(tr) >= 6
        assert len(dv) == 1
        assert len(te) == 1
        assert max(tr) < min(dv) < min(te)


def test_ttd_evaluate_removes_duplicate_auc_and_handles_single_class():
    y_true = np.array([0, 0, 1, 1])
    probs = np.array([0.1, 0.4, 0.6, 0.9])
    metrics = TTD.evaluate_proba(y_true, probs, threshold=0.5)
    assert 'roc_auc' in metrics
    assert 'auc' not in metrics
    assert 'ece' in metrics
    assert metrics['roc_auc'] == pytest.approx(1.0)
    assert metrics['accuracy'] == pytest.approx(1.0)

    single = TTD.evaluate_proba(np.array([1, 1, 1]), np.array([0.7, 0.8, 0.9]))
    assert np.isnan(single['roc_auc'])
    assert single['precision_neg'] == 0.0


def test_baselines_lift_and_overfit_gap():
    df = _make_synthetic_df(n_seasons=4, games_per_season=10, plays_per_quarter=2)
    train_df = df[df['season'] < 2018]
    eval_df = df[df['season'] >= 2018]
    feats = ['cum_score_dif', 'game_clock_pressure', 'extra_feat']

    clf = LogisticRegression().fit(train_df[feats], train_df['target'])
    probs = clf.predict_proba(eval_df[feats])[:, 1]
    bundle = TTD.evaluate_with_baselines(
        train_df[feats],
        train_df['target'],
        eval_df[feats],
        eval_df['target'],
        model_proba=probs,
        baseline_features=['cum_score_dif', 'game_clock_pressure'],
        threshold=0.5,
    )
    assert 'bss_vs_prior' in bundle['lift']
    assert 'bss_vs_simple' in bundle['lift']
    assert bundle['lift']['bss_vs_prior'] > 0

    train_m = TTD.evaluate_proba(train_df['target'], clf.predict_proba(train_df[feats])[:, 1])
    gap = compute_overfit_gap(train_m, bundle['model'])
    assert set(gap.keys()) == {'brier_score_gap', 'log_loss_gap', 'roc_auc_gap'}
    assert skill_score(0.15, 0.25) == pytest.approx(0.4)


def test_oof_calibration_ece_and_bucket_separation():
    df = _make_synthetic_df(n_seasons=3, games_per_season=10, plays_per_quarter=3)
    X = df[['cum_score_dif', 'game_clock_pressure', 'extra_feat']]
    y = df['target']
    groups = df['game_id']

    cal = ProbabilityCalibrator(method='platt')
    _, oof_proba = cal.fit_oof(
        base_model_factory=lambda: LogisticRegression(max_iter=500),
        X=X,
        y=y,
        groups=groups,
        n_splits=5,
    )
    cal_proba = cal.calibrate(oof_proba)
    assert oof_proba.shape == (len(df),)
    assert np.all((cal_proba >= 0.0) & (cal_proba <= 1.0))
    assert 0.0 <= expected_calibration_error(y, cal_proba) <= 1.0

    buckets = bucket_separation_table(y, cal_proba, n_bins=5)
    assert len(buckets) == 5
    assert buckets['n'].sum() == len(df)
    assert isinstance(buckets.attrs['monotonic'], bool)


def test_segment_eval_champion_challenger_and_ledger(tmp_path):
    df = _make_synthetic_df(n_seasons=2, games_per_season=6, plays_per_quarter=2)
    y = df['target'].to_numpy()
    p_champ = np.clip(0.5 + 0.04 * df['cum_score_dif'].to_numpy(), 0.05, 0.95)
    p_chall = np.clip(0.5 + 0.07 * df['cum_score_dif'].to_numpy(), 0.05, 0.95)

    seg_df = evaluate_by_segment(
        df, y, p_chall, segment_col='quarter', group_col='game_id', threshold=0.5
    )
    assert len(seg_df) == 4
    assert 'brier_score' in seg_df.columns
    assert 'roc_auc' in seg_df.columns

    champ_df = df[['game_id', 'play_id']].copy()
    champ_df['y_true'] = y
    champ_df['y_proba'] = p_champ
    chall_df = df[['game_id', 'play_id']].copy()
    chall_df['y_true'] = y
    chall_df['y_proba'] = p_chall

    comp = compare_champion_challenger(champ_df, chall_df, group_col='game_id', id_col='play_id')
    assert comp['n_groups'] == 12
    assert 'brier_score_delta' in comp['deltas']
    assert 0.0 <= comp['prediction_churn_rate'] <= 1.0

    cv_df = pd.DataFrame({
        'Fold': [1, 2, 3],
        'brier_cal': [0.16, 0.18, 0.17],
        'roc_auc': [0.80, 0.84, 0.82],
    })
    stab = summarize_cv_folds(cv_df)
    assert list(stab.columns) == ['mean', 'std', 'min', 'max']

    ledger = tmp_path / 'run_ledger.csv'
    log_run_ledger(ledger, {'git_sha': 'abc123', 'xgb_params': {'max_depth': 4}, 'brier': 0.16})
    log_run_ledger(ledger, {'git_sha': 'def456', 'xgb_params': {'max_depth': 3}, 'brier': 0.15, 'new_col': 1})
    out = pd.read_csv(ledger)
    assert len(out) == 2
    assert json.loads(out.loc[0, 'xgb_params']) == {'max_depth': 4}
