#########################################
#### Reusable Evaluation & Governance ###
#########################################

from datetime import datetime, timezone
import json
from pathlib import Path
import subprocess

import numpy as np
import pandas as pd
from scipy.stats import wilcoxon

from .train_tune import TTD


def get_git_sha(repo_root=None):
    """Return the short git commit SHA for run lineage, or ``'unknown'``."""
    try:
        out = subprocess.check_output(
            ['git', 'rev-parse', '--short', 'HEAD'],
            cwd=str(repo_root) if repo_root else None,
            stderr=subprocess.DEVNULL,
            text=True,
        )
        return out.strip()
    except Exception:
        return 'unknown'


def validate_grain(
    df,
    group_col,
    id_col,
    segment_col=None,
    max_per_group_segment=None,
    time_col=None,
):
    """Verify entity/event grain and ID integrity before modeling.

    Checks that ``group_col`` and ``id_col`` exist, contain no nulls, and are
    unique at the ``(group_col, id_col)`` grain. Optionally verifies a row cap
    per ``(group_col, segment_col)`` slice (e.g., max 7 plays per game-quarter).

    Args:
        df: Prepared modeling DataFrame with metadata columns retained.
        group_col: Parent entity column (e.g., ``'game_id'``).
        id_col: Row-level event identifier (e.g., ``'play_id'``).
        segment_col: Optional sub-group column (e.g., ``'quarter'``).
        max_per_group_segment: Optional max rows allowed per ``(group_col, segment_col)``.
        time_col: Optional time-period column (e.g., ``'season'``) for summary stats.

    Returns:
        Dict summarizing row counts, unique groups, and pass status.

    Raises:
        ValueError: If any grain or null-integrity check fails.
    """
    required = [group_col, id_col] + ([segment_col] if segment_col else [])
    missing = [c for c in required if c not in df.columns]
    if missing:
        raise ValueError(f"Grain check failed: missing columns {missing}")

    null_groups = int(df[group_col].isna().sum())
    null_ids = int(df[id_col].isna().sum())
    if null_groups > 0 or null_ids > 0:
        raise ValueError(
            f"Grain check failed: null values found "
            f"({group_col}: {null_groups}, {id_col}: {null_ids})."
        )

    n_dups = int(df.duplicated(subset=[group_col, id_col]).sum())
    if n_dups > 0:
        raise ValueError(
            f"Grain check failed: {n_dups} duplicate ({group_col}, {id_col}) rows found."
        )

    max_observed = None
    if segment_col is not None:
        seg_counts = df.groupby([group_col, segment_col]).size()
        max_observed = int(seg_counts.max()) if not seg_counts.empty else 0
        if max_per_group_segment is not None and max_observed > max_per_group_segment:
            raise ValueError(
                f"Grain check failed: max rows per ({group_col}, {segment_col}) "
                f"is {max_observed}, expected <= {max_per_group_segment}."
            )

    summary = {
        'n_rows': int(len(df)),
        'n_groups': int(df[group_col].nunique()),
        'n_duplicates': n_dups,
        'max_per_group_segment': max_observed,
        'n_periods': int(df[time_col].nunique()) if time_col and time_col in df.columns else None,
        'grain_ok': True,
    }
    return summary


def evaluate_by_segment(
    df,
    y_true,
    y_proba,
    segment_col,
    group_col=None,
    threshold=0.5,
    n_bins=10,
    min_groups_warn=10,
):
    """Evaluate binary classification and calibration metrics per segment slice.

    Args:
        df: DataFrame containing ``segment_col`` (and optional ``group_col``).
        y_true: True binary labels aligned with ``df``.
        y_proba: Predicted probabilities aligned with ``df``.
        segment_col: Column defining slices (e.g., ``'quarter'``, ``'closeness'``).
        group_col: Optional entity column for unique group counts (e.g., ``'game_id'``).
        threshold: Decision threshold for threshold-dependent metrics.
        n_bins: Number of bins for ECE.
        min_groups_warn: Flag slices with fewer unique groups than this threshold.

    Returns:
        DataFrame with one row per segment containing counts, positive rate,
        ``TTD.evaluate_proba()`` metrics, and a ``low_sample_flag`` column.
    """
    tmp = pd.DataFrame({
        'segment': df[segment_col].astype(str).values,
        'y_true': np.asarray(y_true, dtype=int),
        'y_proba': np.asarray(y_proba, dtype=float),
    })
    if group_col and group_col in df.columns:
        tmp['group'] = df[group_col].values

    rows = []
    for seg_val, grp in tmp.groupby('segment', sort=True):
        metrics = TTD.evaluate_proba(
            grp['y_true'].values,
            grp['y_proba'].values,
            threshold=threshold,
            n_bins=n_bins,
        )
        n_groups = int(grp['group'].nunique()) if 'group' in grp.columns else np.nan
        low_sample = bool(n_groups < min_groups_warn) if 'group' in grp.columns else False

        row = {
            segment_col: seg_val,
            'n_rows': int(len(grp)),
            'n_groups': n_groups,
            'pos_rate': float(grp['y_true'].mean()),
            'single_class': bool(grp['y_true'].nunique() < 2),
            'low_sample_flag': low_sample,
        }
        row.update(metrics)
        rows.append(row)

    return pd.DataFrame(rows)


def compare_champion_challenger(
    champ_df,
    chall_df,
    group_col,
    id_col=None,
    y_col='y_true',
    proba_col='y_proba',
    threshold=0.5,
):
    """Compare incumbent (champion) vs candidate (challenger) on identical data.

    Reports metric deltas (challenger minus champion), binary prediction flip/churn
    rate at ``threshold``, and a paired Wilcoxon signed-rank test on per-group
    mean Brier error to avoid pseudoreplication across correlated rows.

    Args:
        champ_df: Champion predictions DataFrame.
        chall_df: Challenger predictions DataFrame on identical rows.
        group_col: Entity column for paired per-group testing (e.g., ``'game_id'``).
        id_col: Optional row-level ID column used with ``group_col`` for exact alignment.
        y_col: True label column name.
        proba_col: Predicted probability column name.
        threshold: Decision threshold for churn/flip calculation.

    Returns:
        Dict summarizing champion metrics, challenger metrics, deltas, churn
        rate, and paired per-group Wilcoxon test results.
    """
    join_keys = [group_col, id_col] if id_col else [group_col]

    if id_col:
        merged = champ_df[join_keys + [y_col, proba_col]].merge(
            chall_df[join_keys + [y_col, proba_col]],
            on=join_keys,
            suffixes=('_champ', '_chall'),
            how='inner',
        )
        if len(merged) != len(champ_df) or len(merged) != len(chall_df):
            raise ValueError(
                "Champion and challenger DataFrames do not align on identical keys."
            )
        y_true = merged[f'{y_col}_champ'].to_numpy(dtype=int)
        p_champ = merged[f'{proba_col}_champ'].to_numpy(dtype=float)
        p_chall = merged[f'{proba_col}_chall'].to_numpy(dtype=float)
        groups = merged[group_col].to_numpy()
    else:
        if len(champ_df) != len(chall_df):
            raise ValueError("Champion and challenger DataFrames must have equal length.")
        y_true = champ_df[y_col].to_numpy(dtype=int)
        p_champ = champ_df[proba_col].to_numpy(dtype=float)
        p_chall = chall_df[proba_col].to_numpy(dtype=float)
        groups = champ_df[group_col].to_numpy()

    champ_metrics = TTD.evaluate_proba(y_true, p_champ, threshold=threshold)
    chall_metrics = TTD.evaluate_proba(y_true, p_chall, threshold=threshold)

    pred_champ = (p_champ >= threshold).astype(int)
    pred_chall = (p_chall >= threshold).astype(int)
    churn_rate = float(np.mean(pred_champ != pred_chall))

    brier_df = pd.DataFrame({
        group_col: groups,
        'err_champ': (p_champ - y_true) ** 2,
        'err_chall': (p_chall - y_true) ** 2,
    }).groupby(group_col, as_index=False).mean()

    diffs = brier_df['err_chall'] - brier_df['err_champ']
    if len(diffs) >= 2 and np.any(diffs != 0):
        w_stat, w_pval = wilcoxon(brier_df['err_champ'], brier_df['err_chall'])
        w_stat, w_pval = float(w_stat), float(w_pval)
    else:
        w_stat, w_pval = np.nan, np.nan

    deltas = {
        f'{k}_delta': (
            float(chall_metrics[k] - champ_metrics[k])
            if not (np.isnan(chall_metrics[k]) or np.isnan(champ_metrics[k]))
            else np.nan
        )
        for k in ('brier_score', 'log_loss', 'roc_auc', 'ece', 'accuracy', 'f1')
    }

    return {
        'n_rows': int(len(y_true)),
        'n_groups': int(len(brier_df)),
        'champion': champ_metrics,
        'challenger': chall_metrics,
        'deltas': deltas,
        'prediction_churn_rate': churn_rate,
        'wilcoxon_stat': w_stat,
        'wilcoxon_pval': w_pval,
    }


def log_run_ledger(ledger_path, run_record):
    """Append a reproducible experiment record to a CSV run ledger.

    Automatically adds a UTC ISO timestamp if absent, serializes dict/list
    fields as compact JSON strings, and safely aligns headers if new columns
    are added in future runs.

    Args:
        ledger_path: Destination CSV path (e.g., ``outputs/run_ledger.csv``).
        run_record: Dict of run metadata, configs, and evaluation metrics.

    Returns:
        Path to the updated ledger CSV.
    """
    path = Path(ledger_path)
    path.parent.mkdir(parents=True, exist_ok=True)

    record = dict(run_record)
    record.setdefault('timestamp_utc', datetime.now(timezone.utc).isoformat(timespec='seconds'))
    for k, v in list(record.items()):
        if isinstance(v, (dict, list, tuple)):
            record[k] = json.dumps(v, sort_keys=True, default=str)

    new_row = pd.DataFrame([record])
    if path.exists():
        existing = pd.read_csv(path)
        combined = pd.concat([existing, new_row], ignore_index=True)
    else:
        combined = new_row

    combined.to_csv(path, index=False)
    return path
