import os

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from sklearn.calibration import calibration_curve
from sklearn.isotonic import IsotonicRegression
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import brier_score_loss
from sklearn.model_selection import GroupKFold


def expected_calibration_error(y_true, y_proba, n_bins=10):
    """Compute weighted Expected Calibration Error (ECE) across uniform bins.

    Args:
        y_true: True binary labels (0/1).
        y_proba: Predicted positive-class probabilities in ``[0, 1]``.
        n_bins: Number of equal-width probability bins.

    Returns:
        Scalar ECE value in ``[0, 1]``; lower is better.
    """
    y_true = np.asarray(y_true, dtype=float)
    y_proba = np.asarray(y_proba, dtype=float)
    if y_true.size == 0:
        return np.nan

    bin_edges = np.linspace(0.0, 1.0, n_bins + 1)
    bin_ids = np.clip(np.digitize(y_proba, bin_edges[1:-1], right=False), 0, n_bins - 1)

    ece = 0.0
    n = len(y_true)
    for b in range(n_bins):
        mask = bin_ids == b
        count = int(mask.sum())
        if count == 0:
            continue
        acc = float(y_true[mask].mean())
        conf = float(y_proba[mask].mean())
        ece += (count / n) * abs(acc - conf)
    return float(ece)


def _wilson_ci(successes, n, z=1.959963984540054):
    """Return 95% Wilson score confidence interval bounds for a proportion."""
    if n == 0:
        return np.nan, np.nan
    p = successes / n
    denom = 1.0 + (z ** 2) / n
    center = (p + (z ** 2) / (2.0 * n)) / denom
    half = (z * np.sqrt((p * (1.0 - p) + (z ** 2) / (4.0 * n)) / n)) / denom
    return float(max(0.0, center - half)), float(min(1.0, center + half))


def bucket_separation_table(y_true, y_proba, n_bins=5):
    """Summarize realized outcome rates across coarse probability buckets.

    Computes equal-width buckets with sample counts, mean predicted probability,
    realized positive rate, 95% Wilson binomial confidence intervals, and an
    overall monotonicity flag indicating whether non-empty buckets rise strictly
    or non-decreasingly.

    Args:
        y_true: True binary labels (0/1).
        y_proba: Predicted positive-class probabilities in ``[0, 1]``.
        n_bins: Number of equal-width buckets (default 5: 0-20%, ..., 80-100%).

    Returns:
        pandas DataFrame with one row per bucket and a ``monotonic`` attribute in
        ``df.attrs['monotonic']``.
    """
    y_true = np.asarray(y_true, dtype=float)
    y_proba = np.asarray(y_proba, dtype=float)
    edges = np.linspace(0.0, 1.0, n_bins + 1)

    rows = []
    for i in range(n_bins):
        low, high = edges[i], edges[i + 1]
        if i == n_bins - 1:
            mask = (y_proba >= low) & (y_proba <= high)
        else:
            mask = (y_proba >= low) & (y_proba < high)
        count = int(mask.sum())
        if count > 0:
            successes = float(y_true[mask].sum())
            actual_rate = successes / count
            mean_pred = float(y_proba[mask].mean())
            ci_low, ci_high = _wilson_ci(successes, count)
        else:
            actual_rate = np.nan
            mean_pred = np.nan
            ci_low, ci_high = np.nan, np.nan

        rows.append({
            'bucket': f"{low:.0%}-{high:.0%}",
            'low': float(low),
            'high': float(high),
            'n': count,
            'mean_pred': mean_pred,
            'actual_rate': actual_rate,
            'ci_low': ci_low,
            'ci_high': ci_high,
        })

    df = pd.DataFrame(rows)
    valid_rates = df.loc[df['n'] > 0, 'actual_rate'].to_numpy()
    is_monotonic = bool(np.all(np.diff(valid_rates) >= 0)) if len(valid_rates) > 1 else True
    df['monotonic_ok'] = is_monotonic
    df.attrs['monotonic'] = is_monotonic
    return df


class ProbabilityCalibrator:
    """Post-hoc probability calibrator for classifier raw scores."""

    def __init__(self, method='platt'):
        """Initialize the calibrator with a scaling method.

        Args:
            method: Calibration method; ``'platt'`` (sigmoid), ``'isotonic'``,
                or ``'raw'`` (identity / no calibration).
        """
        if method not in ('platt', 'isotonic', 'raw'):
            raise ValueError("method must be 'platt', 'isotonic', or 'raw'")
        self.method = method
        self._calibrator = None
        self._is_fitted = False

    def __repr__(self):
        return f"ProbabilityCalibrator(method={self.method!r}, fitted={self._is_fitted})"

    def fit(self, y_true, y_proba):
        """Fit the calibrator on held-out raw probabilities and true labels.

        Platt scaling fits a logistic regression (equivalent to
        ``CalibratedClassifierCV`` with ``method='sigmoid'``). Isotonic fits a
        monotonic non-parametric mapping. ``'raw'`` acts as a no-op baseline.

        Args:
            y_true: True binary labels.
            y_proba: Out-of-sample raw predicted probabilities from the base
                classifier.

        Returns:
            self.
        """
        y_true = np.asarray(y_true)
        y_proba = np.asarray(y_proba, dtype=float)

        if self.method == 'raw':
            self._calibrator = None
        elif self.method == 'platt':
            self._calibrator = LogisticRegression(solver='lbfgs', max_iter=1000)
            self._calibrator.fit(y_proba.reshape(-1, 1), y_true)
        else:
            self._calibrator = IsotonicRegression(out_of_bounds='clip')
            self._calibrator.fit(y_proba, y_true)

        self._is_fitted = True
        return self

    def fit_oof(self, base_model_factory, X, y, groups, n_splits=5):
        """Generate group-aware out-of-fold raw probabilities and fit calibrator.

        Ensures no group (e.g., ``game_id``) appears in both the base model fit
        and the calibration prediction fold, avoiding in-sample overconfidence.

        Args:
            base_model_factory: Zero-argument callable returning an unfitted
                classifier with ``fit`` and ``predict_proba``.
            X: Training feature DataFrame or ndarray.
            y: Training binary target Series or ndarray.
            groups: Group identifier per row (e.g., ``game_id``).
            n_splits: Number of ``GroupKFold`` splits (capped at unique groups).

        Returns:
            Tuple ``(self, oof_proba)`` where ``oof_proba`` is aligned with ``X``.
        """
        y_arr = np.asarray(y)
        groups_arr = np.asarray(groups)
        unique_groups = np.unique(groups_arr)
        effective_splits = min(n_splits, len(unique_groups))
        if effective_splits < 2:
            raise ValueError("Need at least 2 unique groups for out-of-fold calibration.")

        gkf = GroupKFold(n_splits=effective_splits)
        oof_proba = np.full(len(y_arr), np.nan, dtype=float)

        for fit_idx, cal_idx in gkf.split(X, y_arr, groups_arr):
            if hasattr(X, 'iloc'):
                X_fit, X_cal = X.iloc[fit_idx], X.iloc[cal_idx]
            else:
                X_fit, X_cal = X[fit_idx], X[cal_idx]
            y_fit = y_arr[fit_idx]

            model = base_model_factory()
            model.fit(X_fit, y_fit)
            oof_proba[cal_idx] = model.predict_proba(X_cal)[:, 1]

        self.fit(y_arr, oof_proba)
        return self, oof_proba

    def calibrate(self, y_proba):
        """Map raw probabilities to calibrated probabilities.

        Args:
            y_proba: Raw predicted probabilities from the base classifier.

        Returns:
            Calibrated probability estimates clipped to ``[0, 1]``.
        """
        if not self._is_fitted:
            raise ValueError("Calibrator not fitted. Call fit() or fit_oof() first.")

        y_proba = np.asarray(y_proba, dtype=float)
        if self.method == 'raw':
            return np.clip(y_proba, 0.0, 1.0)
        if self.method == 'platt':
            return np.clip(self._calibrator.predict_proba(y_proba.reshape(-1, 1))[:, 1], 0.0, 1.0)
        return np.clip(self._calibrator.predict(y_proba), 0.0, 1.0)

    def brier_score(self, y_true, y_proba):
        """Compute the Brier score for predicted probabilities.

        Args:
            y_true: True binary labels.
            y_proba: Predicted probabilities (raw or calibrated).

        Returns:
            Brier score loss; lower is better.
        """
        return float(brier_score_loss(y_true, y_proba))

    def ece(self, y_true, y_proba, n_bins=10):
        """Compute Expected Calibration Error (ECE) for predicted probabilities."""
        return expected_calibration_error(y_true, y_proba, n_bins=n_bins)

    def plot_calibration_curve(
        self,
        y_true,
        y_proba,
        n_bins=10,
        title='Calibration Curve',
        save_path=None,
        raw_proba=None,
        label='Calibrated',
    ):
        """Plot a reliability diagram with optional raw-vs-calibrated overlay.

        Args:
            y_true: True binary labels.
            y_proba: Predicted probabilities to evaluate.
            n_bins: Number of bins for ``calibration_curve``.
            title: Plot title.
            save_path: Optional file path to save the figure.
            raw_proba: Optional uncalibrated raw probabilities to overlay.
            label: Legend label for ``y_proba``.

        Returns:
            Tuple of ``(fig, ax)``.
        """
        fig, ax = plt.subplots(figsize=(8, 6))

        if raw_proba is not None:
            raw_frac, raw_mean = calibration_curve(
                y_true, raw_proba, n_bins=n_bins, strategy='uniform'
            )
            ax.plot(raw_mean, raw_frac, 'o--', color='gray', label='Raw')

        fraction_pos, mean_pred = calibration_curve(
            y_true, y_proba, n_bins=n_bins, strategy='uniform'
        )
        ax.plot(
            mean_pred,
            fraction_pos,
            's-',
            color='#E31837',
            label=label,
        )
        ax.plot([0, 1], [0, 1], ':', color='black', label='Perfect calibration')
        ax.set_xlabel('Mean predicted probability')
        ax.set_ylabel('Fraction of positives')
        ax.set_title(title)
        ax.legend()
        ax.set_xlim(0, 1)
        ax.set_ylim(0, 1)

        if save_path:
            save_dir = os.path.dirname(save_path)
            if save_dir:
                os.makedirs(save_dir, exist_ok=True)
            fig.savefig(save_path, bbox_inches='tight')

        plt.show()
        return fig, ax
