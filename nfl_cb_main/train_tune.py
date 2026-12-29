#################################
####### Train/Tune Class ########
#################################

import numpy as np
import pandas as pd
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import (
    accuracy_score,
    brier_score_loss,
    f1_score,
    log_loss,
    precision_score,
    recall_score,
    roc_auc_score,
)
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import StandardScaler

from .calibration import expected_calibration_error


def expanding_year_splits(
    dataset,
    time_col='season',
    min_train_seasons=6,
    dev_size=1,
    test_size=1,
):
    """Build chronological expanding-window (train, dev, test) season tuples.

    Guarantees strict temporal ordering: ``max(train) < min(dev) < min(test)``
    (or ``max(train) < min(test)`` when ``dev_size == 0``).

    Args:
        dataset: DataFrame containing ``time_col``.
        time_col: Column representing discrete time periods (e.g., ``'season'``).
        min_train_seasons: Minimum number of historical periods in the first fold.
        dev_size: Number of consecutive validation periods between train and test.
        test_size: Number of consecutive holdout test periods per fold.

    Returns:
        List of ``(train_seasons, dev_seasons, test_seasons)`` lists.
    """
    seasons = sorted(dataset[time_col].unique())
    if min_train_seasons < 1 or dev_size < 0 or test_size < 1:
        raise ValueError("min_train_seasons >= 1, dev_size >= 0, and test_size >= 1 required.")

    splits = []
    min_total = min_train_seasons + dev_size + test_size
    if len(seasons) < min_total:
        raise ValueError(
            f"Need at least {min_total} unique periods in '{time_col}', found {len(seasons)}."
        )

    for train_end in range(min_train_seasons, len(seasons) - dev_size - test_size + 1):
        train_seasons = list(seasons[:train_end])
        dev_seasons = list(seasons[train_end : train_end + dev_size]) if dev_size > 0 else []
        test_seasons = list(seasons[train_end + dev_size : train_end + dev_size + test_size])
        splits.append((train_seasons, dev_seasons, test_seasons))

    return splits


def skill_score(model_loss, baseline_loss):
    """Compute skill score ``1 - (model_loss / baseline_loss)`` for a loss metric.

    Positive values indicate improvement over the baseline; 0 means equal;
    negative means worse than the baseline.
    """
    if baseline_loss is None or np.isnan(baseline_loss) or baseline_loss == 0:
        return np.nan
    return float(1.0 - (model_loss / baseline_loss))


def compute_overfit_gap(train_metrics, eval_metrics, keys=('brier_score', 'log_loss', 'roc_auc')):
    """Compute train-vs-eval metric gaps for overfitting diagnostics.

    For loss metrics (lower is better), ``eval - train > 0`` indicates overfitting.
    For score metrics like ``roc_auc`` (higher is better), ``train - eval > 0``
    indicates overfitting.
    """
    gaps = {}
    for key in keys:
        t_val = train_metrics.get(key, np.nan)
        e_val = eval_metrics.get(key, np.nan)
        if np.isnan(t_val) or np.isnan(e_val):
            gaps[f'{key}_gap'] = np.nan
        elif key == 'roc_auc':
            gaps[f'{key}_gap'] = float(t_val - e_val)
        else:
            gaps[f'{key}_gap'] = float(e_val - t_val)
    return gaps


def summarize_cv_folds(cv_results, metric_cols=None):
    """Return mean, std, min, and max stability summary across CV folds."""
    if metric_cols is None:
        metric_cols = [
            c for c in cv_results.columns
            if c not in ('Fold', 'train_seasons', 'dev_seasons', 'test_seasons')
            and pd.api.types.is_numeric_dtype(cv_results[c])
        ]
    summary = cv_results[metric_cols].agg(['mean', 'std', 'min', 'max']).T
    return summary


def compute_shap_summary(model, X_sample, top_n=15):
    """Compute mean |SHAP| importance and feature-direction correlation.

    Uses ``shap.TreeExplainer`` for tree-based estimators and computes the
    Pearson correlation between each feature's value and its SHAP contribution
    to verify domain directionality (e.g., larger score lead -> higher win prob).

    Args:
        model: Fitted tree estimator (e.g., ``XGBClassifier``).
        X_sample: Feature DataFrame used for attribution.
        top_n: Maximum number of top features to return (``None`` for all).

    Returns:
        Tuple ``(summary_df, shap_values)``.
    """
    import shap

    explainer = shap.TreeExplainer(model)
    shap_values = explainer.shap_values(X_sample)
    if isinstance(shap_values, list):
        shap_arr = np.asarray(shap_values[1])
    else:
        shap_arr = np.asarray(shap_values)

    rows = []
    for idx, col in enumerate(X_sample.columns):
        feat_vals = pd.to_numeric(X_sample[col], errors='coerce').to_numpy(dtype=float)
        sv = shap_arr[:, idx]
        valid = np.isfinite(feat_vals) & np.isfinite(sv)
        if valid.sum() > 2 and np.std(feat_vals[valid]) > 0 and np.std(sv[valid]) > 0:
            corr = float(np.corrcoef(feat_vals[valid], sv[valid])[0, 1])
        else:
            corr = np.nan
        rows.append({
            'feature': col,
            'mean_abs_shap': float(np.mean(np.abs(sv))),
            'direction_corr': corr,
        })

    summary_df = (
        pd.DataFrame(rows)
        .sort_values('mean_abs_shap', ascending=False)
        .reset_index(drop=True)
    )
    if top_n is not None:
        summary_df = summary_df.head(top_n).reset_index(drop=True)

    return summary_df, shap_arr


class TTD:

    def __init__(self, model_type, model):
        """Initialize a train-tune-deploy wrapper around a model instance.

        Args:
            model_type: Identifier for the model pipeline (e.g. ``'bin-xgb'``).
            model: A scikit-learn–compatible estimator to train and evaluate.
        """
        self.model_type = model_type
        self.model = model

    def __repr__(self):
        return f"TTD(model_type={self.model_type!r}, model={self.model!r})"

    def ttd_year_splits(
        self,
        dataset,
        x_col,
        y_col,
        time_col='season',
        train_seasons=None,
        dev_seasons=None,
        test_seasons=None,
    ):
        """Split a dataset into train, optional dev, and test sets by period.

        Args:
            dataset: Full DataFrame containing features, target, and time column.
            x_col: Feature column name or list of feature column names.
            y_col: Target column name.
            time_col: Column used to assign rows to season-based splits.
            train_seasons: Season values included in the training set.
            dev_seasons: Optional season values included in the dev set.
            test_seasons: Season values included in the test set.

        Returns:
            A tuple ``(X_train, X_dev, X_test, y_train, y_dev, y_test)``; dev
            arrays are ``None`` when ``dev_seasons`` is not provided.
        """
        if train_seasons is None or test_seasons is None:
            raise ValueError("Must provide train_seasons and test_seasons.")

        train_df = dataset[dataset[time_col].isin(train_seasons)].copy()
        test_df = dataset[dataset[time_col].isin(test_seasons)].copy()

        X_train = train_df[x_col]
        y_train = train_df[y_col]

        X_test = test_df[x_col]
        y_test = test_df[y_col]

        if dev_seasons:
            dev_df = dataset[dataset[time_col].isin(dev_seasons)].copy()
            X_dev = dev_df[x_col]
            y_dev = dev_df[y_col]
        else:
            X_dev = None
            y_dev = None

        return X_train, X_dev, X_test, y_train, y_dev, y_test

    def train(self, X_train, y_train, eval_set=None, verbose=False):
        """Fit the wrapped model on training features and labels.

        Args:
            X_train: Training feature matrix.
            y_train: Training target vector.
            eval_set: Optional validation list ``[(X_val, y_val)]`` for boosting
                models configured with ``early_stopping_rounds``.
            verbose: Verbosity passed through to estimators that support it.

        Returns:
            The fitted model returned by the underlying estimator's ``fit`` method.
        """
        if self.model_type == 'bin-xgb':
            if eval_set is not None:
                return self.model.fit(X_train, y_train, eval_set=eval_set, verbose=verbose)
            return self.model.fit(X_train, y_train)
        return self.model.fit(X_train, y_train)

    def predict(self, X):
        """Generate class predictions for the given features.

        Args:
            X: Feature matrix to predict on.

        Returns:
            An array of predicted class labels.
        """
        return self.model.predict(X)

    def predict_proba(self, X):
        """Generate class probability estimates for the given features.

        Args:
            X: Feature matrix to score.

        Returns:
            A 2-D array of predicted class probabilities.
        """
        return self.model.predict_proba(X)

    @staticmethod
    def evaluate_proba(y_true, probs, threshold=0.5, n_bins=10):
        """Compute standardized binary classification and calibration metrics.

        Single source of truth for probability-based evaluation across raw,
        calibrated, baseline, and segment slices. Safely returns ``NaN`` for
        ``roc_auc`` and ``log_loss`` when ``y_true`` contains only one class.

        Args:
            y_true: True binary labels (0/1).
            probs: Predicted positive-class probabilities in ``[0, 1]``.
            threshold: Probability cutoff for class predictions.
            n_bins: Number of bins for Expected Calibration Error (ECE).

        Returns:
            Dict containing primary ranking/calibration metrics (``brier_score``,
            ``log_loss``, ``roc_auc``, ``ece``) and threshold-dependent metrics
            (``accuracy``, ``precision``, ``recall``, ``f1``, plus class-specific
            ``precision_pos/neg``, ``recall_pos/neg``, ``f1_pos/neg``).
        """
        y_arr = np.asarray(y_true, dtype=int)
        p_arr = np.clip(np.asarray(probs, dtype=float), 1e-15, 1.0 - 1e-15)
        preds = (p_arr >= threshold).astype(int)

        has_both_classes = len(np.unique(y_arr)) > 1
        roc_auc = float(roc_auc_score(y_arr, p_arr)) if has_both_classes else np.nan
        ll = float(log_loss(y_arr, p_arr, labels=[0, 1]))

        prec_pos = float(precision_score(y_arr, preds, pos_label=1, zero_division=0))
        rec_pos = float(recall_score(y_arr, preds, pos_label=1, zero_division=0))
        f1_pos = float(f1_score(y_arr, preds, pos_label=1, zero_division=0))

        prec_neg = float(precision_score(y_arr, preds, pos_label=0, zero_division=0))
        rec_neg = float(recall_score(y_arr, preds, pos_label=0, zero_division=0))
        f1_neg = float(f1_score(y_arr, preds, pos_label=0, zero_division=0))

        return {
            'brier_score': float(brier_score_loss(y_arr, p_arr)),
            'log_loss': ll,
            'roc_auc': roc_auc,
            'ece': expected_calibration_error(y_arr, p_arr, n_bins=n_bins),
            'accuracy': float(accuracy_score(y_arr, preds)),
            'precision': prec_pos,
            'recall': rec_pos,
            'f1': f1_pos,
            'precision_pos': prec_pos,
            'recall_pos': rec_pos,
            'f1_pos': f1_pos,
            'precision_neg': prec_neg,
            'recall_neg': rec_neg,
            'f1_neg': f1_neg,
        }

    def evaluate(self, X_test, y_test, threshold=0.5, n_bins=10):
        """Compute standardized classification metrics at a probability threshold.

        Args:
            X_test: Test feature matrix.
            y_test: True test labels.
            threshold: Probability cutoff for assigning the positive class.
            n_bins: Number of bins for Expected Calibration Error (ECE).

        Returns:
            Dict of metric names to scalar scores from ``evaluate_proba()``.
        """
        probs = self.predict_proba(X_test)[:, 1]
        return self.evaluate_proba(y_test, probs, threshold=threshold, n_bins=n_bins)

    @classmethod
    def evaluate_with_baselines(
        cls,
        X_train,
        y_train,
        X_eval,
        y_eval,
        model_proba,
        baseline_features=None,
        threshold=0.5,
        n_bins=10,
    ):
        """Evaluate model probabilities alongside naive prior and simple logistic baselines.

        Args:
            X_train: Training feature DataFrame.
            y_train: Training binary labels.
            X_eval: Evaluation feature DataFrame.
            y_eval: Evaluation binary labels.
            model_proba: Predicted positive-class probabilities from the main model.
            baseline_features: Subset of feature columns for the simple logistic
                baseline (e.g., ``['cum_score_dif', 'game_clock_pressure']``).
            threshold: Decision threshold for threshold-dependent metrics.
            n_bins: Number of bins for ECE.

        Returns:
            Dict with keys ``'model'``, ``'prior_baseline'``, ``'simple_baseline'``
            (when ``baseline_features`` are available), and ``'lift'`` containing
            Brier and Log-Loss Skill Scores.
        """
        model_metrics = cls.evaluate_proba(y_eval, model_proba, threshold=threshold, n_bins=n_bins)

        prior_prob = float(np.mean(y_train))
        prior_preds = np.full(len(y_eval), prior_prob, dtype=float)
        prior_metrics = cls.evaluate_proba(y_eval, prior_preds, threshold=threshold, n_bins=n_bins)

        lift = {
            'bss_vs_prior': skill_score(model_metrics['brier_score'], prior_metrics['brier_score']),
            'logloss_ss_vs_prior': skill_score(model_metrics['log_loss'], prior_metrics['log_loss']),
        }

        simple_metrics = None
        if baseline_features:
            available = [c for c in baseline_features if c in X_train.columns and c in X_eval.columns]
            if available:
                pipe = make_pipeline(
                    StandardScaler(),
                    LogisticRegression(solver='lbfgs', max_iter=1000),
                )
                X_tr_sub = X_train[available].fillna(0.0)
                X_ev_sub = X_eval[available].fillna(0.0)
                pipe.fit(X_tr_sub, y_train)
                simple_preds = pipe.predict_proba(X_ev_sub)[:, 1]
                simple_metrics = cls.evaluate_proba(
                    y_eval, simple_preds, threshold=threshold, n_bins=n_bins
                )
                lift['bss_vs_simple'] = skill_score(
                    model_metrics['brier_score'], simple_metrics['brier_score']
                )
                lift['logloss_ss_vs_simple'] = skill_score(
                    model_metrics['log_loss'], simple_metrics['log_loss']
                )

        return {
            'model': model_metrics,
            'prior_baseline': prior_metrics,
            'simple_baseline': simple_metrics,
            'lift': lift,
        }
