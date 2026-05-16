import numpy as np
from scipy import stats


def pointwise_ttest(groups, equal_var=False, alpha=0.05):
    """Independent two-sample t-test for a single time point.

    Parameters
    ----------
    groups : dict[str, np.ndarray]
        Mapping of group labels to fluorescence arrays at one time point.
    equal_var : bool, default False
        If ``True``, perform the standard independent t-test assuming equal
        population variances (Welch's t-test is used otherwise).
    alpha : float, default 0.05
        Significance threshold.

    Returns
    -------
    dict
        Keys: ``group_a``, ``group_b``, ``n_a``, ``n_b``, ``mean_a``,
        ``mean_b``, ``statistic``, ``p_value``, ``significant``.
    """
    labels = list(groups.keys())
    if len(labels) != 2:
        raise ValueError('pointwise_ttest requires exactly two groups')

    x, y = groups[labels[0]], groups[labels[1]]

    if len(x) > 1 and len(y) > 1:
        statistic, p_value = stats.ttest_ind(
            x, y, equal_var=equal_var, nan_policy='omit'
        )
    else:
        statistic, p_value = np.nan, np.nan

    return {
        'group_a': labels[0],
        'group_b': labels[1],
        'n_a': len(x),
        'n_b': len(y),
        'mean_a': np.mean(x) if len(x) else np.nan,
        'mean_b': np.mean(y) if len(y) else np.nan,
        'statistic': statistic,
        'p_value': p_value,
        'significant': p_value < alpha if not np.isnan(p_value) else False,
    }


def pointwise_shapiro(groups, alpha=0.05):
    """Shapiro-Wilk normality test for two groups at a single time point.

    Parameters
    ----------
    groups : dict[str, np.ndarray]
        Mapping of exactly two group labels to fluorescence arrays.
    alpha : float, default 0.05
        Significance threshold for deciding normality.

    Returns
    -------
    dict
        Keys: ``group_a``, ``group_b``, ``n_a``, ``n_b``,
        ``statistic_a``, ``statistic_b``, ``p_value_a``, ``p_value_b``,
        ``normal_a``, ``normal_b``.  ``normal_*`` is ``True`` when the
        null hypothesis of normality is *not* rejected (p >= alpha).
    """
    labels = list(groups.keys())
    if len(labels) != 2:
        raise ValueError('pointwise_shapiro requires exactly two groups')

    result = {'group_a': labels[0], 'group_b': labels[1]}

    for suffix, label in zip(('_a', '_b'), labels):
        values = groups[label]
        n = len(values)
        if n >= 3:
            statistic, p_value = stats.shapiro(values)
            normal = p_value >= alpha if not np.isnan(p_value) else False
        else:
            statistic, p_value, normal = np.nan, np.nan, False

        result[f'n{suffix}'] = n
        result[f'statistic{suffix}'] = statistic
        result[f'p_value{suffix}'] = p_value
        result[f'normal{suffix}'] = normal

    return result
