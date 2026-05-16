from scipy.stats import norm
import numpy as np


def simulate_sample(X, nsim, method='simple', seed=None, predict_alpha=False):
    """Simulate multivariate samples from an observed data matrix.

    Parameters
    ----------
    X : np.ndarray
        Observed data matrix of shape (n, d), where n is the number of
        observations and d is the number of variables.
    nsim : int
        Number of simulated samples to generate.
    method : str, optional
        Simulation method to use. Options:
        - 'copula': Gaussian copula preserving the correlation structure.
        - 'simple': Independent ECDF sampling per column
                     (equivalent to R's quantile(ecdf(x), runif(Nsim))).
        Default is 'simple'.
    predict_alpha : bool, optional
        If True, assumes the column at index 0 is 'alpha'. The remaining 
        columns are simulated, and 'alpha' is predicted using 
        multiple linear regression (alpha ~ other_params). Default is False.

    Returns
    -------
    np.ndarray
        Simulated data matrix of shape (nsim, d).
    """
    if seed is not None:
        np.random.seed(seed)

    X = np.asarray(X)
    if X.ndim == 1:
        X = X.reshape(-1, 1)
    n, d = X.shape

    if predict_alpha and d > 1:
        X_pred = X[:, 1:]
        A = np.hstack([np.ones((X_pred.shape[0], 1)), X_pred])
        y = X[:, 0]

        coef, _, _, _ = np.linalg.lstsq(A, y, rcond=None)

        if method == 'copula':
            X_star_pred = _simulate_copula(X_pred, n, d - 1, nsim)
        elif method == 'simple':
            X_star_pred = _simulate_simple(X_pred, n, d - 1, nsim)
        else:
            raise ValueError(f"Unknown simulation method '{method}'.")

        A_star = np.hstack([np.ones((nsim, 1)), X_star_pred])
        alpha_star = A_star @ coef

        X_star = np.zeros((nsim, d))
        X_star[:, 0] = alpha_star
        X_star[:, 1:] = X_star_pred
        return X_star
    else:
        if method == 'copula':
            return _simulate_copula(X, n, d, nsim)
        elif method == 'simple':
            return _simulate_simple(X, n, d, nsim)
        else:
            raise ValueError(
                f"Unknown simulation method '{method}'. "
                f"Available methods: 'copula', 'simple'."
            )


def _simulate_copula(X, n, d, nsim):
    """Gaussian copula simulation preserving correlation structure."""
    # 1. Estimate marginals via ECDF
    ranks = np.zeros_like(X)
    for j in range(d):
        order = X[:, j].argsort().argsort()
        ranks[:, j] = (order + 1) / (n + 1)

    # 2. Transform to normal scores
    Z = norm.ppf(ranks)

    # 3. Estimate correlation
    if d == 1:
        R = np.array([[1.0]])
    else:
        R = np.corrcoef(Z, rowvar=False)
        R = np.clip(R, -1, 1)
        np.fill_diagonal(R, 1.0)

    # 4. Simulate from N(0, R)
    Z_star = np.random.multivariate_normal(np.zeros(d), R, size=nsim)

    # 5. Back to original scale via inverse ECDF (linear interpolation)
    X_star = np.zeros((nsim, d))
    for j in range(d):
        u_star = norm.cdf(Z_star[:, j])
        sorted_vals = np.sort(X[:, j])
        ecdf_points = np.linspace(1 / (n + 1), n / (n + 1), n)
        X_star[:, j] = np.interp(u_star, ecdf_points, sorted_vals)

    return X_star


def _simulate_simple(X, n, d, nsim):
    """Independent ECDF sampling (equivalent to R: quantile(ecdf(x), runif(Nsim)))."""
    X_star = np.zeros((nsim, d))
    for j in range(d):
        u = np.random.uniform(0, 1, size=nsim)
        X_star[:, j] = np.quantile(X[:, j], u)

    return X_star
